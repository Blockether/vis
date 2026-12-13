"""Convert a fine-tuned ModernBERT / mmBERT classifier (HuggingFace directory) into one flat .vbrt file for the C engine.

  tools/convert_modern.py models/horizon_small out.vbrt [--quant q8|f32]

Same container, header and quantized matrix layout as tools/convert_bert.py (read its docstring for the 128-byte
directory entry), so weights are used in place. What differs is the model and the head:

  hparams  [6] token types = 1 (no token-type embeddings), [7] pooler = 2 (ModernBERT: mean pool, then a dense
           layer, GELU, LayerNorm and the classifier), [5] positions = 1024 (the engine's token cap and the length
           the tokenizers truncate to), [15] tokenizer flags = 64 (byte-level BPE, bpe.data).
  tensors  e.word [V][d], e.ln.g [d], cfg.eps f32[1],
           cfg.modern f32[4]: the global rotary theta, the local rotary theta, the global attention interval
           (layer i is full attention when i % interval == 0, every other layer is sliding) and the local radius
           in tokens (half of config.local_attention);
           l<i>.att.ln.g [d] (every layer but the first: layer 0 attends on the embeddings norm output),
           l<i>.att.{q,k,v,o}.w, l<i>.out.ln.g, l<i>.ffn.1.w [2*dff][d], l<i>.ffn.2.w [d][dff],
           final.ln.g [d], head.pool.w [d][d], head.ln.g [d], head.w [1][d], head.b f32[1], bpe.data.

No e.pos, no e.type, and no bias anywhere except head.b: ModernBERT is pre-norm (norm_bias = attention_bias =
mlp_bias = false) and has no positional table (position_embedding_type "sans_pos": rotary on q and k instead).

The gated MLP stores the two halves of `Wi` in the order the model reads them: rows [0, dff) are the part that
goes through GELU, rows [dff, 2*dff) multiply it (`input, gate = Wi(x).chunk(2, -1); act(input) * gate`).

A two-logit classifier is folded into the single logit the engine scores: head.w = w[INJECTION] - w[SAFE] and
head.b = b[INJECTION] - b[SAFE], so head score m gives P(INJECTION) = sigmoid(m) under the two-class softmax.

The tokenizer comes from tokenizer.json through tools/modern_bpe.py `pack(tokenizer) -> bytes`, written verbatim as
the bpe.data blob: a file without it cannot tokenize, so every file this writes is complete. Weights come from
model.safetensors; the ONNX exports carry only an int8 embedding table and no matrices worth trusting at full
precision, so they are not read.
"""
import argparse, json, os, struct, sys
import numpy as np

ap = argparse.ArgumentParser()
ap.add_argument("model_dir", help="HuggingFace directory: config.json, tokenizer.json, model.safetensors")
ap.add_argument("out")
ap.add_argument("--weights", default="", help="safetensors file (default: model.safetensors in the directory)")
ap.add_argument("--quant", choices=["q8", "f32"], default="q8")
ap.add_argument("--keep-f32", default="", help="comma-separated name substrings to store as f32")
ap.add_argument("--window", type=int, default=256, help="tokens per window including [BOS] and [EOS]")
ap.add_argument("--stride", type=int, default=192)
ap.add_argument("--max-windows", type=int, default=64)
args = ap.parse_args()
keep = [s for s in args.keep_f32.split(",") if s]
TOKFLAGS = 64  # byte-level BPE in bpe.data
MEAN_HEAD = 2  # hparams[7]: mean pool, dense, GELU, LayerNorm, classifier

d = args.model_dir
cfg = json.load(open(os.path.join(d, "config.json")))
L, D, H = cfg["num_hidden_layers"], cfg["hidden_size"], cfg["num_attention_heads"]
DFF, V = cfg["intermediate_size"], cfg["vocab_size"]
# The engine caps the sequence at 1024 tokens (hparams[5]) whatever the rotary range of the model is; the
# tokenizers declare the same truncation, and longer text goes in windows.
P = 1024
EPS = float(cfg.get("norm_eps", cfg.get("layer_norm_eps", 1e-5)))
assert cfg.get("model_type") == "modernbert", f"model_type {cfg.get('model_type')}"
assert cfg.get("classifier_pooling", "mean") == "mean", "only the mean pooling head is implemented"
assert cfg.get("classifier_activation", "gelu") == "gelu", "only the gelu classifier activation is implemented"
assert cfg.get("position_embedding_type", "sans_pos") == "sans_pos", "only a model without a position table"

rope = cfg["rope_parameters"]
theta_g = float(rope["full_attention"]["rope_theta"])
theta_l = float(rope["sliding_attention"]["rope_theta"])
interval = int(cfg["global_attn_every_n_layers"])
radius = int(cfg.get("sliding_window") or cfg["local_attention"] // 2)
types = cfg["layer_types"]
assert len(types) == L
for i, t in enumerate(types):
    want = "full_attention" if i % interval == 0 else "sliding_attention"
    assert t == want, f"layer {i} is {t}, the interval {interval} says {want}"

# ------------------------------------------------------------------ weights
def load_safetensors(p):
    from safetensors.numpy import load_file
    return {k: v.astype(np.float32) for k, v in load_file(p).items()}


st = args.weights or os.path.join(d, "model.safetensors")
if not os.path.exists(st):
    raise SystemExit(f"no safetensors at {st}: the ONNX exports carry an int8 embedding table only")
sd = load_safetensors(st)


def pick(*names):
    for n in names:
        if n in sd:
            return sd[n]
    raise SystemExit("missing tensor: " + " / ".join(names))


# ------------------------------------------------------------------ tensors
T = {}  # name -> (array, quantizable)


def put(name, a, q=True):
    T[name] = (np.ascontiguousarray(a, dtype=np.float32), q)


put("e.word", pick("model.embeddings.tok_embeddings.weight", "embeddings.tok_embeddings.weight"))
put("e.ln.g", pick("model.embeddings.norm.weight", "embeddings.norm.weight"), False)
put("cfg.eps", np.array([EPS], dtype=np.float32), False)
put("cfg.modern", np.array([theta_g, theta_l, interval, radius], dtype=np.float32), False)
for i in range(L):
    o = f"l{i}."
    if i:  # layer 0 normalizes once, at the embeddings; there is no second norm on its attention input
        put(o + "att.ln.g", pick(f"model.layers.{i}.attn_norm.weight", f"layers.{i}.attn_norm.weight"), False)
    qkv = pick(f"model.layers.{i}.attn.Wqkv.weight", f"layers.{i}.attn.Wqkv.weight")
    assert qkv.shape == (3 * D, D), f"layer {i} Wqkv is {qkv.shape}"
    for j, part in enumerate(("q", "k", "v")):  # Wqkv is [q; k; v], one block of d rows each
        put(o + f"att.{part}.w", qkv[j * D:(j + 1) * D])
    put(o + "att.o.w", pick(f"model.layers.{i}.attn.Wo.weight", f"layers.{i}.attn.Wo.weight"))
    put(o + "out.ln.g", pick(f"model.layers.{i}.mlp_norm.weight", f"layers.{i}.mlp_norm.weight"), False)
    wi = pick(f"model.layers.{i}.mlp.Wi.weight", f"layers.{i}.mlp.Wi.weight")
    assert wi.shape == (2 * DFF, D), f"layer {i} Wi is {wi.shape}"
    put(o + "ffn.1.w", wi)  # rows [0, dff) through GELU, rows [dff, 2*dff) the gate: the order the model reads them
    put(o + "ffn.2.w", pick(f"model.layers.{i}.mlp.Wo.weight", f"layers.{i}.mlp.Wo.weight"))
put("final.ln.g", pick("model.final_norm.weight", "final_norm.weight"), False)
put("head.pool.w", pick("head.dense.weight"))
put("head.ln.g", pick("head.norm.weight"), False)
cls_w = pick("classifier.weight")
cls_b = pick("classifier.bias")
assert cls_w.shape == (2, D), f"classifier shape {cls_w.shape} (two logits expected)"
put("head.w", (cls_w[1] - cls_w[0]).reshape(1, D))
put("head.b", (cls_b[1] - cls_b[0]).reshape(1), False)
assert T["e.word"][0].shape == (V, D) and D % H == 0 and T["head.w"][0].shape == (1, D)

# ------------------------------------------------------------------ tokenizer
tok = json.load(open(os.path.join(d, "tokenizer.json")))
assert tok["model"]["type"] == "BPE", f"tokenizer model {tok['model']['type']}"
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from modern_bpe import pack  # tools/modern_bpe.py: the byte-level BPE tables as raw bytes

bpe = pack(tok)
assert bpe and len(bpe) < (1 << 30)
ids = {a["content"]: a["id"] for a in tok.get("added_tokens") or []}
unk, cls, sep, pad = ids["<unk>"], ids["<bos>"], ids["<eos>"], ids["<pad>"]

# ------------------------------------------------------------------ quantization
def q8(W):
    s = np.abs(W).max(1, keepdims=True) / 127.0
    s[s == 0] = 1
    return np.clip(np.round(W / s), -127, 127).astype(np.int8), s.astype(np.float32)

# ------------------------------------------------------------------ write
hp = [L, D, H, DFF, V, P, 1, MEAN_HEAD, args.window, args.stride, args.max_windows, unk, cls, sep, pad, TOKFLAGS]
entries, blobs = [], []
off = 0


def add_blob(b):
    global off
    off = (off + 63) & ~63
    start = off
    blobs.append((start, b))
    off += len(b)
    return start


stats = {"f32": 0, "i8": 0}
for name, (a, quant) in T.items():
    if quant and args.quant == "q8" and not any(s in name for s in keep):
        qv, s = q8(a.reshape(a.shape[0], -1))
        qv = qv.reshape(a.shape)
        stats["i8"] += a.size
        o1 = add_blob(qv.tobytes())
        o2 = add_blob(s.tobytes())
        entries.append((name, 1, a.shape, a.shape[1], o1, qv.nbytes, o2, s.nbytes))
    else:
        stats["f32"] += a.size
        o1 = add_blob(a.tobytes())
        entries.append((name, 0, a.shape, 0, o1, a.nbytes, 0, 0))
o1 = add_blob(bpe)
entries.append(("bpe.data", 3, (len(bpe),), 0, o1, len(bpe), 0, 0))

hdr = struct.pack("<4sII16I", b"VBRT", 1, len(entries), *hp)
base = (len(hdr) + 128 * len(entries) + 63) & ~63
with open(args.out, "wb") as f:
    f.write(hdr)
    for name, dt, shape, G, o1, n1, o2, n2 in entries:
        sh = list(shape) + [1] * (4 - len(shape))
        f.write(struct.pack("<64sII4IIIQQQQ".encode(), name.encode(), dt, len(shape), *sh, G, 0,
                            base + o1, n1, (base + o2) if n2 else 0, n2))
    f.write(b"\0" * (base - f.tell()))
    for start, b in blobs:
        f.write(b"\0" * (base + start - f.tell()))
        f.write(b)
print(f"wrote {args.out}: {len(entries)} tensors, params f32={stats['f32']} i8={stats['i8']}, "
      f"{(base + off) / 1e6:.2f} MB")
