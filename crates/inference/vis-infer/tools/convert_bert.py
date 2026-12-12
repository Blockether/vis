"""Convert a fine-tuned BERT-family classifier (HuggingFace directory) into one flat .vbrt file for the C engine.

  tools/convert_bert.py models/minilm out.vbrt [--quant q8|f32] [--keep-f32 name,name]

Format (little endian), the same container as the speech models (tools/convert.py), so tensor data is 64-byte aligned
and used in place:
  header   : 'VBRT' u32 version, u32 n_tensors, u32 hparams[16]
  directory: n_tensors x { char name[64]; u32 dtype; u32 ndim; u32 shape[4]; u32 group; u32 pad;
                           u64 offset; u64 nbytes; u64 scale_offset; u64 scale_nbytes }   (128 bytes)
  data     : tensors
dtype 0 = f32; 1 = i8 (row-major [N][K], f32 scale per (row, group of `group` along K); this converter writes one
scale per row, group == K); 3 = raw bytes (the vocabulary: NUL-separated WordPiece pieces).

hparams[0] layers, [1] d (hidden), [2] heads, [3] dff, [4] vocabulary size, [5] positions, [6] token types (1 or 2),
[7] pooler (1 = pooler dense + tanh before the classifier, as BERT does), [8] window tokens, [9] window stride,
[10] max windows, [11..14] the [UNK], [CLS], [SEP] and [PAD] ids, [15] tokenizer flags (1 clean text, 2 lowercase,
4 strip accents, 8 CJK characters are words).

Tensors: e.word [V][d], e.pos [P][d], e.type [2][d], e.ln.{g,b} [d], cfg.eps f32[1],
  l<i>.att.ln.{g,b}, l<i>.att.{q,k,v,o}.{w,b}, l<i>.out.ln.{g,b}, l<i>.ffn.{1,2}.{w,b},
  head.pool.{w,b} [d][d] (only with a pooler), head.{w,b} [1][d], vocab bytes.

The tokenizer is the one HuggingFace stores in tokenizer.json (BertNormalizer + BertPreTokenizer + WordPiece); the C
engine implements exactly that. A model that strips accents must also lowercase: the engine folds both in one table.
"""
import argparse, json, os, struct
import numpy as np

ap = argparse.ArgumentParser()
ap.add_argument("model_dir")
ap.add_argument("out")
ap.add_argument("--quant", choices=["q8", "f32"], default="q8")
ap.add_argument("--keep-f32", default="", help="comma-separated name substrings to store as f32")
ap.add_argument("--window", type=int, default=256, help="tokens per window including [CLS] and [SEP]")
ap.add_argument("--stride", type=int, default=192)
ap.add_argument("--max-windows", type=int, default=64)
args = ap.parse_args()
keep = [s for s in args.keep_f32.split(",") if s]

d = args.model_dir
cfg = json.load(open(os.path.join(d, "config.json")))
L, D, H = cfg["num_hidden_layers"], cfg["hidden_size"], cfg["num_attention_heads"]
DFF, P, TYPE = cfg["intermediate_size"], cfg.get("max_position_embeddings", 512), cfg.get("type_vocab_size", 2)
EPS = float(cfg.get("layer_norm_eps", 1e-12))


def load_state(d):
    st = os.path.join(d, "model.safetensors")
    if os.path.exists(st):
        from safetensors.torch import load_file
        return {k: v.float().numpy() for k, v in load_file(st).items()}
    bin_ = os.path.join(d, "pytorch_model.bin")
    if os.path.exists(bin_):
        import torch
        return {k: v.float().numpy() for k, v in torch.load(bin_, map_location="cpu", weights_only=True).items()}
    raise SystemExit(f"no model.safetensors or pytorch_model.bin in {d}")


sd = load_state(d)


def pick(*names):
    for n in names:
        if n in sd:
            return sd[n]
    raise SystemExit("missing tensor: " + " / ".join(names))


# ------------------------------------------------------------------ tokenizer
tok_json = os.path.join(d, "tokenizer.json")
if os.path.exists(tok_json):
    tj = json.load(open(tok_json))
    vocab = list(tj["model"]["vocab"].keys())
    norm = tj.get("normalizer") or {}
    assert norm.get("type") == "BertNormalizer", f"unsupported normalizer {norm.get('type')}"
    lowercase = bool(norm.get("lowercase", True))
    strip = norm.get("strip_accents")
    strip = lowercase if strip is None else bool(strip)
    flags = (1 if norm.get("clean_text", True) else 0) | (2 if lowercase else 0) | (4 if strip else 0) | \
            (8 if norm.get("handle_chinese_chars", True) else 0)
else:
    vocab = [w.rstrip("\n") for w in open(os.path.join(d, "vocab.txt"), encoding="utf-8")]
    tc = json.load(open(os.path.join(d, "tokenizer_config.json")))
    lowercase = bool(tc.get("do_lower_case", True))
    strip = lowercase
    flags = 1 | (2 if lowercase else 0) | (4 if strip else 0) | 8
if strip and not lowercase:
    raise SystemExit("a tokenizer that strips accents must also lowercase (the engine folds both in one table)")
assert len(vocab) > 5 and vocab[0] == "[PAD]", "unexpected vocabulary order"


def tid(piece):
    try:
        return vocab.index(piece)
    except ValueError:
        raise SystemExit(f"{piece} is not in the vocabulary")


unk, cls, sep, pad = tid("[UNK]"), tid("[CLS]"), tid("[SEP]"), tid("[PAD]")
V = len(vocab)
assert V == cfg.get("vocab_size", V), f"vocabulary has {V} pieces, config says {cfg.get('vocab_size')}"

# ------------------------------------------------------------------ tensors
T = {}  # name -> (array, quantizable)


def put(name, a, q=True):
    T[name] = (np.ascontiguousarray(a, dtype=np.float32), q)


put("e.word", pick("bert.embeddings.word_embeddings.weight", "embeddings.word_embeddings.weight"))
put("e.pos", pick("bert.embeddings.position_embeddings.weight", "embeddings.position_embeddings.weight"))
if TYPE > 1:
    put("e.type", pick("bert.embeddings.token_type_embeddings.weight", "embeddings.token_type_embeddings.weight"))
    assert T["e.type"][0].shape == (TYPE, D)
put("e.ln.g", pick("bert.embeddings.LayerNorm.weight", "embeddings.LayerNorm.weight"), False)
put("e.ln.b", pick("bert.embeddings.LayerNorm.bias", "embeddings.LayerNorm.bias"), False)
put("cfg.eps", np.array([EPS], dtype=np.float32), False)
for i in range(L):
    o = f"l{i}."
    for dst, src in (("att.ln", "attention.output.LayerNorm"), ("out.ln", "output.LayerNorm")):
        p = [f"bert.encoder.layer.{i}.{src}", f"encoder.layer.{i}.{src}"]
        put(o + dst + ".g", pick(*[x + ".weight" for x in p]), False)
        put(o + dst + ".b", pick(*[x + ".bias" for x in p]), False)
    for dst, src in (("att.q", "attention.self.query"), ("att.k", "attention.self.key"),
                     ("att.v", "attention.self.value"), ("att.o", "attention.output.dense"),
                     ("ffn.1", "intermediate.dense"), ("ffn.2", "output.dense")):
        p = [f"bert.encoder.layer.{i}.{src}.", f"encoder.layer.{i}.{src}."]
        put(o + dst + ".w", pick(*[x + "weight" for x in p]))
        put(o + dst + ".b", pick(*[x + "bias" for x in p]), False)
pooler = any(k.endswith("pooler.dense.weight") for k in sd)
if pooler:
    put("head.pool.w", pick("bert.pooler.dense.weight", "pooler.dense.weight"))
    put("head.pool.b", pick("bert.pooler.dense.bias", "pooler.dense.bias"), False)
put("head.w", pick("classifier.weight"))
put("head.b", pick("classifier.bias"), False)
assert T["head.w"][0].shape == (1, D), f"classifier shape {T['head.w'][0].shape} (one logit expected)"
assert T["e.word"][0].shape == (V, D) and T["e.pos"][0].shape[1] == D and D % H == 0

# ------------------------------------------------------------------ quantization
def q8(W):
    s = np.abs(W).max(1, keepdims=True) / 127.0
    s[s == 0] = 1
    return np.clip(np.round(W / s), -127, 127).astype(np.int8), s.astype(np.float32)

# ------------------------------------------------------------------ write
hp = [L, D, H, DFF, V, P, TYPE, 1 if pooler else 0, args.window, args.stride, args.max_windows, unk, cls, sep, pad, flags]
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
        qv, s = q8(a)
        stats["i8"] += a.size
        o1 = add_blob(qv.tobytes())
        o2 = add_blob(s.tobytes())
        entries.append((name, 1, a.shape, a.shape[1], o1, qv.nbytes, o2, s.nbytes))
    else:
        stats["f32"] += a.size
        o1 = add_blob(a.tobytes())
        entries.append((name, 0, a.shape, 0, o1, a.nbytes, 0, 0))
vb = b"\0".join(t.encode() for t in vocab) + b"\0"
o1 = add_blob(vb)
entries.append(("vocab", 3, (len(vb),), 0, o1, len(vb), 0, 0))

hdr = struct.pack("<4sII16I", b"VBRT", 1, len(entries), *hp)
dir_size = 128 * len(entries)
base = (len(hdr) + dir_size + 63) & ~63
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
