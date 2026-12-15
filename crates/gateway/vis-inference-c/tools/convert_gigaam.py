"""Convert GigaAM Multilingual v2 (ai-sage/GigaAM-Multilingual-v2, revision rnnt) into a .tstt file (format version 4).

  python tools/convert_gigaam.py <hf snapshot dir> out.tstt --quant f32|q8|q4

Same container as tools/convert.py (header, 128-byte directory, 64-byte aligned data). hparams are unused (zero);
the model settings are in the raw-bytes tensor "giga.cfg" (u32 words, see CFG below). Exact folds done here:
OrthogonalLinear weight_scale into the stack projections; LSTM input gates per previous token
(embedding @ W_ih^T + b_ih + b_hh, row V = the zero start input); the late-fusion first layer is split into its
frame and language columns.
"""
import argparse, json, struct
import numpy as np, torch
from safetensors.torch import load_file
import sentencepiece as spm

ap = argparse.ArgumentParser()
ap.add_argument("src"); ap.add_argument("out")
ap.add_argument("--quant", choices=["f32", "q8", "q4"], default="q8")
a = ap.parse_args()
cfg = json.load(open(f"{a.src}/config.json"))["cfg"]
sd = {k.removeprefix("model."): v.float().numpy() for k, v in load_file(f"{a.src}/model.safetensors").items()}
e = cfg["encoder"]
tup = lambda s: [int(x) for x in str(s).split(",")]
ds, dims, nl, heads, qd, vd, mult, ker = (tup(e[k]) for k in ("downsampling_factor", "encoder_dim", "num_encoder_layers",
    "num_heads", "query_head_dim", "value_head_dim", "feedforward_multiple", "conv_params"))
fc = tup(e["frontend_channels"]); D0 = dims[0]; nmel = e["in_channels"]
assert e["causal_frontend"] and len(ds) == 3 and fc == [16, 64, 128] and nmel == 64
pre = cfg["preprocessor"]; assert pre["n_fft"] == 320 and pre["hop_length"] == 160 and pre["win_length"] == 320 and not pre["center"]
lc = cfg["language_conditioning"]; langs = lc["languages"]; E = lc["embedding_dim"]
T = {}
def put(name, x, q=False): T[name] = (np.ascontiguousarray(x, dtype=np.float32), q)
def lin(dst, src, q=True):
    put(dst + ".w", sd[src + ".weight"], q)
    if src + ".bias" in sd: put(dst + ".b", sd[src + ".bias"])

put("fe.window", sd["preprocessor.featurizer.0.spectrogram.window"])
put("fe.fb", sd["preprocessor.featurizer.0.mel_scale.fb"].T)               # [64][161]
emb = "encoder.encoder_embed."
for i in (1, 2, 3):
    w = sd[f"{emb}conv{i}.weight"]; put(f"fe.c{i}.w", w.reshape(w.shape[0], -1)); put(f"fe.c{i}.b", sd[f"{emb}conv{i}.bias"])
put("fe.cn.dw.w", sd[emb + "convnext.depthwise_conv.weight"].reshape(128, 9)); put("fe.cn.dw.b", sd[emb + "convnext.depthwise_conv.bias"])
for n in (1, 2):
    w = sd[f"{emb}convnext.pointwise_conv{n}.weight"]; put(f"fe.cn.pw{n}.w", w[:, :, 0, 0], True); put(f"fe.cn.pw{n}.b", sd[f"{emb}convnext.pointwise_conv{n}.bias"])
lin("fe.out", emb + "out")
li = 0
for s in range(3):
    p = f"encoder.encoder.encoders.{s}."
    w = sd[p + "proj.weight"]; put(f"s{s}.proj.w", w * (w.shape[1] ** -0.5 / 0.3), True)
    put(f"s{s}.projT.w", (w * (w.shape[1] ** -0.5 / 0.3)).T, True)
    put(f"s{s}.rs", sd[p + "residual_scales"]); put(f"s{s}.is", sd[p + "input_scale"])
    for j in range(nl[s]):
        q, o = f"{p}layers.{j}.", f"l{li}."
        for f in ("feed_forward1", "feed_forward2"):
            lin(o + f[-1] + ".in", q + f + ".in_proj"); lin(o + f[-1] + ".out", q + f + ".out_proj")
        put(o + "qkn", sd[q + "self_attn.in_norm.weight"])
        lin(o + "qk", q + "self_attn.qk_in_proj"); lin(o + "vg", q + "self_attn.vg_in_proj"); lin(o + "ao", q + "self_attn.out_proj")
        lin(o + "ci", q + "conv_module.in_proj")
        put(o + "cdw.w", sd[q + "conv_module.depthwise_conv.weight"][:, 0, :].T)   # [K][dim]
        put(o + "cdw.b", sd[q + "conv_module.depthwise_conv.bias"]); put(o + "cwm", sd[q + "conv_module.weighted_mean.weights"])
        lin(o + "co", q + "conv_module.out_proj"); put(o + "norm", sd[q + "norm.weight"])
        f = f"encoder.language_film.projections.{li}."
        if f + "weight" in sd: put(o + "film.w", sd[f + "weight"]); put(o + "film.b", sd[f + "bias"])
        li += 1
put("lang", sd["language_embedding.weight"])
rk = [k for k in sd if k.startswith("encoder.encoder.rope_bank.tables.") and k.endswith(".cos")]
assert len(rk) == 1 and set(qd) == {64}
put("rope.cos", sd[rk[0]][0, 0]); put("rope.sin", sd[rk[0][:-3] + "sin"][0, 0])
w1 = sd["language_fusion.kernel.0.weight"]
put("lf.w1.w", w1[:, :D0], True); put("lf.w1l", w1[:, D0:]); put("lf.w1.b", sd["language_fusion.kernel.0.bias"])
lin("lf.w2", "language_fusion.kernel.3")
vocab = {}
for h in ("raw", "e2e"):
    p = f"heads.{h}."; Wih = sd[p + "decoder.lstm.weight_ih_l0"]; bb = sd[p + "decoder.lstm.bias_ih_l0"] + sd[p + "decoder.lstm.bias_hh_l0"]
    gx = sd[p + "decoder.embed.weight"] @ Wih.T + bb
    put(f"{h}.gx", np.vstack([gx, bb[None]])); put(f"{h}.whh", sd[p + "decoder.lstm.weight_hh_l0"])
    lin(f"{h}.enc", p + "joint.enc"); lin(f"{h}.pred", p + "joint.pred"); lin(f"{h}.out", p + "joint.joint_net.1")
    sp = spm.SentencePieceProcessor(model_file=f"{a.src}/{h}_tokenizer.model")
    vocab[h] = [sp.id_to_piece(i) for i in range(len(sp))]
    assert gx.shape[0] == len(vocab[h]) + 1
H = sd["heads.raw.decoder.lstm.weight_hh_l0"].shape[1]; J = sd["heads.raw.joint.pred.weight"].shape[0]
CFG = [1, nmel, len(ds), *ds, *dims, *nl, *heads, *qd, *vd, *mult, *ker, E, len(langs), H, J,
       len(vocab["raw"]), len(vocab["e2e"]), cfg["decodings"]["raw"]["max_symbols_per_step"], lc["late_fusion"]["hidden"]]
fl = [float(sd["encoder.encoder.out_norm.scale"]), float(sd["encoder.encoder.out_norm.eps"])]
cb = struct.pack(f"<{len(CFG)}I2f", *CFG, *fl) + b"".join(l.encode().ljust(4, b"\0")[:4] for l in langs)

entries, blobs, off = [], [], 0
def add_blob(b):
    global off
    off = (off + 63) & ~63; st = off; blobs.append((st, b)); off += len(b); return st
def q4(W, G=32):
    N, Kd = W.shape
    if Kd % G: G = 16
    Wg = W.reshape(N, Kd // G, G)
    amax = np.abs(Wg).max(2, keepdims=True); amax[amax == 0] = 1e-8
    best_s = best_e = None
    for f in np.linspace(0.70, 1.0, 16):
        sc = (amax * f / 7.0).astype(np.float16).astype(np.float32)
        e = ((np.clip(np.round(Wg / sc), -8, 7) * sc - Wg) ** 2).sum(2, keepdims=True)
        if best_e is None: best_s, best_e = sc, e
        else:
            mk = e < best_e; best_s = np.where(mk, sc, best_s); best_e = np.where(mk, e, best_e)
    qv = np.clip(np.round(Wg / best_s), -8, 7).astype(np.int8).reshape(N, Kd)
    lo, hi = (qv[:, 0::2] & 0xF).astype(np.uint8), (qv[:, 1::2] & 0xF).astype(np.uint8)
    return (lo | (hi << 4)).astype(np.uint8), best_s.reshape(N, Kd // G).astype(np.float16), G
def q8(W):
    s = np.abs(W).max(1) / 127; s[s == 0] = 1
    return np.clip(np.rint(W / s[:, None]), -127, 127).astype(np.int8), s.astype(np.float32)
n_i8 = n_f32 = 0
for name, (x, q) in T.items():
    small = name.startswith(("raw.", "e2e.", "fe."))
    if q and a.quant == "q4" and not small and x.ndim == 2 and x.shape[1] % 16 == 0:
        qv, s, G = q4(x); o1 = add_blob(qv.tobytes()); o2 = add_blob(s.tobytes())
        entries.append((name, 2, x.shape, G, o1, qv.nbytes, o2, s.nbytes)); n_i8 += x.size
    elif q and a.quant in ("q8", "q4") and x.ndim == 2 and x.shape[1] % 16 == 0:
        qv, s = q8(x); o1 = add_blob(qv.tobytes()); o2 = add_blob(s.tobytes())
        entries.append((name, 1, x.shape, x.shape[1], o1, qv.nbytes, o2, s.nbytes)); n_i8 += x.size
    else:
        o1 = add_blob(x.tobytes()); entries.append((name, 0, x.shape, 0, o1, x.nbytes, 0, 0)); n_f32 += x.size
for h in ("raw", "e2e"):
    vb = b"\0".join(t.encode() for t in vocab[h]) + b"\0"
    o1 = add_blob(vb); entries.append((h + ".vocab", 3, (len(vb),), 0, o1, len(vb), 0, 0))
o1 = add_blob(cb); entries.append(("giga.cfg", 3, (len(cb),), 0, o1, len(cb), 0, 0))
hdr = struct.pack("<4sII16I", b"TSTT", 4, len(entries), *([0] * 16))
base = (len(hdr) + 128 * len(entries) + 63) & ~63
with open(a.out, "wb") as f:
    f.write(hdr)
    for name, dt, shape, G, o1, n1, o2, n2 in entries:
        sh = list(shape) + [1] * (4 - len(shape))
        f.write(struct.pack("<64sII4IIIQQQQ", name.encode(), dt, len(shape), *sh, G, 0, base + o1, n1, (base + o2) if n2 else 0, n2))
    f.write(b"\0" * (base - f.tell()))
    for st, b in blobs:
        f.write(b"\0" * (base + st - f.tell())); f.write(b)
print(f"wrote {a.out}: {len(entries)} tensors, f32={n_f32} i8={n_i8}, {(base + off) / 1e6:.1f} MB, cfg words {len(CFG)}")
