"""Convert FireRedVAD Stream-VAD (FireRedTeam/FireRedVAD, Apache-2.0) into a 'VVAD' file for c/src/vad.c.

  tools/convert_fireredvad.py <Stream-VAD dir with model.pth.tar and cmvn.ark> out.vvad --quant f32|q8

Same container as the speech models (header, 128-byte directory, 64-byte aligned data). Header words after the magic:
version 1, tensor count, R (FSMN layers), H, P, N (lookback taps), mel bins. The Kaldi front end (Povey window, mel
bank) and the global CMVN are stored as f32 vectors. Exact fold: the FSMN skip (memory = p + lookback(p)) is added to
the newest tap. Matrices with K % 16 == 0 are int8 with one scale per row under --quant q8.
"""
import argparse, math, struct
import numpy as np, torch, kaldiio

ap = argparse.ArgumentParser()
ap.add_argument("src"); ap.add_argument("out")
ap.add_argument("--quant", choices=["f32", "q8"], default="q8")
a = ap.parse_args()
pkg = torch.load(f"{a.src}/model.pth.tar", map_location="cpu", weights_only=False)
g = pkg["args"]; sd = {k: v.float().numpy() for k, v in pkg["model_state_dict"].items()}
assert g.N2 == 0 and g.S1 == 1 and g.M == 1 and g.odim == 1 and g.idim == 80, "only the causal Stream-VAD layout"
R, H, P, N = g.R, g.H, g.P, g.N1

st = kaldiio.load_mat(f"{a.src}/cmvn.ark"); D = st.shape[1] - 1; cnt = st[0, D]
mean = st[0, :D] / cnt; istd = 1 / np.sqrt(np.maximum(st[1, :D] / cnt - mean * mean, 1e-20))

# Kaldi fbank: 25 ms Povey window, 512-point FFT, 80 triangular mel bins from 20 Hz to Nyquist over FFT bins 0..255.
win = (0.5 - 0.5 * np.cos(2 * np.pi * np.arange(400) / 399)) ** 0.85
mel = lambda f: 1127.0 * np.log(1.0 + f / 700.0)
lo, hi = mel(20.0), mel(8000.0); dm = (hi - lo) / 81
fm = mel(np.arange(256) * 16000 / 512)
fb = np.zeros((80, 256))
for b in range(80):
    l, c, r = lo + b * dm, lo + (b + 1) * dm, lo + (b + 2) * dm
    up, down = (fm - l) / (c - l), (r - fm) / (r - c)
    fb[b] = np.where((fm > l) & (fm < r), np.where(fm <= c, up, down), 0)

T = {}
def put(name, x, q=False): T[name] = (np.ascontiguousarray(x, dtype=np.float32), q)
def mem(src):
    w = sd[src][:, 0, :].T.copy()  # [N][P], tap N-1 is the current frame
    w[N - 1] += 1                  # the FSMN skip
    return w.reshape(-1)
put("fe.window", win); put("fe.fb", fb.reshape(-1)); put("fe.mean", mean); put("fe.istd", istd)
put("in.fc1.w", sd["dfsmn.fc1.0.weight"], True); put("in.fc1.b", sd["dfsmn.fc1.0.bias"])
put("in.fc2.w", sd["dfsmn.fc2.0.weight"], True); put("in.fc2.b", sd["dfsmn.fc2.0.bias"])
put("in.mem", mem("dfsmn.fsmn1.lookback_filter.weight"))
for i in range(R - 1):
    p = f"dfsmn.fsmns.{i}."
    put(f"b{i}.fc1.w", sd[p + "fc1.0.weight"], True); put(f"b{i}.fc1.b", sd[p + "fc1.0.bias"])
    put(f"b{i}.fc2.w", sd[p + "fc2.weight"], True); put(f"b{i}.mem", mem(p + "fsmn.lookback_filter.weight"))
put("dnn.w", sd["dfsmn.dnns.0.weight"], True); put("dnn.b", sd["dfsmn.dnns.0.bias"])
put("out.w", sd["out.weight"].reshape(-1)); put("out.b", sd["out.bias"])

entries, blobs, off = [], [], 0
def add_blob(b):
    global off
    off = (off + 63) & ~63; s = off; blobs.append((s, b)); off += len(b); return s
def q8(W):
    s = np.abs(W).max(1) / 127; s[s == 0] = 1
    return np.clip(np.rint(W / s[:, None]), -127, 127).astype(np.int8), s.astype(np.float32)
n_i8 = n_f32 = 0
for name, (x, q) in T.items():
    if q and a.quant == "q8" and x.shape[1] % 16 == 0:
        qv, s = q8(x); o1 = add_blob(qv.tobytes()); o2 = add_blob(s.tobytes())
        entries.append((name, 1, x.shape, x.shape[1], o1, qv.nbytes, o2, s.nbytes)); n_i8 += x.size
    else:
        o1 = add_blob(x.tobytes()); entries.append((name, 0, x.shape, 0, o1, x.nbytes, 0, 0)); n_f32 += x.size
hdr = struct.pack("<4sII16I", b"VVAD", 1, len(entries), R, H, P, N, 80, *([0] * 11))
base = (len(hdr) + 128 * len(entries) + 63) & ~63
with open(a.out, "wb") as f:
    f.write(hdr)
    for name, dt, shape, G, o1, n1, o2, n2 in entries:
        sh = list(shape) + [1] * (4 - len(shape))
        f.write(struct.pack("<64sII4IIIQQQQ", name.encode(), dt, len(shape), *sh, G, 0, base + o1, n1, (base + o2) if n2 else 0, n2))
    f.write(b"\0" * (base - f.tell()))
    for s, b in blobs:
        f.write(b"\0" * (base + s - f.tell())); f.write(b)
print(f"wrote {a.out}: {len(entries)} tensors, f32={n_f32} i8={n_i8}, {(base + off) / 1e3:.0f} kB")

