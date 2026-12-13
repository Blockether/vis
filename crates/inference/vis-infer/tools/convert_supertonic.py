"""Supertonic 3 ONNX -> TSTT v5 container. Each initializer is named by the node that reads it: <graph>:<node path>#<input index>, prefixes cut to fit 63 bytes."""
import unicodedata
import sys, json, struct, glob, os, numpy as np, onnx
from onnx import numpy_helper
SRC, OUT = sys.argv[1], sys.argv[2]
G = {"dp": "duration_predictor", "te": "text_encoder", "ve": "vector_estimator", "voc": "vocoder"}
CUT = ["/vector_estimator/vector_field/", "/vector_estimator/", "/text_encoder/", "/duration_predictor/", "/vocoder/", "/decoder/", "/sentence_encoder/", "/speech_prompted_text_encoder/"]
T, raw = {}, {}
def short(g, path, i):
    for c in CUT: path = path.replace(c, "/")
    name = f"{g}:{path.strip('/')}#{i}"
    if len(name.encode()) > 63:
        name = f"{g}:~{name[-(60 - len(g)):]}"
    return name
for g, f in G.items():
    m = onnx.load(f"{SRC}/onnx/{f}.onnx")
    inits = {t.name: t for t in m.graph.initializer}
    used = set()
    for n in m.graph.node:
        for i, x in enumerate(n.input):
            if x in inits and x not in used:
                used.add(x)
                name = short(g, n.name or n.op_type, i)
                assert name not in T, name
                T[name] = numpy_helper.to_array(inits[x]).astype(np.float32) if inits[x].data_type in (1, 10, 11) else numpy_helper.to_array(inits[x])
        if n.op_type == "Constant":
            for a in n.attribute:
                if a.name == "value":
                    arr = numpy_helper.to_array(a.t)
                    if arr.size > 1 and arr.dtype.kind == "f":
                        T[short(g, n.name, "c")] = arr.astype(np.float32)
    print(g, len(used), "of", len(inits), "initializers", file=sys.stderr)
for v in sorted(glob.glob(f"{SRC}/voice_styles/*.json")):
    d = json.load(open(v)); k = os.path.basename(v)[:-5]
    T[f"voice.{k}.ttl"] = np.asarray(d["style_ttl"]["data"], np.float32).reshape(d["style_ttl"]["dims"])
    T[f"voice.{k}.dp"] = np.asarray(d["style_dp"]["data"], np.float32).reshape(d["style_dp"]["dims"])
raw["st.uidx"] = np.asarray(json.load(open(f"{SRC}/onnx/unicode_indexer.json")), np.int32).tobytes()
raw["st.tts"] = open(f"{SRC}/onnx/tts.json", "rb").read()
# NFKD for the BMP: int32 n, n rows (codepoint, pool offset, length) sorted by codepoint, then the pool.
rows, pool = [], []
for cp in range(0x10000):
    if 0xD800 <= cp <= 0xDFFF:
        continue
    d = unicodedata.normalize("NFKD", chr(cp))
    if d != chr(cp):
        rows.append((cp, len(pool), len(d))); pool.extend(ord(c) for c in d)
raw["st.nfkd"] = np.asarray([len(rows)] + [v for r in rows for v in r] + pool, np.int32).tobytes()
entries, blobs, off = [], [], 0
def add(b):
    global off
    off = (off + 63) & ~63; st = off; blobs.append((st, b)); off += len(b); return st
for name, x in T.items():
    if x.dtype.kind in "iu":
        x = np.ascontiguousarray(x, np.int32)
        entries.append((name, 3, 1, [x.nbytes, 0, 0, 0], 0, add(x.tobytes()), x.nbytes))
        continue
    x = np.ascontiguousarray(x, np.float32)
    sh = list(x.shape)[:4]; assert x.ndim <= 4, name
    entries.append((name, 0, x.ndim, sh + [0] * (4 - len(sh)), 0, add(x.tobytes()), x.nbytes))
for name, b in raw.items():
    entries.append((name, 3, 1, [len(b), 0, 0, 0], 0, add(b), len(b)))
hdr = struct.pack("<4sII16I", b"TSTT", 5, len(entries), *[0] * 16)
base = (len(hdr) + 128 * len(entries) + 63) & ~63
with open(OUT, "wb") as f:
    f.write(hdr)
    for name, dt, nd, sh, G_, o, n in entries:
        f.write(struct.pack("<64sII4IIIQQQQ", name.encode(), dt, nd, *sh, G_, 0, base + o, n, 0, 0))
    f.write(b"\0" * (base - f.tell()))
    for st, b in blobs:
        f.seek(base + st); f.write(b)
print(OUT, len(entries), "entries", os.path.getsize(OUT), "bytes", file=sys.stderr)
