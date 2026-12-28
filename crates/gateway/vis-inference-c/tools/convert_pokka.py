"""Convert a Pokka Q8 bundle to one TSTT file (version 5): int8 weights with one scale per row."""
import json, struct, sys
import numpy as np

src, dst = sys.argv[1], sys.argv[2]
with open(src + "/model.safetensors", "rb") as f:
    head = json.loads(f.read(struct.unpack("<Q", f.read(8))[0])); start = f.tell()
raw = np.memmap(src + "/model.safetensors", np.uint8, "r", start)
KIND = {"F32": np.float32, "F16": np.float16, "U32": np.uint32}
def get(name):
    t = head[name]; a, b = t["data_offsets"]
    return np.frombuffer(raw[a:b].tobytes(), KIND[t["dtype"]]).reshape(t["shape"])
out = []
def f32(name, x): out.append((name, 0, np.asarray(x, np.float32), None))
def f16(name, x): out.append((name, 4, np.asarray(x, np.float16), None))
def i8(name, p):
    q = get(p + ".weight"); n = q.shape[0]; q = q.view(np.uint8).reshape(n, -1)
    s, b = get(p + ".scales").astype(np.float32), get(p + ".biases").astype(np.float32)
    w = q.reshape(n, s.shape[1], -1) * s[..., None] + b[..., None]; w = w.reshape(n, -1)
    scale = np.abs(w).max(1) / 127; scale[scale == 0] = 1
    out.append((name + ".w", 1, np.clip(np.rint(w / scale[:, None]), -127, 127).astype(np.int8), scale))
    f32(name + ".b", get(p + ".bias") if p + ".bias" in head else np.zeros(n))
F, V = "flow_lm.", "vocos."
f16("embed", get(F + "conditioner.embed.weight")); f32("bos_voice", get(F + "bos_before_voice").ravel())
f32("bos", get(F + "bos_emb")); f32("mean", get(F + "emb_mean")); f32("std", get(F + "emb_std"))
f32("speaker.w", get(F + "speaker_proj_weight")); f32("input.w", get(F + "input_linear.weight"))
f32("out_norm", get(F + "out_norm.weight")); f32("eos.w", get(F + "out_eos.weight")); f32("eos.b", get(F + "out_eos.bias"))
for i in range(28):
    p, o = f"{F}transformer.layers.{i}.", f"l{i}."
    for a, b in (("in", "self_attn.in_proj"), ("out", "self_attn.out_proj"), ("ff1", "linear1"), ("ff2", "linear2")): i8(o + a, p + b)
    for a, b in (("n1", "norm1"), ("n1p", "norm1_post"), ("n2", "norm2"), ("n2p", "norm2_post"), ("qn", "self_attn.q_norm"), ("kn", "self_attn.k_norm")): f32(o + a, get(p + b + ".weight"))
    k = p + "self_attn.v_res_logit"
    f32(o + "lam", 1 / (1 + np.exp(-get(k).astype(np.float64).ravel())) if k in head else np.zeros(4))
N = F + "flow_net."
f32("f.in.w", get(N + "input_proj.weight")); f32("f.in.b", get(N + "input_proj.bias")); f32("f.t", get(N + "t_const"))
f32("f.out.w", get(N + "final_layer.linear.weight")); f32("f.out.b", get(N + "final_layer.linear.bias"))
i8("f.cond", N + "cond_embed"); i8("f.mod", N + "fused_adaln")
for i in range(6):
    p = f"{N}res_blocks.{i}."; i8(f"f{i}.a", p + "mlp.0"); i8(f"f{i}.b", p + "mlp.2")
    f32(f"f{i}.ln.g", get(p + "in_ln.weight")); f32(f"f{i}.ln.b", get(p + "in_ln.bias"))
f32("v.pre.w", get(V + "pre_conv.conv.weight").reshape(640, 96)); f32("v.pre.b", get(V + "pre_conv.conv.bias"))
for a, b in (("pre", "pre_norm"), ("up", "up_norm"), ("fin", "final_norm")): f32(f"v.{a}.ln.g", get(V + b + ".weight")); f32(f"v.{a}.ln.b", get(V + b + ".bias"))
i8("v.up", V + "up_proj"); i8("v.head", V + "head")
for i in range(10):
    p = f"{V}blocks.{i}."; i8(f"v{i}.a", p + "pwconv1"); i8(f"v{i}.b", p + "pwconv2"); f32(f"v{i}.gamma", get(p + "gamma"))
    f32(f"v{i}.dw.w", get(p + "dwconv.conv.weight").reshape(640, 7).T); f32(f"v{i}.dw.b", get(p + "dwconv.conv.bias"))
    f32(f"v{i}.ln.g", get(p + "norm.weight")); f32(f"v{i}.ln.b", get(p + "norm.bias"))
up = lambda x: (x + 63) // 64 * 64
at = up(76 + 128 * len(out)); entries, blobs = [], []
for name, kind, x, scale in out:
    a = at; at = up(a + x.nbytes); blobs.append((a, x.tobytes())); so = sn = 0
    if scale is not None:
        scale = scale.astype(np.float32); so, sn = at, scale.nbytes; at = up(so + sn); blobs.append((so, scale.tobytes()))
    shape = list(x.shape) + [1] * (4 - x.ndim)
    entries.append(struct.pack("<64s8I4Q", name.encode(), kind, x.ndim, *shape, x.shape[-1] if kind == 1 else 0, 0, a, x.nbytes, so, sn))
hp = [1024, 28, 16, 4, 3072, 768, 6, 32, 12161, 640, 10, 1920, 24000] + [0] * 3
with open(dst, "wb") as f:
    f.write(b"TSTT" + struct.pack("<18I", 5, len(out), *hp) + b"".join(entries))
    for a, b in blobs: f.write(b"\0" * (a - f.tell())); f.write(b)
    f.write(b"\0" * (at - f.tell()))
print(len(out), at)
