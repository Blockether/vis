"""Write tiny random-weight .tstt models (f32, int8, int4) with the exact tensor layout of tools/convert.py, so the
loader and forward-pass tests run without the real 13M-parameter model. Python standard library only.

  python3 tests/mk_tiny_model.py OUTDIR      -> OUTDIR/tiny.{f32,q8,q4}.tstt (Conformer, 'striding' x4 subsampling)
                                                and OUTDIR/tinyfc.{f32,q8,q4}.tstt (FastConformer, 'dw_striding' x8, C=32 != d)
                                                and OUTDIR/tinytdt.{f32,q8,q4,f16}.tstt (tinyfc + a TDT head, format
                                                version 2; f16: every matrix as IEEE half, dtype 4)
"""
import math, os, random, struct, sys

L, d, H, dff, K, nvocab = 2, 16, 2, 32, 5, 7
TH, TJ, DURS, MAXSYM = 16, 32, [0, 1, 2, 3, 4], 10  # TDT head of the tinytdt models
out = sys.argv[1]
os.makedirs(out, exist_ok=True)
rnd = random.Random(1234)
vocab = ["<unk>", "▁a", "b", "▁c", "de", "▁", "s"]
assert len(vocab) == nvocab


def mat(n, k, a=0.3):
    return [[rnd.uniform(-a, a) for _ in range(k)] for _ in range(n)]


def vec(n, a=0.1, c=0.0):
    return [c + rnd.uniform(-a, a) for _ in range(n)]


def build(fc, tdt=False):
  C = 32 if fc else d
  T = []  # (name, rows-or-flat, quantizable)
  T.append(("fe.window", [0.5 - 0.5 * math.cos(2 * math.pi * i / 399) for i in range(400)], False))
  fb = [[0.0] * 257 for _ in range(80)]
  for m in range(80):  # triangular-ish filters so every mel bin has a non-empty range
      c = 1 + m * 3
      for j in range(max(0, c - 2), min(257, c + 3)):
          fb[m][j] = 1.0 - abs(j - c) / 3
  T.append(("fe.fb", fb, False))
  T.append(("sub.conv0.w", mat(9, C), False))
  T.append(("sub.conv0.b", vec(C), False))
  if fc:
      for o in ("2", "3"):
          T.append((f"sub.dw{o}.w", mat(9, C), False)); T.append((f"sub.dw{o}.b", vec(C), False))
          T.append((f"sub.pw{o}.w", mat(C, C, 0.2), True)); T.append((f"sub.pw{o}.b", vec(C), False))
      T.append(("sub.out.w", mat(d, 10 * C, 0.05), True))
  else:
      T.append(("sub.conv2.w", mat(d, 9 * d, 0.1), True))
      T.append(("sub.conv2.b", vec(d), False))
      T.append(("sub.out.w", mat(d, 20 * d, 0.05), True))
  T.append(("sub.out.b", vec(d), False))
  for i in range(L):
      o = f"l{i}."
      for f in ("1", "2"):
          T.append((o + f"ffn{f}.ln.g", vec(d, 0.1, 1.0), False)); T.append((o + f"ffn{f}.ln.b", vec(d), False))
          T.append((o + f"ffn{f}.l1.w", mat(dff, d), True)); T.append((o + f"ffn{f}.l1.b", vec(dff), False))
          T.append((o + f"ffn{f}.l2.w", mat(d, dff), True)); T.append((o + f"ffn{f}.l2.b", vec(d), False))
      T.append((o + "att.ln.g", vec(d, 0.1, 1.0), False)); T.append((o + "att.ln.b", vec(d), False))
      for p in ("q", "k", "v", "o"):
          T.append((o + f"att.{p}.w", mat(d, d), True)); T.append((o + f"att.{p}.b", vec(d), False))
      T.append((o + "att.pos.w", mat(d, d), True))
      T.append((o + "att.u", vec(d), False)); T.append((o + "att.v_bias", vec(d), False))
      T.append((o + "conv.ln.g", vec(d, 0.1, 1.0), False)); T.append((o + "conv.ln.b", vec(d), False))
      T.append((o + "conv.pw1.w", mat(2 * d, d), True)); T.append((o + "conv.pw1.b", vec(2 * d), False))
      T.append((o + "conv.dw.w", mat(K, d), False)); T.append((o + "conv.dw.b", vec(d), False))
      T.append((o + "conv.pw2.w", mat(d, d), True)); T.append((o + "conv.pw2.b", vec(d), False))
      T.append((o + "out.ln.g", vec(d, 0.1, 1.0), False)); T.append((o + "out.ln.b", vec(d), False))
  T.append(("dec.w", mat(nvocab + 1, d), True))
  T.append(("dec.b", vec(nvocab + 1), False))
  if tdt:  # same layout as tools/convert.py --tdt; quantized like convert.py: int8 in q8 and q4 files
      T.append(("tdt.gx", mat(nvocab + 1, 4 * TH, 1.0), "q8"))
      T.append(("tdt.whh.w", mat(4 * TH, TH, 0.5), "q8"))
      T.append(("tdt.pred.w", mat(TJ, TH, 0.5), "q8")); T.append(("tdt.pred.b", vec(TJ), False))
      T.append(("tdt.enc.w", mat(TJ, d, 0.5), "q8")); T.append(("tdt.enc.b", vec(TJ), False))
      T.append(("tdt.out.w", mat(nvocab + 1 + len(DURS), TJ, 0.5), "q8")); T.append(("tdt.out.b", vec(nvocab + 1 + len(DURS)), False))
  return T, C


def shape_of(a):
    return (len(a), len(a[0])) if isinstance(a[0], list) else (len(a),)


def flat(a):
    return [x for r in a for x in r] if isinstance(a[0], list) else a


def write(path, quant, T, C, fc, tdt=False):
    blobs, entries, off = [], [], 0

    def add(b):
        nonlocal off
        off = (off + 63) & ~63
        blobs.append((off, b)); s = off; off += len(b); return s

    for name, a, q in T:
        sh = shape_of(a)
        if q and quant == "f16":
            f = flat(a)
            o1 = add(struct.pack(f"<{len(f)}e", *f))
            entries.append((name, 4, sh, 0, o1, 2 * len(f), 0, 0))
        elif q and quant != "f32":
            n, k = sh
            if quant == "q8" or q == "q8":
                qv, sc = [], []
                for r in a:
                    s = max(abs(x) for x in r) / 127 or 1.0
                    sc.append(s); qv += [max(-127, min(127, round(x / s))) for x in r]
                o1 = add(struct.pack(f"<{n * k}b", *qv)); o2 = add(struct.pack(f"<{n}f", *sc))
                entries.append((name, 1, sh, k, o1, n * k, o2, 4 * n))
            else:
                G = 16
                qv, sc = [], []
                for r in a:
                    for g in range(k // G):
                        grp = r[g * G:(g + 1) * G]
                        s = struct.unpack("<e", struct.pack("<e", max(abs(x) for x in grp) / 7 or 1e-3))[0]
                        sc.append(s); qv += [max(-8, min(7, round(x / s))) for x in grp]
                packed = bytes(((qv[2 * i] & 15) | ((qv[2 * i + 1] & 15) << 4)) for i in range(len(qv) // 2))
                o1 = add(packed); o2 = add(struct.pack(f"<{len(sc)}e", *sc))
                entries.append((name, 2, sh, G, o1, len(packed), o2, 2 * len(sc)))
        else:
            f = flat(a)
            o1 = add(struct.pack(f"<{len(f)}f", *f))
            entries.append((name, 0, sh, 0, o1, 4 * len(f), 0, 0))
    vb = b"\0".join(t.encode() for t in vocab) + b"\0"
    o1 = add(vb); entries.append(("vocab", 3, (len(vb),), 0, o1, len(vb), 0, 0))
    if tdt:
        cb = bytes([MAXSYM, len(DURS)] + DURS)
        o1 = add(cb); entries.append(("tdt.cfg", 3, (len(cb),), 0, o1, len(cb), 0, 0))
    hp = [L, d, H, dff, K, 80, 512, 160, 400, nvocab, nvocab, C, 0, 1 if fc else 0, TH if tdt else 0, TJ if tdt else 0]
    hdr = struct.pack("<4sII16I", b"TSTT", 2 if tdt else 1, len(entries), *hp)
    base = (len(hdr) + 128 * len(entries) + 63) & ~63
    with open(path, "wb") as fh:
        fh.write(hdr)
        for name, dt, sh, G, a1, n1, a2, n2 in entries:
            s4 = list(sh) + [1] * (4 - len(sh))
            fh.write(struct.pack("<64sII4IIIQQQQ", name.encode(), dt, len(sh), *s4, G, 0, base + a1, n1, (base + a2) if n2 else 0, n2))
        fh.write(b"\0" * (base - fh.tell()))
        for s, b in blobs:
            fh.write(b"\0" * (base + s - fh.tell())); fh.write(b)


for fc, tdt, stem in ((False, False, "tiny"), (True, False, "tinyfc"), (True, True, "tinytdt")):
    T, C = build(fc, tdt)
    for q in ("f32", "q8", "q4") + (("f16",) if tdt else ()):
        write(os.path.join(out, f"{stem}.{q}.tstt"), q, T, C, fc, tdt)


def write_cohere(path, quant):
    Le, de, He, dke, dffe, ksz, Cc, nmel = 2, 32, 2, 16, 32, 5, 16, 32
    Ld, dd, Hd, Hkv, dkd, dffd, Vc, maxlen = 1, 32, 2, 1, 16, 32, 32, 32
    T = []
    T.append(("fe.window", [0.5 - 0.5 * math.cos(2 * math.pi * i / 399) for i in range(400)], False))
    fb = [[0.0] * 257 for _ in range(nmel)]
    for m in range(nmel):
        c = 1 + m * 7
        for j in range(max(0, c - 2), min(257, c + 3)):
            fb[m][j] = 1.0 - abs(j - c) / 3
    T.append(("fe.fb", fb, False))
    T.append(("sub.conv0.w", mat(9, Cc), False)); T.append(("sub.conv0.b", vec(Cc), False))
    for o in ("2", "3"):
        T.append((f"sub.dw{o}.w", mat(9, Cc), False)); T.append((f"sub.dw{o}.b", vec(Cc), False))
        T.append((f"sub.pw{o}.w", mat(Cc, Cc, 0.2), True)); T.append((f"sub.pw{o}.b", vec(Cc), False))
    T.append(("sub.out.w", mat(de, (nmel // 8) * Cc, 0.05), True)); T.append(("sub.out.b", vec(de), False))
    for i in range(Le):
        o = f"e{i}."
        for f in ("1", "2"):
            T.append((o + f"ffn{f}.ln", vec(de, 0.1, 1.0), False))
            T.append((o + f"ffn{f}.gate.w", mat(dffe, de), True)); T.append((o + f"ffn{f}.gate.b", vec(dffe), False))
            T.append((o + f"ffn{f}.up.w", mat(dffe, de), True));   T.append((o + f"ffn{f}.up.b", vec(dffe), False))
            T.append((o + f"ffn{f}.down.w", mat(de, dffe), True)); T.append((o + f"ffn{f}.down.b", vec(de), False))
        T.append((o + "att.ln", vec(de, 0.1, 1.0), False))
        for p in ("q", "k", "v"):
            T.append((o + f"att.{p}.w", mat(de, de), True))
        T.append((o + "att.o.w", mat(de, de), True)); T.append((o + "att.o.b", vec(de), False))
        T.append((o + "att.qn", vec(dke, 0.1, 0.25), False)); T.append((o + "att.kn", vec(dke, 0.1, 1.0), False))
        T.append((o + "conv.ln", vec(de, 0.1, 1.0), False))
        T.append((o + "conv.pw1.w", mat(2 * de, de), True)); T.append((o + "conv.pw1.b", vec(2 * de), False))
        T.append((o + "conv.dw.w", mat(ksz, de), False)); T.append((o + "conv.dw.b", vec(de), False))
        T.append((o + "conv.pw2.w", mat(de, de), True)); T.append((o + "conv.pw2.b", vec(de), False))
    T.append(("e.final_ln", vec(de, 0.1, 1.0), False))
    for i in range(Ld):
        o = f"d{i}."
        T.append((o + "s.ln", vec(dd, 0.1, 1.0), False))
        T.append((o + "s.q.w", mat(dd, dd), True)); T.append((o + "s.k.w", mat(Hkv * dkd, dd), True))
        T.append((o + "s.v.w", mat(Hkv * dkd, dd), True)); T.append((o + "s.o.w", mat(dd, dd), True))
        T.append((o + "s.qn", vec(dkd, 0.1, 0.25), False)); T.append((o + "s.kn", vec(dkd, 0.1, 1.0), False))
        T.append((o + "x.ln", vec(dd, 0.1, 1.0), False))
        T.append((o + "x.q.w", mat(dd, dd), True)); T.append((o + "x.k.w", mat(dd, de), True))
        T.append((o + "x.v.w", mat(dd, de), True)); T.append((o + "x.o.w", mat(dd, dd), True))
        T.append((o + "x.qn", vec(dkd, 0.1, 0.25), False)); T.append((o + "x.kn", vec(dkd, 0.1, 1.0), False))
        T.append((o + "m.ln", vec(dd, 0.1, 1.0), False))
        T.append((o + "m.gate.w", mat(dffd, dd), True)); T.append((o + "m.up.w", mat(dffd, dd), True))
        T.append((o + "m.down.w", mat(dd, dffd), True))
    T.append(("d.final_ln", vec(dd, 0.1, 1.0), False))
    T.append(("d.emb.w", mat(Vc, dd), "q8"))

    cvocab = ["<unk>", "<|nospeech|>", "<pad>", "<|endoftext|>", "<|startoftranscript|>", "<|pnc|>",
              "<|startofcontext|>", "<|verbatim|>", "<|clean|>", "<|unklang|>", "<|en|>", "<|ja|>",
              "<0xC3>", "<0xA9>", "<0xFF>", "▁"] + [f"▁w{i}" for i in range(Vc - 16)]
    tmeta = [0xFFFF] * 12 + [0x01C3, 0x01A9, 0x01FF, 0x0000] + [0x0000] * (Vc - 16)
    blobs, entries, off = [], [], 0

    def add(b):
        nonlocal off
        off = (off + 63) & ~63
        blobs.append((off, b)); s = off; off += len(b); return s

    for name, a, q in T:
        sh = shape_of(a)
        if q and quant == "f16":
            f = flat(a); o1 = add(struct.pack(f"<{len(f)}e", *f))
            entries.append((name, 4, sh, 0, o1, 2 * len(f), 0, 0))
        elif q and quant != "f32":
            n, k = sh
            if quant == "q8" or q == "q8":
                qv, sc = [], []
                for r in a:
                    s = max(abs(x) for x in r) / 127 or 1.0
                    sc.append(s); qv += [max(-127, min(127, round(x / s))) for x in r]
                o1 = add(struct.pack(f"<{n * k}b", *qv)); o2 = add(struct.pack(f"<{n}f", *sc))
                entries.append((name, 1, sh, k, o1, n * k, o2, 4 * n))
            else:
                G = 16; qv, sc = [], []
                for r in a:
                    for g in range(k // G):
                        grp = r[g * G:(g + 1) * G]
                        s = struct.unpack("<e", struct.pack("<e", max(abs(x) for x in grp) / 7 or 1e-3))[0]
                        sc.append(s); qv += [max(-8, min(7, round(x / s))) for x in grp]
                packed = bytes(((qv[2 * i] & 15) | ((qv[2 * i + 1] & 15) << 4)) for i in range(len(qv) // 2))
                o1 = add(packed); o2 = add(struct.pack(f"<{len(sc)}e", *sc))
                entries.append((name, 2, sh, G, o1, len(packed), o2, 2 * len(sc)))
        else:
            f = flat(a); o1 = add(struct.pack(f"<{len(f)}f", *f))
            entries.append((name, 0, sh, 0, o1, 4 * len(f), 0, 0))
    vb = b"\0".join(t.encode("utf-8") for t in cvocab) + b"\0"
    o1 = add(vb); entries.append(("vocab", 3, (len(vb),), 0, o1, len(vb), 0, 0))
    tm = struct.pack(f"<{Vc}H", *tmeta)
    o1 = add(tm); entries.append(("tok.meta", 3, (len(tm),), 0, o1, len(tm), 0, 0))
    cb = struct.pack("<30I4fI", 1, 1, Le, de, He, dke, dffe, ksz, Cc, nmel, 512, 160, 400,
                     Ld, dd, Hd, Hkv, dkd, dffd, Vc, maxlen,
                     3, 4, 2, 15, 6, 5, 7, 8, 9, 2.44140625e-10, 2.44140625e-10, 10000.0, 10000.0, 2)
    cb += struct.pack("<4sI4sI", b"en\0\0", 10, b"ja\0\0", 11)
    o1 = add(cb); entries.append(("cohere.cfg", 3, (len(cb),), 0, o1, len(cb), 0, 0))
    hp = [Le, de, He, dffe, ksz, nmel, 512, 160, 400, Vc, Cc, Ld, dd, Hd, Hkv, dffd]
    hdr = struct.pack("<4sII16I", b"TSTT", 3, len(entries), *hp)
    base = (len(hdr) + 128 * len(entries) + 63) & ~63
    with open(path, "wb") as fh:
        fh.write(hdr)
        for name, dt, sh, G, a1, n1, a2, n2 in entries:
            s4 = list(sh) + [1] * (4 - len(sh))
            fh.write(struct.pack("<64sII4IIIQQQQ", name.encode(), dt, len(sh), *s4, G, 0, base + a1, n1, (base + a2) if n2 else 0, n2))
        fh.write(b"\0" * (base - fh.tell()))
        for s, b in blobs:
            fh.write(b"\0" * (base + s - fh.tell())); fh.write(b)


for q in ("f32", "q8", "q4", "f16"):
    write_cohere(os.path.join(out, f"tinycohere.{q}.tstt"), q)
print(f"wrote {out}/tiny*, tinyfc*, tinytdt*, and tinycohere.{{f32,q8,q4,f16}}.tstt")
