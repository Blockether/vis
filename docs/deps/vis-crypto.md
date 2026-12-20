# vis-crypto dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| `sha2` | SHA-256 fingerprints of tagged public keys | SHA-256 and CPU dispatch; no default features |
| `ring` | Encrypt offline recovery kits with PBKDF2 and ChaCha20-Poly1305 | Optional native `recovery` feature; adds C and assembly backends when not already linked |
| `zeroize` | Wipe owned seed buffers on drop, including failed imports | Vector wipe and memory fence; `alloc` only |
| `ml-dsa` | ML-DSA-65 signatures | Lattice arithmetic and SHAKE; no default features |
| `ed25519-dalek` | Strict Ed25519 verification and signing | Curve arithmetic and CPU backends; no default features |
| `base64ct` | Unpadded JWS base64url | Encoder and decoder with `alloc` |
| `serde`, `serde_json` | Read and write General JWS objects | Derived codecs and JSON parser; shared workspace versions |

The gateway's `identity-bootstrap` and SQLite's `authority` features opt in.
The numbers below include both signature backends and JWS together. They
exclude `recovery`. Shared dependencies and link-time optimization mean
these are not additive costs for the gateway or Companion.

## Signature costs

Raw lengths in bytes, before headers and base64url:

| Algorithm | Secret seed | Public key | Signature |
| --- | ---: | ---: | ---: |
| ML-DSA-65 | 32 | 1,952 | 3,309 |
| Ed25519 | 32 | 32 | 64 |
| Both | 64 | 1,984 | 3,373 |

These are stored seeds, not expanded working keys. The separate ML-KEM-768
key format reserves 64 seed bytes and 1,184 public bytes. It does not sign.

The release probe signs `{"browser":true}` with the delegation context at
epoch zero. Its General JWS is **4,859 bytes** on all three engines. Each
sign call derives keys from fixed public test seeds and encodes the JWS.
Verification starts with the public pair and checks the encoded JWS.
The probe requires the original to pass and a changed document to fail.
It accepts no input keys or documents.

Apple M1 Max, macOS arm64, Rust 1.100.1, workspace release profile. Times
in milliseconds, median of 11 batch means after one warm-up batch. Each
signature batch runs 32 operations. One fixed message and key pair do not
estimate latency across keys or workloads.

| Engine | Sign | Verify | Empty start | Probe start | Start delta |
| --- | ---: | ---: | ---: | ---: | ---: |
| Native | 1.267 | 0.350 | 2.604 | 2.673 | +0.069 |
| Chromium 159.0.8154.6 WASM | 2.553 | 0.787 | 0.045 | 0.046 | +0.001 |
| WebKit 27.2 WASM | 2.156 | 0.781 | 0.526 | 0.357 | −0.169 |

Native start measures one process launch through exit without signing.
Browser start measures repeated instantiation of a compiled module in
batches of at least 10 ms or 4,096 instances. Neither measures application
startup. Small or negative deltas are noise, not evidence of a speedup.
The first in-memory compile and instantiation after engine warm-up took
0.4/0.2 ms (empty/probe) in Chromium and 1/1 ms in WebKit. These are single
observations, not cold browser launches. They exclude network and file I/O.

| Release file, uncompressed bytes | Empty | Probe | Delta |
| --- | ---: | ---: | ---: |
| macOS arm64 | 286,016 | 402,752 | +116,736 |
| wasm32-unknown-unknown | 15,236 | 173,817 | +158,581 |

The delta includes the timing and output code. The empty native program
also reads the argument list. Neither example runs in production.

## Repeat the measurement

Use the pinned toolchain with the WASM target and Companion's Playwright
browsers. On macOS, if `rust-objcopy` cannot load `libLLVM.dylib`, set
`DYLD_FALLBACK_LIBRARY_PATH="$(rustc --print sysroot)/lib"` for the native
build. Do not compare unstripped output to stripped output.

```sh
cargo build --locked -p vis-crypto --release --example signature_cost --example cost_baseline
cargo build --locked -p vis-crypto --release --example signature_cost --example cost_baseline --target wasm32-unknown-unknown
node tests/crypto_cost.mjs
```
