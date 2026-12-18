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

No application links this crate yet. A standalone macOS arm64 release probe for both signature libraries added 116,088 bytes over an empty program, excluding JWS.
