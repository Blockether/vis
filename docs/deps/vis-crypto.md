# vis-crypto dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| `sha2` | SHA-256 fingerprints of tagged public keys | SHA-256 and CPU dispatch; no default features |
| `zeroize` | Wipe owned seed buffers on drop, including failed imports | Vector wipe and memory fence; `alloc` only |

Both versions are already in the workspace lockfile. No application links this crate yet.
