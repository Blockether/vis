# vis-codec dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| `serde` | Writes an SSE frame straight from its type | Already linked by each crate with a contract type |
| `serde_json` | Keeps wire order and exact large integers | Parser, value types and `indexmap` for order |
| `ring` | SHA-256 for ETags, payloads and packages. Finds the CPU instructions at run time on macOS, Linux and Windows, x64 and Arm. | Already linked by the gateway for TLS. 16 KB over `sha2` in a test binary without TLS |
| `parking_lot` | `lock::Lock`, the lock of all state that tasks share: no poison, one word, no system call without a wait | Already linked by the gateway for file search. 3 crates with `lock_api` and `parking_lot_core` |
| `ruzstd` | Read and write Zstandard frames. Checksum uses `hash`. | Decoder, fastest encoder and xxHash in Rust |

## SHA-256

All crates except `vis-crypto` hash with `vis_codec::etag::Sha256`. `sha2` 0.10 used no CPU instructions on Arm. Its `asm` feature does not build on Windows, and `sha2` 0.11 does not detect them on Windows on Arm.

Apple M4 Max arm64, Rust 1.100.1, release profile, best of 7 runs.

| Hash | 64 MiB | 1 KiB |
| --- | ---: | ---: |
| `sha2` 0.10.9 | 225 MB/s | 4,821 ns |
| `sha2` 0.11.3, `opt-level = 3` | 2,028 MB/s | 538 ns |
| `ring` 0.17.14 | 2,205 MB/s | 543 ns |

## Zstandard

The codec compresses the embedded assets, session snapshots, requests to providers and the rows of the store from 1 KiB. The `zstd` CLI can recover the exact input from encoder output.

`ruzstd` 0.9.1 omits the size in its header. The codec adds it without changing blocks or checksum. The decoder checks size and window limits before allocation, then length, checksum and frame end.

Each thread keeps one encoder and one decoder. The matcher of the codec (`compression/blocks.rs`) finds the same matches as the one of `ruzstd` with a table of the size of the payload, so the frames have the same bytes.

Apple M4 Max arm64, Rust 1.101.0, release profile, 20 runs after three warmups, 1 MiB of session-like JSON.

| Encoder | Frame bytes | Percent of input | Encode | Decode |
| --- | ---: | ---: | ---: | ---: |
| `ruzstd` fastest | 138,732 | 13.23% | 2.704 ms | 0.896 ms |

```sh
cargo run -j3 --release -p vis-codec --example measure_zstd -- target/codec-pure
zstd -qd -c target/codec-pure.zst | cmp - target/codec-pure.json
```
