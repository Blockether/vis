# vis-codec dependencies

| Name | Reason | Wasm state | Size cost |
| --- | --- | --- | --- |
| `vis-contract` | Generated SSE frame size limit | Yes | Constant only |
| `serde_json` | Ordered objects keep supplied wire order. Arbitrary precision keeps large integers exact. | Pure Rust. | JSON parser and value types; insertion order adds `indexmap`. |
| `sha2` | SHA-256 for ETags and stored payload digests. | Pure Rust fallback; no host API. | Digest and SHA-256 only. |
| `ruzstd` | Read and write standard Zstandard frames. Verify the frame checksum with its `hash` feature. | Pure Rust, default in both hosts. | Decoder, fastest encoder and xxHash. No C library. |
| `zstd` | Optional level 3 encoder for the native `zstd-c` feature. | Not linked on wasm, even with `zstd-c` set. | Adds native `libzstd` encoder code. Off by default. |

## Zstandard

Stores written by earlier Vis versions use standard Zstandard frames.
`tests/reference/storage-codec.visj` contains the exact contract JSON document
(`contract/fixtures/storage-codec.json`, without the fixture's final LF) in a
recorded frame of such a store. The test checks its expanded bytes and tags.
Both encoders also write frames that the `zstd` CLI expands to the exact
original bytes.

`ruzstd` 0.9.1 does not put the size in its encoder header. The codec writes a
sized header before returning the frame; block bytes and checksum stay the same.
The decoder checks size and window limits before allocation, then checks the
actual length, checksum and end of frame. Both feature sets use the same decoder.

Measurements on Apple M4 Max (arm64), Rust 1.100.1, release profile, 20 runs
following three warmups. The fixed sample is 1 MiB of session-like JSON.

| Encoder | Frame bytes | Percent of input | Encode | Decode |
| --- | ---: | ---: | ---: | ---: |
| `ruzstd` fastest | 138,732 | 13.23% | 5.983 ms | 1.920 ms |
| `zstd` level 3 | 114,023 | 10.87% | 1.715 ms | 2.857 ms |

Reproduce the sample and timings with:

```sh
cargo run -j3 --release -p vis-codec --example measure_zstd -- target/codec-pure
cargo run -j3 --release -p vis-codec --example measure_zstd --features zstd-c -- target/codec-native
zstd -qd -c target/codec-pure.zst | cmp - target/codec-pure.json
zstd -qd -c target/codec-native.zst | cmp - target/codec-native.json
```

