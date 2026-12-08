# vis-codec dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| `vis-contract` | Generated SSE frame size limit | Constant only |
| `serde_json` | Keeps wire order and exact large integers | Parser, value types and `indexmap` for order |
| `sha2` | ETags and stored payload digests | Digest and SHA-256 only |
| `ruzstd` | Read and write Zstandard frames. Checksum uses `hash`. | Decoder, fastest encoder and xxHash in Rust |

## Zstandard

The compatibility test expands the older store frame in `tests/snapshots/storage-codec.visj` and checks its bytes and tags against `contract/fixtures/storage-codec.json` without the final LF. The `zstd` CLI can also recover the exact input from encoder output.

`ruzstd` 0.9.1 omits the size in its header. The codec adds it without changing blocks or checksum. The decoder checks size and window limits before allocation, then length, checksum and frame end.

Apple M4 Max arm64, Rust 1.100.1, release profile, 20 runs after three warmups, 1 MiB of session-like JSON.

| Encoder | Frame bytes | Percent of input | Encode | Decode |
| --- | ---: | ---: | ---: | ---: |
| `ruzstd` fastest | 138,732 | 13.23% | 5.983 ms | 1.920 ms |

```sh
cargo run -j3 --release -p vis-codec --example measure_zstd -- target/codec-pure
zstd -qd -c target/codec-pure.zst | cmp - target/codec-pure.json
```
