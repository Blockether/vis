# vis-codec fuzz pilot

Coverage-guided fuzzing of the `vis-codec` decoders with `cargo-fuzz` 0.13.2 on `libfuzzer-sys` 0.4.13 (FUZZ-01). `fuzz/` is its own workspace: it adds nothing to the product lockfile and no CI job runs it. The owner approved a scoped exception for the NCSA in `libfuzzer-sys` 0.4.13 only: development, tests and CI. No product linkage, no redistribution of test binaries, notices preserved, upgrades need fresh approval. `deny.toml` is unchanged.

## Targets

| Target | Code under test |
| --- | --- |
| `wire_json` | `wire::parse_json`, canonical and engine JSON, `text_projection`, `etag::weak_etag` |
| `sse_decoder` | `sse::Decoder` fed whole, in chunks of 1 to 256 bytes, after `resume_from`, and under a frame limit from 1 to 4081 bytes |
| `zstd_frame` | `compression::decompress` on raw frames and a compress, decompress round trip for inputs up to 1 KiB |
| `attachment_unpack` | `attachment::unpack` with codec and stored presence taken from the first byte |
| `base64_text` | `base64_decode` and a round trip through `base64_encode` |
| `space_id` | `is_uuid`, `SpaceId::parse` and a round trip over `to_bytes` |

## Budgets

`fuzz/src/budget.rs` holds the budgets. `tests/fuzz_replay.rs` in `vis-codec` runs the same code.

| Budget | Value | How it holds |
| --- | --- | --- |
| Length | 4096 bytes | `budget::run` returns early on a longer input |
| Allocation | 8 MiB of live Rust heap above the start of a run | a counting global allocator checks after each successful allocation and aborts the process. It is a threshold on Rust allocations, not a cap on the whole heap: the check runs after the allocation that crossed it, so one allocation may overshoot before the abort |
| Recursion | 128 levels of JSON nesting | the target counts brackets outside strings and requires the parser to reject deeper text |
| Decoded size | 1 MiB | passed as `max_size` to `decompress` and `unpack`; asserted on returned and re-encoded text |

Assumption: `serde_json` refuses nesting beyond 128 levels, which is its own limit. `MAX_DEPTH` relies on it. The replay test checks the boundary at 127 and 128.

## Command

Needs a C++ compiler and a nightly toolchain for the instrumented build (`-Zsanitizer=address`). `cargo-fuzz` 0.13.2 was built from its reviewed source on stable 1.100.1. The targets were built with `nightly-2026-10-27`.

```sh
cd fuzz
RUSTUP_TOOLCHAIN=nightly-2026-10-27 cargo-fuzz run wire_json corpus/wire_json -- \
  -max_len=4096 -rss_limit_mb=2048 -timeout=25 -seed=1 -max_total_time=120 -print_final_stats=1
```

## Results

Final campaigns of 120 seconds per target, on `ca54816297` plus the pilot files, Ubuntu 24.04 aarch64 under Lima. No target crashed, aborted or timed out. No artifact was written.

| Target | Runs | Coverage | Features | Corpus | Peak RSS |
| --- | ---: | ---: | ---: | ---: | ---: |
| `wire_json` | 2,101,886 | 2277 | 10576 | 2083 | 542 MB |
| `sse_decoder` | 1,154,766 | 301 | 1878 | 501 | 571 MB |
| `zstd_frame` | 438,354 | 1719 | 5341 | 805 | 182 MB |
| `attachment_unpack` | 5,338,438 | 1128 | 3613 | 684 | 496 MB |
| `base64_text` | 19,266,796 | 165 | 582 | 175 | 478 MB |
| `space_id` | 26,332,395 | 250 | 302 | 99 | 478 MB |

Two earlier `sse_decoder` stops were assertion errors in the harness, not decoder defects. Both inputs pass with the final harness. The pilot found one product defect, reported as `td-ff7704`: the SSE decoder copies the stored id into every event, so 4095 bytes of input produce 599,476 bytes of event fields.

### Repeatability

Two fresh runs per target from an empty corpus, with `-seed=7` and a fixed run count:

| Target | Runs | Run A: coverage, corpus files | Run B: coverage, corpus files | Same corpus |
| --- | ---: | --- | --- | --- |
| `wire_json` | 170,000 | 1346, 879 | 1346, 879 | yes |
| `sse_decoder` | 500,000 | 301, 499 | 301, 505 | no |
| `zstd_frame` | 36,000 | 1419, 296 | 1227, 290 | no |
| `attachment_unpack` | 440,000 | 1020, 470 | 959, 438 | no |
| `base64_text` | 1,600,000 | 165, 172 | 165, 173 | no |
| `space_id` | 2,200,000 | 244, 103 | 246, 101 | no |

`-use_cmp=0` made two `zstd_frame` runs of 60,000 identical (343 files, coverage 1146). It did not make `attachment_unpack` identical, and disabled ASLR did not change `zstd_frame`. The cause of the remaining differences is not known. A campaign without artifacts is a sample, not a proof. Every saved input is run again under the budgets by `fuzz_replay`.

### Negative controls

- An allocation budget of 4 KiB aborts on `wire_json/depth-127.json`: exit 134, `vis-fuzz: allocation budget exceeded`.
- A changed package checksum in `fuzz/Cargo.lock` fails the build: `checksum for cc v1.13.0 changed between lock files`.
- A changed vendored source fails the build: `the listed checksum ... has changed`.
- `vendor.py` rejects a `.crate` file whose SHA-256 differs from the lock file.

## Seeds

`crates/wire/vis-codec/tests/fuzz_seeds/<target>/` holds the manual seeds and the minimized campaign corpus. The corpus comes from `libFuzzer -set_cover_merge=1`. It kept the coverage of the full corpus and lost at most one feature per target, in 1,729 files. With the manual seeds the directory is 445 KB. `cargo test -p vis-codec --test fuzz_replay` replays every seed under the budgets wherever the workspace tests run. No CI run has included the pilot yet.

To refresh the corpus, run a campaign into a scratch directory, then run `fuzz/target/<triple>/release/<target> -set_cover_merge=1 <new-dir> <scratch-dir>` and copy the files into the seed directory.
