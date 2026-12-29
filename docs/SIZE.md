# Size

`.github/scripts/check --full` prints the gateway executable size in bytes.

- `tools/release/release` prints archive and executable sizes separately. [Release builds](RELEASE.md).
- Compare stripped builds with `wc -c` on the same target, toolchain and release settings. Record before and after sizes. Add each dependency's use and cost in `docs/deps/<crate>.md`.
- Keep `opt-level = "z"`. With `opt-level = 3` and stable Rust on macOS arm64, `vis` grew from 21,972,016 to 36,866,480 bytes and `vis-bench` was not faster.
- `ruzstd`, `serde_json` and `vis-codec` use `opt-level = 3`. On macOS arm64 `vis` grew from 22,188,232 to 22,336,984 bytes. In `vis-bench load`, `mixed.40`, the gateway used 1.6 cores, not 1.8, and a long session opened in 6.7 ms, not 9.5 ms (p50 of 6 runs).
- `miniz_oxide` uses `opt-level = 3` too. `vis` grew by 16,240 bytes and gzip needs a quarter less time.
- Measure full `regex`, YAML libraries and embedded catalogs before adding them to Vis. Use direct matchers for fixed internal patterns.

For a small-standard-library measurement on macOS arm64:

```sh
rustup toolchain install nightly-2026-10-27 --profile minimal --component rust-src
VIS_BUILD_JOBS=2 VIS_RELEASE_STD=small tools/build --release \
    --target aarch64-apple-darwin -p vis-gateway-server --bin vis
```

Use `tools/size/size-report <unstripped-binary>` for symbol sizes. Pass the matching archive with `--sqlite-archive` or include constant data with `--macho-constants`. `--limit` defaults to 20 rows per table. Set `VIS_RELEASE_STD=stable` for the Mach-O link map below.

```sh
mkdir -p target
cat > target/macho-map-cc <<'SH'
#!/bin/sh
exec /usr/bin/cc -Wl,-map,"$VIS_LINK_MAP" "$@"
SH
chmod +x target/macho-map-cc
VIS_LINK_MAP="$PWD/target/vis.map" \
CARGO_TARGET_AARCH64_APPLE_DARWIN_LINKER="$PWD/target/macho-map-cc" \
CARGO_PROFILE_RELEASE_STRIP=none \
  tools/build --release --target aarch64-apple-darwin -p vis-gateway-server \
  --bin vis
tools/size/size-link-map target/vis.map target/vis \
  --image target/aarch64-apple-darwin/release/vis \
  --asset crates/gateway/vis-gateway-core/src/routes/openapi.gen.json.zst
head -201 target/vis-text.tsv
```

Both tools take `--llvm-prefix` to locate LLVM tools and repeatable `--asset` paths for embedded files such as `.zst`. The map tool requires `--image` with assets or `--require-owned`.
To attribute more bytes, pass matching `--assembly` (from `--emit=asm,link`) and `--archive-dir`. Save `-modules.json` for `--module-map` in place of the archives to reproduce `-text.tsv`, `-const.tsv` and `-owners.tsv`. `--require-owned` fails on unowned text or constants.
