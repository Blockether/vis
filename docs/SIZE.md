# Size

`vis-micro` has no executable size limit. It leaves out local inference, decision models, speech recognition and speech synthesis.

- `bin/check` prints both gateway executable sizes in bytes. It allows up to 3 MiB more for `vis`.
- `bin/release` prints archive and executable sizes separately. [Release builds](RELEASE.md).
- Compare stripped builds with `wc -c` on the same target, toolchain and release settings. Record before and after sizes. Add each dependency's use and cost in `docs/deps/<crate>.md`.
- Measure full `regex`, YAML libraries and embedded catalogs before adding them to Micro. Use direct matchers for fixed internal patterns.

For a small-standard-library measurement on macOS arm64:

```sh
rustup toolchain install nightly-2026-10-27 --profile minimal --component rust-src
VIS_BUILD_JOBS=2 VIS_RELEASE_STD=small bin/build --release \
    --target aarch64-apple-darwin -p vis-gateway --bin vis-micro --no-default-features
```

Use `bin/size-report <unstripped-binary>` for symbol sizes. Pass the matching archive with `--sqlite-archive` or include constant data with `--macho-constants`. `--limit` defaults to 20 rows per table. Set `VIS_RELEASE_STD=stable` for the Mach-O link map below.

```sh
mkdir -p target
cat > target/macho-map-cc <<'SH'
#!/bin/sh
exec /usr/bin/cc -Wl,-map,"$VIS_LINK_MAP" "$@"
SH
chmod +x target/macho-map-cc
VIS_LINK_MAP="$PWD/target/vis-micro.map" \
CARGO_TARGET_AARCH64_APPLE_DARWIN_LINKER="$PWD/target/macho-map-cc" \
CARGO_PROFILE_RELEASE_STRIP=none \
  bin/build --release --target aarch64-apple-darwin -p vis-gateway \
  --bin vis-micro --no-default-features
bin/size-link-map target/vis-micro.map target/vis-micro \
  --image target/aarch64-apple-darwin/release/vis-micro \
  --asset crates/core/vis-core/src/routes/openapi.gen.json.zst
head -201 target/vis-micro-text.tsv
```

Both tools take `--llvm-prefix` to locate LLVM tools and repeatable `--asset` paths for embedded files such as `.zst` and `.json.gz`. The map tool requires `--image` with assets or `--require-owned`.
To attribute more bytes, pass matching `--assembly` (from `--emit=asm,link`) and `--archive-dir`. Save `-modules.json` for `--module-map` in place of the archives to reproduce `-text.tsv`, `-const.tsv` and `-owners.tsv`. `--require-owned` fails on unowned text or constants.
