#!/usr/bin/env bash
# Stage pinned inputs on the host. Run only in the offline trial container.
set -euo pipefail
export PATH=/usr/bin:/bin LC_ALL=C

readonly dist=https://static.rust-lang.org/dist/2026-10-27
readonly target=x86_64-unknown-linux-gnu
readonly revision=16d1ffac17ad8b739e32483ac2e65fe7e1804977
readonly checksums=(
    '34f3d9bf04640a082e561310f3f258846397f4cf64a2bcfebcea96ebf18e2572  channel-rust-nightly.toml'
    "aa9ff307e7d1c2970456484cbc69575eb4ac22c00a8cf5338b63cc09ceb3c889  miri-nightly-$target.tar.xz"
    "b741cb5b0f1d75d83b52412a8565b13fcf69afef6e73d7b1d57d15c3c2d327ec  cargo-nightly-$target.tar.xz"
    "23364ff3e720e67d008d34e28bc0e1ea98e9c2b83837828248dd1c047ec4905f  rustc-nightly-$target.tar.xz"
    "3c43042ff1f1d67b2a8192ebf3439de1964789e844044cc9383171e7ab1d71d3  rust-std-nightly-$target.tar.xz"
    'a93702df5593f45fe549b38ec589d33f503fa9966c1bbfd933ff8d8b4997726c  rust-src-nightly.tar.xz'
)

fail() {
    printf 'Miri trial: %s\n' "$*" >&2
    exit 1
}

verify_inputs() (
    cd "$1"
    printf '%s\n' "${checksums[@]}" | sha256sum --strict -c
)

prepare() {
    local entry name
    for entry in "${checksums[@]}"; do
        name=${entry##* }
        curl -fsSL --retry 3 "$dist/$name" -o "$name"
    done
    verify_inputs .
}

unpack() {
    local archive=$1 component=$2 dir
    tar -xJf "/inputs/$archive.tar.xz" -C "$trial/unpack" --no-same-owner
    # Merge the binary and library payloads without invoking the installers.
    for dir in "$trial/unpack/$archive/$component"/{bin,lib}; do
        if [[ -d $dir ]]; then
            cp -a -- "$dir" "$toolchain/"
        fi
    done
    rm -rf -- "$trial/unpack/$archive"
}

check_vendor() {
    "$TRIAL_INTERPRETER" -I - "$MIRI_LIB_SRC" <<'PY'
import json
from pathlib import Path
import sys
import tomllib

library = Path(sys.argv[1])
lock = tomllib.loads((library / "Cargo.lock").read_text())
registry = "registry+https://github.com/rust-lang/crates.io-index"
packages = [pkg for pkg in lock["package"] if "source" in pkg]
if len(packages) != 31 or any(pkg["source"] != registry for pkg in packages):
    sys.exit("unexpected dependency sources or count in the rust-src lockfile")
expected = {f'{pkg["name"]}-{pkg["version"]}': pkg["checksum"] for pkg in packages}
actual = {
    path.name: json.loads((path / ".cargo-checksum.json").read_text())["package"]
    for path in (library / "vendor").iterdir()
}
if actual != expected:
    sys.exit("rust-src vendor does not match the shipped lockfile")
print(f"Miri sysroot inputs: {len(actual)} vendored packages match the shipped lockfile")
PY
}

fixture() {
    cat > Cargo.toml <<'TOML'
[package]
name = "miri-trial"
version = "0.0.0"
edition = "2024"
publish = false

[lib]
path = "lib.rs"

[features]
invalid-read = []
TOML
    cat > Cargo.lock <<'TOML'
version = 4

[[package]]
name = "miri-trial"
version = "0.0.0"
TOML
    cat > lib.rs <<'RUST'
#[cfg(test)]
#[test]
fn smoke() {
    assert!(cfg!(miri));
    let value = Box::new(42_u8);
    assert_eq!(*value, 42);

    #[cfg(feature = "invalid-read")]
    {
        fn read(ptr: *const u8) -> u8 {
            unsafe { *ptr }
        }
        let _ = read(std::ptr::null());
    }
}
RUST
}

miri() {
    "$toolchain/bin/cargo-miri" miri "$@"
}

run() {
    [[ $0 == /trial.sh && $PWD == /work && $HOME == /work/home ]] ||
        fail 'run requires /trial.sh, cwd /work, and HOME=/work/home in the offline container'
    [[ $(uname -sm) == 'Linux x86_64' ]] || fail 'Linux x86_64 required'
    verify_inputs /inputs

    trial=$(mktemp -d /work/miri-trial.XXXXXXXX)
    trap 'rm -rf -- "$trial"' EXIT
    toolchain=$trial/toolchain
    mkdir -p "$HOME" "$trial/unpack" "$toolchain" "$trial/tmp" "$trial/fixture"
    unpack "rustc-nightly-$target" rustc
    unpack "cargo-nightly-$target" cargo
    unpack "miri-nightly-$target" miri-preview
    unpack "rust-std-nightly-$target" "rust-std-$target"
    unpack rust-src-nightly rust-src

    unset MIRIFLAGS
    export TMPDIR="$trial/tmp" CARGO_HOME="$trial/cargo-home" CARGO_NET_OFFLINE=true
    export CARGO_TERM_COLOR=never CARGO_BUILD_JOBS=2
    export CARGO="$toolchain/bin/cargo" RUSTC="$toolchain/bin/rustc"
    export MIRI_LIB_SRC="$toolchain/lib/rustlib/src/rust/library"
    export MIRI_SYSROOT="$trial/sysroot"

    check_vendor
    # Miri builds a generated workspace. Its registry can see only the exact
    # packages in the shipped lockfile, even if Cargo rewrites the workspace lock.
    mkdir "$CARGO_HOME"
    cat > "$CARGO_HOME/config.toml" <<TOML
[source.crates-io]
replace-with = "rust-src-vendor"

[source.rust-src-vendor]
directory = "$MIRI_LIB_SRC/vendor"
TOML

    "$CARGO" --version
    "$RUSTC" -vV | tee "$trial/rustc.log"
    grep -Fx "commit-hash: $revision" "$trial/rustc.log"
    miri --version | tee "$trial/miri.log"
    grep -Eq '^miri 0\.1\.0([ (]|$)' "$trial/miri.log" || fail 'wrong Miri version'

    cd "$trial/fixture"
    fixture
    miri setup --target "$target" 2>&1 | tee "$trial/setup.log"
    [[ $(grep -cF 'A sysroot for Miri is now available in' "$trial/setup.log") == 1 ]] ||
        fail 'expected one new Miri sysroot'

    miri test --frozen --lib --target "$target" 2>&1 | tee "$trial/pass.log"
    [[ $(grep -xcF 'running 1 test' "$trial/pass.log") == 1 &&
        $(grep -xcF 'test smoke ... ok' "$trial/pass.log") == 1 &&
        $(grep -cE '^test result: ok\. 1 passed; 0 failed; 0 ignored; 0 measured; 0 filtered out;' "$trial/pass.log") == 1 ]] ||
        fail 'expected exactly one passing test and no skips'

    local status=0
    miri test --frozen --lib --target "$target" --features invalid-read > "$trial/fail.log" 2>&1 || status=$?
    cat "$trial/fail.log"
    [[ $status != 0 && $(grep -xcF 'running 1 test' "$trial/fail.log") == 1 &&
        $(grep -cF 'error: Undefined Behavior:' "$trial/fail.log") == 1 ]] &&
        grep -Fq 'null pointer' "$trial/fail.log" || fail 'expected Miri to reject the null read'
    printf 'Miri %s nightly-2026-10-27: 1 pass; 1 expected UB rejection (exit %s)\n' "$target" "$status"
}

case "${1:-}:$#" in
    prepare:1) prepare ;;
    run:1) run ;;
    *) fail 'usage: bash -eu SCRIPT {prepare|run}' ;;
esac
