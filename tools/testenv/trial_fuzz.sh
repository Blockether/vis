#!/usr/bin/env bash
# Standalone Linux x86_64 trial. Only run the CLI in the offline container.
set -euo pipefail
export PATH=/usr/bin:/bin LC_ALL=C

fail() { printf '%s\n' "$*" >&2; exit 1; }

[[ $# == 1 && ( $1 == prepare || $1 == run ) ]] || fail 'usage: bash -eu trial_fuzz.sh prepare|run'
[[ $(uname -sm) == 'Linux x86_64' ]] || fail 'expected Linux x86_64'
mode=$1
if [[ $mode == run ]]; then
    [[ $PWD == /work && $HOME == /work/home ]] || fail 'expected /work and HOME=/work/home'
fi
entry=$(find . -mindepth 1 -maxdepth 1 -print -quit)
[[ -z $entry ]] || fail 'expected an empty working directory'

"$TRIAL_INTERPRETER" -I - "$mode" <<'PY'
import hashlib
import json
import os
import re
import subprocess
import sys
import tarfile
import tomllib
from pathlib import Path

ROOT = "cargo-fuzz-0.13.2"
ROOT_SHA = "5acfd01930e49823e58c30dd8012d3338a620377d7c7d4cc140ca4b2169400e2"
TARGET = "x86_64-unknown-linux-gnu"
CRATES = "https://static.crates.io/crates"
# xz_hash entries in the official channel-rust-1.100.1.toml.
# Manifest SHA-256: 5b7037aed7436905b9c8ebc5af92554df9e045408a294a8f08f216ff7687d273
RUST_DIST = "https://static.rust-lang.org/dist/2026-11-27"
RUST = {
    f"cargo-1.100.1-{TARGET}": "f0a81f7ea2e3238e85fadb3b9f5bc03111ed368697a04dd350567f6ed836d638",
    f"rustc-1.100.1-{TARGET}": "e8e8f0a79da23a7526aea34f2da59e96ea8f51e4ef5e5a3831f71f41e63a495e",
    f"rust-std-1.100.1-{TARGET}": "27c6ff8ce7d6a968dc98c74e0c214a92a1e7b61d7c2b027189040bc649a4bdc1",
}
DEP_COUNT = 100


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def verify(path, expected):
    if path.is_symlink() or not path.is_file():
        raise ValueError(f"not a regular input: {path}")
    if digest(path) != expected:
        raise ValueError(f"SHA-256 mismatch: {path}")


def download(url, path, expected):
    subprocess.run([
        "curl", "-q", "-fsSL", "--retry", "3", "--proto", "=https",
        "--proto-redir", "=https", "-o", path, url,
    ], check=True)
    verify(path, expected)


def archive_members(archive, root):
    members = archive.getmembers()
    seen = set()
    for member in members:
        parts = member.name.split("/")
        if (parts[0] != root or any(part in ("", ".", "..") for part in parts)
                or (len(parts) == 1 and not member.isdir())
                or not (member.isdir() or member.isfile()) or member.name in seen):
            raise ValueError(f"unexpected archive entry: {member.name!r}")
        seen.add(member.name)
    return members


def locked_crates(archive):
    # The published package hash authenticates this lockfile.
    with tarfile.open(archive, "r:gz") as source:
        archive_members(source, ROOT)
        with source.extractfile(f"{ROOT}/Cargo.lock") as lockfile:
            raw_lock = lockfile.read()
    lock = tomllib.loads(raw_lock.decode("utf-8"))
    if lock["version"] != 4:
        raise ValueError("unexpected lockfile format")
    deps = {}
    roots = []
    for pkg in lock["package"]:
        name, version = pkg["name"], pkg["version"]
        if "source" not in pkg:
            roots.append((name, version))
            continue
        checksum = pkg["checksum"]
        crate = f"{name}-{version}"
        if (pkg["source"] != "registry+https://github.com/rust-lang/crates.io-index"
                or not re.fullmatch(r"[A-Za-z0-9_-]+", name)
                or not re.fullmatch(r"[0-9]+\.[0-9]+\.[0-9]+(?:[-+][A-Za-z0-9.+-]+)?", version)
                or not re.fullmatch(r"[0-9a-f]{64}", checksum)
                or crate in deps or name == "libfuzzer-sys"):
            raise ValueError(f"unexpected locked crate: {crate}")
        deps[crate] = name, checksum
    if roots != [("cargo-fuzz", "0.13.2")] or len(deps) != DEP_COUNT:
        raise ValueError(f"unexpected lockfile roots or dependency count: {roots}, {len(deps)}")
    print(f"lock_sha256={hashlib.sha256(raw_lock).hexdigest()} locked_registry_crates={len(deps)}", flush=True)
    return deps


def extract(path, root, dest, mode):
    with tarfile.open(path, mode) as archive:
        archive.extractall(dest, members=archive_members(archive, root), filter="data")


def prepare(dest):
    root = dest / f"{ROOT}.crate"
    download(f"{CRATES}/cargo-fuzz/{root.name}", root, ROOT_SHA)
    deps = locked_crates(root)
    for crate, (name, checksum) in deps.items():
        download(f"{CRATES}/{name}/{crate}.crate", dest / f"{crate}.crate", checksum)
    for part, checksum in RUST.items():
        download(f"{RUST_DIST}/{part}.tar.xz", dest / f"{part}.tar.xz", checksum)
    print(f"prepared_registry_crates={len(deps)} rust_archives={len(RUST)} root_sha256={ROOT_SHA}")


def unpack(inputs, dest):
    root = inputs / f"{ROOT}.crate"
    verify(root, ROOT_SHA)
    try:
        verify(root, "0" * 64)
    except ValueError as error:
        if not str(error).startswith("SHA-256 mismatch:"):
            raise
        print("negative_control=wrong_package_hash_rejected")
    else:
        raise ValueError("wrong package hash accepted")
    deps = locked_crates(root)
    extract(root, ROOT, dest, "r:gz")
    vendor = dest / "vendor"
    vendor.mkdir()
    for crate, (_, checksum) in deps.items():
        archive = inputs / f"{crate}.crate"
        verify(archive, checksum)
        extract(archive, crate, vendor, "r:gz")
        directory = vendor / crate
        files = {path.relative_to(directory).as_posix(): digest(path)
                 for path in sorted(directory.rglob("*")) if path.is_file()}
        with (directory / ".cargo-checksum.json").open("x", encoding="utf-8") as metadata:
            json.dump({"files": files, "package": checksum}, metadata)
    for part, checksum in RUST.items():
        archive = inputs / f"{part}.tar.xz"
        verify(archive, checksum)
        extract(archive, part, dest, "r:xz")
        print(f"rust_archive={archive.name} sha256={checksum}")
    print(f"vendored_registry_crates={len(deps)} root_sha256={ROOT_SHA}")


if sys.argv[1] == "prepare":
    prepare(Path.cwd())
else:
    inputs = Path("/inputs")
    if not os.statvfs(inputs).f_flag & os.ST_RDONLY:
        raise ValueError("/inputs must be read-only")
    unpack(inputs, Path.cwd())
PY

[[ $mode == run ]] || exit 0

mkdir -p "$HOME/.cargo"
cat > "$HOME/.cargo/config.toml" <<'CARGO'
[source.crates-io]
replace-with = "vendored-sources"
[source.vendored-sources]
directory = "/work/vendor"
CARGO

in_trial() {
    env -i HOME=/work/home PATH=/usr/bin:/bin LC_ALL=C RUSTC=/work/toolchain/bin/rustc "$@"
}

target=x86_64-unknown-linux-gnu
for part in rustc rust-std cargo; do
    in_trial bash "$part-1.100.1-$target/install.sh" --prefix=/work/toolchain --disable-ldconfig
done
rustc_version=$(in_trial /work/toolchain/bin/rustc --version)
[[ $rustc_version == 'rustc 1.100.1 '* ]] || fail "unexpected compiler: $rustc_version"
printf '%s\n' "$rustc_version"
in_trial /work/toolchain/bin/cargo --version
in_trial /work/toolchain/bin/cargo build --locked --offline --bin cargo-fuzz \
    --manifest-path /work/cargo-fuzz-0.13.2/Cargo.toml --target-dir /work/target --target "$target"

cli=/work/target/$target/debug/cargo-fuzz
in_trial "$cli" --version > version.txt
printf 'cargo-fuzz 0.13.2\n' | cmp -s - version.txt || fail 'unexpected cargo-fuzz version'
in_trial "$cli" --help > help.txt
grep -Eq '^Usage: cargo-fuzz .+$' help.txt || fail 'missing cargo-fuzz usage'
grep -Fxq 'Commands:' help.txt || fail 'missing cargo-fuzz command list'
grep -Eq '^  -h, --help[[:space:]]' help.txt || fail 'missing cargo-fuzz help option'
grep -Eq '^  -V, --version[[:space:]]' help.txt || fail 'missing cargo-fuzz version option'
cat version.txt help.txt
printf '%s\n' 'cargo-fuzz CLI: 2/2 checks passed (--version, --help)'
