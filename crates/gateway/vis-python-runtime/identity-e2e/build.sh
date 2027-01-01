#!/usr/bin/env bash
# Build the isolated Linux identity E2E artifacts from the repository root.
# Full mode stages assets beside the LOCAL binary. Both modes copy them to
# debug/identity-remote beside the separately pinned REMOTE binary.
# Reuse mode uses the Cargo-built signer or the
# Lima signer in debug/browser_join.wasm. VIS_BUILD_IDENTITY_SIGNER overrides both.
set -euo pipefail
umask 077

fail() { printf 'identity-build: %s\n' "$*" >&2; exit 1; }
usage() { fail 'usage: bash build.sh PRIVATE_WORK_DIR [--reuse-assets]'; }

[[ $# == 1 || $# == 2 ]] || usage
reuse=${2-}
[[ $# == 1 || $reuse == --reuse-assets ]] || usage
[[ $(uname -s) == Linux ]] || fail 'Linux is required'
[[ -f tools/release/release && -f rust-toolchain.toml ]] || fail 'run from the repository root'

work=$(realpath -e -- "$1") || fail 'create the private work directory first'
[[ -d $work && -O $work && $(stat -c %a -- "$work") == 700 ]] || fail 'the work directory must be owned by you and mode 700'
case "$work/" in
    /tmp/*|/var/tmp/*) fail 'use a private work directory outside system temporary directories' ;;
esac

[[ ${CARGO_TARGET_DIR-} == /* ]] || fail 'CARGO_TARGET_DIR must be absolute'
target=$(realpath -m -- "$CARGO_TARGET_DIR")
[[ $target != "$(realpath -m -- target)" ]] || fail 'use a dedicated CARGO_TARGET_DIR, not the repository target directory'
[[ ! -L $target/debug && ! -L $target/debug/vis ]] || fail 'debug and debug/vis must not be symlinks'
[[ -z ${CARGO_BUILD_TARGET-} ]] || fail 'unset CARGO_BUILD_TARGET for the native gateway build'
command -v cargo >/dev/null || fail 'cargo is required'
command -v jq >/dev/null || fail 'jq is required'
export CARGO_TARGET_DIR="$target"
built_signer="$target/wasm32-unknown-unknown/release/examples/browser_join.wasm"
export CARGO_PROFILE_DEV_DEBUG="${CARGO_PROFILE_DEV_DEBUG:-0}"
export CARGO_PROFILE_TEST_DEBUG="${CARGO_PROFILE_TEST_DEBUG:-0}"
export CARGO_INCREMENTAL="${CARGO_INCREMENTAL:-0}"
run="$work/run"
case "$target/" in
    "$run/"*) fail 'CARGO_TARGET_DIR must be outside the run directory' ;;
esac
if [[ ! -e $run && ! -L $run ]]; then mkdir -m 700 -- "$run"; fi
[[ -d $run && ! -L $run && -O $run && $(stat -c %a -- "$run") == 700 ]] || fail 'the run directory must be owned by you and mode 700'
(
    shopt -s nullglob dotglob
    entries=("$run"/*)
    [[ ${#entries[@]} == 0 ]]
) || fail 'the run directory must be empty'
export VIS_BUILD_IDENTITY_ROOT="$run/fed/gateway"
# Development Identity serving requires an untagged debug build.
unset VIS_VERSION

stage_assets() (
    local arch platform triple python staging resources asset
    arch=$(uname -m)
    case $arch in
        x86_64) platform=linux-x64 ;;
        aarch64) platform=linux-arm64 ;;
        *) fail "unsupported Linux architecture: $arch" ;;
    esac
    triple="$arch-unknown-linux-gnu"
    python=${VENV_PYTHON:-.venv/bin/python}
    [[ -x $python ]] || fail 'create .venv with Python 3.12+ or set VENV_PYTHON'
    "$python" -I -c 'import sys; sys.exit(sys.version_info < (3, 12))' || fail 'Python 3.12+ is required'
    command -v curl >/dev/null || fail 'curl is required to fetch the locked jail'
    command -v node >/dev/null || fail 'Node.js is required to build Companion'
    [[ -x apps/vis-companion/node_modules/.bin/vite ]] || fail 'run npm ci in apps/vis-companion'
    [[ ! -e $target/debug/vis-web-dev/index.html ]] || fail 'a dev web bundle would shadow the identity E2E web bundle'

    cargo build --locked -p vis-crypto --example browser_join --release --target wasm32-unknown-unknown
    resources="$target/debug/resources"
    [[ ! -L $resources ]] || fail 'debug/resources must not be a symlink'
    mkdir -p -- "$resources"
    staging=$(mktemp -d -- "$target/debug/.identity-assets.XXXXXX")
    trap 'rm -rf -- "$staging"' EXIT

    "$python" -I -B - "$triple" "$staging" "$platform" <<'PY'
import runpy
import subprocess
import sys
from pathlib import Path

release = runpy.run_path("tools/release/release")
target, output, platform = sys.argv[1:]
staging = Path(output)
release["stage_jail"](target, staging)
package = staging / "python-runtime"
subprocess.run([
    sys.executable, "-I", "-B", "crates/gateway/vis-python-runtime/build-package.py",
    platform, package,
], check=True)
_, runtime_id, version = release["validate_runtime"](package)
# The fresh store discovers its only version by ID. It creates its own review marker.
installed = staging / "runtimes" / runtime_id / version
installed.parent.mkdir(parents=True)
package.rename(installed)
PY

    # Use the same license-checked web build as CI.
    (
        cd apps/vis-companion
        node scripts/version.mjs
        node scripts/license-check.mjs web-builds "$staging/companion"
    )
    [[ -s $staging/companion/dist-web/index.html ]] || fail 'Companion build did not produce index.html'
    for asset in vis-jail runtimes; do
        rm -rf -- "$resources/$asset"
        mv -T -- "$staging/$asset" "$resources/$asset"
    done
    rm -rf -- "$target/debug/vis-web"
    mv -T -- "$staging/companion/dist-web" "$target/debug/vis-web"
)

rm -f -- "$work/fixture"
if [[ $reuse == --reuse-assets ]]; then
    signer=$built_signer
    if [[ ! -s $signer ]]; then signer="$target/debug/browser_join.wasm"; fi
    VIS_BUILD_IDENTITY_SIGNER=${VIS_BUILD_IDENTITY_SIGNER:-$signer}
else
    stage_assets
    VIS_BUILD_IDENTITY_SIGNER=$built_signer
fi
[[ -s $VIS_BUILD_IDENTITY_SIGNER ]] || fail "missing browser signer: $VIS_BUILD_IDENTITY_SIGNER"
VIS_BUILD_IDENTITY_SIGNER=$(realpath -e -- "$VIS_BUILD_IDENTITY_SIGNER")
export VIS_BUILD_IDENTITY_SIGNER

package=(--locked -p vis-gateway-server --features identity-bootstrap)
# Reuse the same effective web bundle as the LOCAL binary, including a guest's
# prebuilt dev bundle. REMOTE needs only that one bundle beside its executable.
web="$target/debug/vis-web"
if [[ -f $target/debug/vis-web-dev/index.html ]]; then web="$target/debug/vis-web-dev"; fi
[[ -d $target/debug/resources/runtimes && -e $target/debug/resources/vis-jail && -s $web/index.html ]] ||
    fail 'missing staged runtime, jail or Companion assets'
remote_bundle="$target/debug/identity-remote"
[[ ! -L $remote_bundle ]] || fail 'debug/identity-remote must not be a symlink'
remote_staging=$(mktemp -d -- "$target/debug/.identity-remote.XXXXXX")
trap 'rm -rf -- "$remote_staging"' EXIT
VIS_BUILD_IDENTITY_ROOT="$run/remote/installation/gateway" cargo build "${package[@]}" --bin vis
[[ -x $target/debug/vis ]] || fail 'Cargo did not produce the REMOTE binary'
cp -p -- "$target/debug/vis" "$remote_staging/vis"
cp -a -- "$target/debug/resources/." "$remote_staging/resources"
cp -a -- "$web/." "$remote_staging/vis-web"

# Build LOCAL last so the existing debug/vis path also remains the CLI binary.
cargo build "${package[@]}" --bin vis
[[ -x $target/debug/vis ]] || fail 'Cargo did not produce debug/vis'

fixture=$(cargo test "${package[@]}" --lib --no-run --message-format=json-render-diagnostics |
    jq -ser '[.[] | select(.reason == "compiler-artifact" and .target.name == "vis_gateway_server"
                  and .target.kind == ["lib"] and .profile.test and .executable != null) | .executable]
        | if length == 1 then .[0] else error("expected one gateway unit test executable") end')
[[ $fixture == "$target/debug/"* && -x $fixture ]] || fail 'Cargo did not produce the private gateway unit test executable'
fixture_tmp=$(mktemp -- "$work/.fixture.XXXXXX")
trap 'rm -rf -- "$remote_staging"; rm -f -- "$fixture_tmp"' EXIT
rm -rf -- "$remote_bundle"
mv -T -- "$remote_staging" "$remote_bundle"
printf '%s\n' "$fixture" > "$fixture_tmp"
mv -T -- "$fixture_tmp" "$work/fixture"
