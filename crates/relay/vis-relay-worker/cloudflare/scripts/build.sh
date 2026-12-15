#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")/../../../../.."
if [[ $(uname) == Darwin && -x /opt/homebrew/opt/llvm/bin/clang ]]; then
  export CC_wasm32_unknown_unknown=${CC_wasm32_unknown_unknown:-/opt/homebrew/opt/llvm/bin/clang}
fi
CARGO_PROFILE_RELEASE_STRIP=debuginfo cargo build --locked -j2 --release --target wasm32-unknown-unknown -p vis-relay-worker
wasm-bindgen --target web --out-dir crates/relay/vis-relay-worker/cloudflare/wasm \
  "${CARGO_TARGET_DIR:-target}/wasm32-unknown-unknown/release/vis_relay_worker.wasm"
# Wrangler imports a compiled module, not raw wasm exports.
rm crates/relay/vis-relay-worker/cloudflare/wasm/vis_relay_worker_bg.wasm.d.ts
