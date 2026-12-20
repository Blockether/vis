//! Empty release executable for the signature_cost size and startup comparison.
fn main() {
    #[cfg(not(target_arch = "wasm32"))]
    assert!(std::env::args_os().nth(1).is_none());
}
