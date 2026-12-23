#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

fn main() -> std::io::Result<()> {
    vis_dev::run(vis_dev::lint_ratchet::workspace)
}
