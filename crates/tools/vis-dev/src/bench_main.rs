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

#[cfg(unix)]
mod bench;

#[cfg(unix)]
fn main() -> std::io::Result<()> {
    vis_dev::run(bench::run)
}

#[cfg(not(unix))]
fn main() -> std::io::Result<()> {
    Err(std::io::Error::other("vis-bench requires Unix"))
}
