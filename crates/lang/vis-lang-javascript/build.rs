#[path = "../pack.rs"]
mod pack;

fn main() -> std::io::Result<()> {
    pack::pack(&[
        "src/driver/core.mjs",
        "src/driver/resolve.mjs",
        "src/driver/cancel.cjs",
        "src/driver/nest.cjs",
        "src/driver.mjs",
    ])
}
