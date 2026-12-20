#[path = "../pack.rs"]
mod pack;

fn main() -> std::io::Result<()> {
    pack::pack(&["src/repl_driver.py"])
}
