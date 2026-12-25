//! The launcher without the gateway, for the install tests. The real program holds all of it.
//! Each test version is a new file, and macOS checks each new program at its first start.
use std::{
    io::{self, Write as _},
    process::ExitCode,
};

fn main() -> ExitCode {
    vis_agent::main(|args| engine(&args), "vis")
}

/// The installer asks each new engine for its version.
fn engine(args: &[String]) -> io::Result<()> {
    if args == ["--version"] {
        return writeln!(io::stdout(), "vis-agent dev");
    }
    Err(io::Error::other(format!("no engine for {args:?}")))
}
