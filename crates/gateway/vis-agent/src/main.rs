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

use std::{
    io::{self, Write as _},
    process::ExitCode,
};

fn main() -> ExitCode {
    if let Some(result) = vis_gateway_server::rust_driver() {
        if let Err(error) = result {
            // The exit code still tells the failure when standard error is closed.
            writeln!(io::stderr(), "{error}").unwrap_or_default();
            return ExitCode::FAILURE;
        }
        return ExitCode::SUCCESS;
    }
    vis_agent::main(vis_gateway_server::main_with, "vis")
}
