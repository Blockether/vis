use std::process::ExitCode;

fn main() -> ExitCode {
    vis_agent::main(vis_gateway_server::main_with, "vis")
}
