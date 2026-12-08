use std::process::ExitCode;

fn main() -> ExitCode {
    vis_agent::main(vis_gateway::main_with, "vis")
}
