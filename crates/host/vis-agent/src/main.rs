use std::process::ExitCode;

#[cfg(not(feature = "full"))]
fn main() -> ExitCode {
    vis_agent::main(vis_gateway::main_with, "vis-micro")
}

#[cfg(feature = "full")]
fn main() -> ExitCode {
    vis_agent::main(vis_gateway::main_full_with, "vis")
}
