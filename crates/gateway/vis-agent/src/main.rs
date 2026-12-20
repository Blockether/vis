use std::process::ExitCode;

fn main() -> ExitCode {
    if let Some(result) = vis_gateway_server::language_worker() {
        if let Err(error) = result {
            eprintln!("{error}");
            return ExitCode::FAILURE;
        }
        return ExitCode::SUCCESS;
    }
    vis_agent::main(vis_gateway_server::main_with, "vis")
}
