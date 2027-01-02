//! CLI dispatch for an already pinned session. No discovery or token fallback.
pub mod agent;
pub(crate) mod remote;

use super::portal::hex;
use vis_cli::{Arguments, GatewayClient, GatewayCommand, Globals, Name, Output};
use vis_identity_client::{NativeClient, Pinned, Status};

pub struct Launcher<'a, 'key, T>(pub &'a mut NativeClient<'key, T>);

impl<T> std::fmt::Debug for Launcher<'_, '_, T> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Launcher(..)")
    }
}

impl<T: Pinned> Launcher<'_, '_, T> {
    /// Execute a CLI invocation in this pinned session. No daemon, local store,
    /// lease or command-line destination may replace the trusted channel.
    pub fn command(&mut self, args: impl IntoIterator<Item = String>) -> Output {
        execute_command(self, args)
    }
}

fn output(status: Status) -> Output {
    Output::stdout(format!(
        "Gateway: {}\nAuthenticated native device: {}\n",
        hex(&status.gateway),
        hex(&status.device)
    ))
}

fn execute_command(
    client: &mut impl GatewayClient,
    args: impl IntoIterator<Item = String>,
) -> Output {
    let (globals, command) = vis_cli::parse(args);
    let vis_cli::Command::Gateway(command, args) = command else {
        return Output::user_error("Expected a native gateway command.");
    };
    client.execute(&globals, command, args)
}

fn status_request(globals: &Globals, command: GatewayCommand, args: &Arguments) -> bool {
    command == GatewayCommand::Status
        && globals.gateway.is_none()
        && globals.gateway_token.is_none()
        && !args.flag(Name::Db)
}

impl<T: Pinned> GatewayClient for Launcher<'_, '_, T> {
    fn execute(&mut self, globals: &Globals, command: GatewayCommand, args: Arguments) -> Output {
        if status_request(globals, command, &args)
            && let Ok(out) = self.0.status()
        {
            return output(out);
        }
        Output::user_error("Native gateway request refused.")
    }
}
