//! What starts a stdio MCP server and what lives as long as it, for each operating system.

use std::{
    fs, io,
    path::{Path, PathBuf},
};
use vis_config::Sandboxes;
use vis_contract::config::McpStdio;
use vis_gateway_core::{
    ApiError,
    mcp::{Definition, fault},
};

use crate::host::runtime::WorkerAuthority;

pub(super) struct Jail {
    pub home: PathBuf,
    pub root: Option<PathBuf>,
    /// With `jail.mcp_stdio` of the host, the server runs in the jail of the operating system.
    pub sandboxes: Sandboxes,
}

impl Jail {
    /// Start a server with `spawn` on a blocking thread. `spawn` gets the sandboxes
    /// only if the server must run in the jail.
    pub(super) async fn start<T: Send + 'static>(
        &self,
        definition: Definition,
        spawn: impl FnOnce(&Path, Option<PathBuf>, Option<&Sandboxes>, &McpStdio) -> io::Result<T>
        + Send
        + 'static,
    ) -> Result<T, ApiError> {
        let home = self.home.clone();
        let root = self.root.clone();
        let confined = self.sandboxes.host.jail.mcp_stdio;
        let policy = confined.then(|| self.sandboxes.clone());
        let start = crate::host::spawn_blocking(move || {
            let spec = definition.spec.stdio();
            let spec = spec.ok_or(io::ErrorKind::InvalidInput)?;
            spawn(&home, root, policy.as_ref(), spec)
        })
        .await;
        start.ok().and_then(Result::ok).ok_or_else(|| {
            fault(
                400,
                "mcp/test-failed",
                if confined {
                    "Cannot start the MCP server inside the OS jail."
                } else {
                    "Cannot start the MCP server."
                },
            )
        })
    }
}

/// The scratch folder of a jailed server. The authority removes the folder when it drops,
/// so both must live as long as the process.
pub(super) type Held = (Scratch, WorkerAuthority);

pub(super) struct Scratch(pub PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

pub(super) fn failed() -> ApiError {
    fault(400, "mcp/stdio-closed", "Cannot use the MCP stdio pipe.")
}
