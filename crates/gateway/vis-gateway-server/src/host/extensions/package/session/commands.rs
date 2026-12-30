//! Register and call installed slash commands in their admitting scope.

use super::*;
use serde::Serialize;
use std::future::Future;
use vis_contract::{open::fields_of, sessions::SlashCommand};
use vis_gateway_core::{ApiError, extensions::CommandCall, store::SessionFacts, turns::slashes};

/// One command call. A hung call must not hold its slash command turn.
const CALL_MS: u64 = 60_000;
/// The whole command. It also covers a wait for a running tool and a worker restart.
const COMMAND_SECONDS: u64 = 90;

/// The arguments of a command handler.
#[derive(Serialize)]
struct CommandArguments<'a> {
    /// The words of `raw` after the name.
    args: Vec<String>,
    raw: String,
    channel: String,
    session_id: &'a str,
    session_root: String,
    project_root: Option<String>,
}

pub(super) struct Command {
    worker: Arc<Worker>,
    target: String,
    row: SlashCommand,
}

impl Extensions {
    pub(super) fn add_commands(
        &mut self,
        worker: &Arc<Worker>,
        bound: &Bound,
        declaration: &Declaration,
    ) {
        if worker.discovered {
            return;
        }
        for entry in declaration.slash_commands.iter().flatten() {
            let target = format!("slash_commands/{}", entry.name);
            let name = format!("/{}", entry.name);
            if slashes::reserved(&name) || !bound.bound.contains(&target) {
                continue;
            }
            // The first package by name wins, independent of bind order.
            if self
                .commands
                .get(&name)
                .is_some_and(|other| other.worker.owner <= worker.owner)
            {
                continue;
            }
            let row = SlashCommand {
                name: name.clone(),
                doc: entry.doc.clone().unwrap_or_default(),
                usage: entry.usage.clone(),
                saveable: entry.saveable,
            };
            self.commands.insert(
                name,
                Command {
                    worker: worker.clone(),
                    target,
                    row,
                },
            );
        }
    }

    pub(in crate::host) fn command_rows(&self) -> Vec<SlashCommand> {
        self.commands
            .values()
            .map(|command| command.row.clone())
            .collect()
    }

    pub(in crate::host) fn resolve_command(
        self: &Arc<Self>,
        facts: &SessionFacts,
        name: &str,
        raw: &str,
        args: &str,
    ) -> Option<CommandCall> {
        let command = self.commands.get(name)?;
        let peer = command.worker.peer.clone();
        let hold = self.hold();
        let root = facts.root.clone();
        let session = facts.session.id.clone();
        let channel = facts.session.channel.clone();
        let args: Vec<_> = args.split_whitespace().map(str::to_owned).collect();
        let raw = raw.to_owned();
        let target = command.target.clone();
        Some(Box::pin(async move {
            let session_root = root
                .clone()
                .or_else(|| {
                    env::current_dir()
                        .ok()
                        .map(|path| path.to_string_lossy().into_owned())
                })
                .ok_or_else(|| {
                    ApiError::new(503, "extension-command", "The session root is unavailable.")
                })?;
            let arguments = fields_of(CommandArguments {
                args,
                raw,
                channel,
                session_id: &session,
                session_root,
                project_root: root,
            });
            let request = views::callback(target, &session, arguments).ok_or_else(|| {
                ApiError::new(500, "internal-error", "Cannot generate a callback ID.")
            })?;
            let limit = Duration::from_secs(COMMAND_SECONDS);
            bounded(hold, peer.timed_call(request, CALL_MS), limit).await
        }))
    }
}

/// Without `limit`, a wait before the call holds the old workers.
async fn bounded(
    hold: Hold,
    call: impl Future<Output = Result<Value, vis_contract::worker::Fault>>,
    limit: Duration,
) -> Result<Value, ApiError> {
    let _hold = hold;
    let Ok(reply) = tokio::time::timeout(limit, call).await else {
        let text = format!("The command did not end in {} seconds.", limit.as_secs());
        return Err(ApiError::new(504, "extension-command", text));
    };
    reply.map_err(|fault| ApiError::new(502, "extension-command", fault.message))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn a_stuck_command_ends_and_frees_the_old_workers() {
        let extensions = Arc::new(Extensions::default());
        let call = bounded(
            extensions.hold(),
            std::future::pending(),
            Duration::from_millis(20),
        );
        extensions.retire();
        assert!(extensions.is_held());
        let error = call.await.unwrap_err();
        assert_eq!(error.status, 504);
        assert!(!extensions.is_held());
    }
}
