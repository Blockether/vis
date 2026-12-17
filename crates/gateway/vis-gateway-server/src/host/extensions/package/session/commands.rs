//! Register and call installed slash commands in their admitting scope.

use super::*;
use vis_gateway_core::{ApiError, extensions::CommandCall, store::SessionFacts, turns::slashes};

pub(super) struct Command {
    worker: Rc<Worker>,
    target: String,
    row: Value,
}

impl Extensions {
    pub(super) fn add_commands(&mut self, worker: &Rc<Worker>, bound: &Bound, declaration: &Value) {
        if worker.discovered {
            return;
        }
        let Some(entries) = declaration.get("slash_commands") else {
            return;
        };
        for entry in items(entries) {
            let Some(name) = entry.get("name").and_then(Value::as_str) else {
                continue;
            };
            let target = format!("slash_commands/{name}");
            let name = format!("/{name}");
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
            let mut row = Object::from_iter([("name".into(), json!(name))]);
            for field in ["doc", "usage", "saveable"] {
                if let Some(value) = entry.get(field) {
                    row.insert(field.into(), value.clone());
                }
            }
            self.commands.insert(
                name,
                Command {
                    worker: worker.clone(),
                    target,
                    row: Value::Object(row),
                },
            );
        }
    }

    pub(in crate::host) fn command_rows(&self) -> Vec<Value> {
        self.commands
            .values()
            .map(|command| command.row.clone())
            .collect()
    }

    pub(in crate::host) fn resolve_command(
        self: &Rc<Self>,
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
            let _hold = hold;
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
            let arguments = Object::from_iter([
                ("args".into(), json!(args)),
                ("raw".into(), json!(raw)),
                ("channel".into(), json!(channel)),
                ("session_id".into(), json!(session)),
                ("session_root".into(), json!(session_root)),
                ("project_root".into(), json!(root)),
            ]);
            let request = views::callback(target, &session, arguments).ok_or_else(|| {
                ApiError::new(500, "internal-error", "Cannot generate a callback ID.")
            })?;
            peer.timed_call(request, 60_000)
                .await
                .map_err(|fault| ApiError::new(502, "extension-command", fault.message))
        }))
    }
}
