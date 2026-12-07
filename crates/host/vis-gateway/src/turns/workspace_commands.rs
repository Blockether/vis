//! Run host slash commands without a model.
use super::*;
use std::path::Path;
use vis_core::turns::slashes::{self, Command};
use vis_engine::reducer::Outcome;

#[cfg(unix)]
mod net_probe;

pub(super) fn accepts(turn: &Turn) -> bool {
    turn.council_entry_id.is_none() && slashes::parse(&turn.presentation.request).is_some()
}

pub(super) fn execution() -> Execution {
    let ports = Rc::new(LocalOnly);
    Execution {
        provider: ports.clone(),
        tools: ports,
        request: canonical::CanonicalRequest::default(),
        route: None,
        source_key: String::new(),
        language: None,
        runtime_prompt: None,
        limits: vis_engine::limits::TurnLimits::default(),
    }
}

struct LocalOnly;
impl driver::Provider for LocalOnly {
    fn request(
        &self,
        _: driver::CallRequest,
    ) -> LocalFuture<
        '_,
        Result<std::pin::Pin<Box<dyn driver::ProviderStream>>, canonical::StreamFailure>,
    > {
        Box::pin(async {
            Err(canonical::StreamFailure {
                code: Some("invalid_request".into()),
                message: "A workspace command does not call a model.".into(),
                status: Some(400),
                reached_output: false,
            })
        })
    }
}
impl driver::Tools for LocalOnly {
    fn run(&self, _: driver::Invocation) -> LocalFuture<'_, vis_engine::transcript::ToolResult> {
        Box::pin(async { vis_engine::transcript::ToolResult::default() })
    }
}

fn inside(root: &str, path: &str) -> bool {
    let path = Path::new(path);
    path.is_absolute()
        && path.starts_with(root)
        && !path
            .components()
            .any(|c| c == std::path::Component::ParentDir)
}

pub(super) async fn run(
    host: &NativeTurns,
    run: &Run,
    turn: &Turn,
) -> Result<Option<Outcome>, RunError> {
    if turn.council_entry_id.is_some() {
        return Ok(None);
    }
    let Some((command, args)) = slashes::parse(&turn.presentation.request) else {
        return Ok(None);
    };
    #[cfg(unix)]
    if command == Command::NetProbe {
        return net_probe::run(host, run, turn, args).await;
    }
    let Some(gateway) = host.gateway() else {
        return Ok(None);
    };
    let services = gateway.services();
    let facts = services
        .store
        .session_get(run.session_id.clone())
        .await
        .map_err(|e| RunError::Store(format!("{e:?}")))?
        .ok_or(RunError::StaleRun)?;
    progress(host, run, turn, command.name()).await?;
    let api = |e: vis_core::ApiError| RunError::Store(format!("{e:?}"));
    let markdown = match command {
        Command::Rename => slashes::rename(&gateway, &run.session_id, args)
            .await
            .map_err(api)?
            .ok_or(RunError::StaleRun)?,
        Command::Reload => {
            match slashes::reload(&gateway, facts.workspace.map(|w| w.root), args).await {
                Ok(text) => text,
                Err(error) => format!(
                    "**Reload failed**\n\n{}",
                    error.envelope()["error"]["message"]
                        .as_str()
                        .unwrap_or("The extension runtime is not available.")
                ),
            }
        }
        Command::Slashes | Command::Usage => slashes::read(&gateway, &facts, command, args)
            .await
            .map_err(api)?,
        Command::Test => "**Extension tests are not available in this process**".into(),
        Command::NetProbe => "**Network filter tests are not available in this process**".into(),
        Command::Cd => {
            let root = facts.workspace.map(|w| w.root);
            let path = args;
            if path.is_empty() {
                slashes::show_root(root.as_deref())
            } else if let Some(root) = root {
                match services
                    .sessions
                    .resolve_root(Some(root.clone()), path.into())
                    .await
                {
                    Ok(next) if inside(&root, &next) => {
                        services
                            .store
                            .session_change_root(run.session_id.clone(), next.clone())
                            .await
                            .map_err(|e| RunError::Store(format!("{e:?}")))?;
                        services
                            .sessions
                            .release_session(run.session_id.clone())
                            .await;
                        format!(
                            "**Root changed — now working in {next}**\n\nShell, file tools, and search operate here from the next turn."
                        )
                    }
                    Ok(_) => format!(
                        "**Can't change root to '{path}': The path is outside the session workspace.**"
                    ),
                    Err(error) => format!(
                        "**Can't change root to '{path}': {}**",
                        error.envelope()["error"]["message"]
                            .as_str()
                            .unwrap_or("Cannot resolve this path.")
                    ),
                }
            } else {
                "**Send a message first, then /cd <path> (session not ready yet)**".into()
            }
        }
    };
    audit(host, run, turn, markdown).await.map(Some)
}

pub(super) async fn progress(
    host: &NativeTurns,
    run: &Run,
    turn: &Turn,
    cmd: &str,
) -> Result<(), RunError> {
    let payload = slashes::progress(&run.turn_id, turn.position, turn.created_at, cmd);
    host.publish(&run.session_id, Event::new("turn.progress", payload))
        .await
}

pub(super) async fn audit(
    host: &NativeTurns,
    run: &Run,
    turn: &Turn,
    markdown: String,
) -> Result<Outcome, RunError> {
    let id = NativeRandom
        .uuid()
        .ok_or_else(|| RunError::Store("Cannot make a block ID.".into()))?;
    let content = vec![json!({"id":format!("block_{id}"),"type":"prose","markdown":markdown})];
    host.0
        .store
        .record_workspace_command(
            run.clone(),
            turn.presentation.request.clone(),
            turn.position.unwrap_or(1),
            content.clone(),
        )
        .await
        .map_err(|e| RunError::Store(format!("{e:?}")))?;
    Ok(Outcome {
        status: Status::Completed,
        content,
        error: None,
        iteration_count: 1,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn command_path_cannot_expand_the_workspace() {
        let root = if cfg!(windows) {
            r"C:\work\root"
        } else {
            "/work/root"
        };
        let sep = std::path::MAIN_SEPARATOR;
        assert!(inside(root, &format!("{root}{sep}child")));
        assert!(!inside(root, &format!("{root}-backup")));
        assert!(!inside(root, &format!("{root}{sep}..{sep}outside")));
    }
}
