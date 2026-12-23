//! Run host slash commands without a model.
use super::*;
use std::path::Path;
use vis_engine::reducer::Outcome;
use vis_gateway_core::turns::slashes::{self, Command};

pub(super) fn accepts(turn: &Turn) -> bool {
    turn.council_entry_id.is_none() && slashes::parse(&turn.presentation.request).is_some()
}

pub(crate) struct ExtensionCommand {
    name: String,
    call: vis_gateway_core::extensions::CommandCall,
}

pub(super) async fn resolve(
    gateway: &Gateway,
    facts: &SessionFacts,
    turn: &Turn,
) -> Result<Option<ExtensionCommand>, ApiError> {
    let raw = &turn.presentation.request;
    let (name, args) = slashes::split(raw);
    if turn.council_entry_id.is_some() || !name.starts_with('/') || slashes::reserved(name) {
        return Ok(None);
    }
    let call = gateway
        .services()
        .extensions
        .resolve_command(facts, name, raw, args)
        .await?;
    Ok(call.map(|call| ExtensionCommand {
        name: name.into(),
        call,
    }))
}

pub(super) fn execution() -> Execution {
    let ports = Arc::new(LocalOnly);
    Execution {
        extension_command: None,
        accepts_audio: Box::new(|_| false),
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
                message: "A host command does not call a model.".into(),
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
    let api = |e: vis_gateway_core::ApiError| RunError::Store(format!("{e:?}"));
    let markdown = match command {
        Command::Rename => slashes::rename(&gateway, &run.session_id, args)
            .await
            .map_err(api)?
            .ok_or(RunError::StaleRun)?,
        Command::Reload => match slashes::reload(&gateway, &run.session_id, args).await {
            Ok(text) => text,
            Err(error) => format!(
                "**Reload failed**\n\n{}",
                error
                    .envelope()
                    .pointer("/error/message")
                    .and_then(Value::as_str)
                    .unwrap_or("The extension runtime is not available.")
            ),
        },
        Command::Slashes | Command::Usage => slashes::read(&gateway, &facts, command, args)
            .await
            .map_err(api)?,
        Command::Cd => {
            let root = facts.root;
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
                        "**Can't change root to '{path}': The path is outside the session root.**"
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

fn command_answer(reply: Value) -> Result<String, String> {
    if let Value::String(text) = reply {
        return Ok(text);
    }
    let field = |key| reply.get(key).and_then(Value::as_str);
    if field("marker") == Some("slash_result")
        && let Some(title) = field("title")
    {
        let text = field("body")
            .filter(|body| !body.is_empty())
            .map_or_else(|| title.into(), |body| format!("{title}\n\n{body}"));
        match field("status") {
            Some("ok") => return Ok(text),
            Some("error") => return Err(text),
            _ => (),
        }
    }
    Err("The callback returned an invalid slash command result.".into())
}

pub(super) async fn run_extension(
    policy: &TurnPolicy,
    run: &Run,
    turn: &Turn,
    command: ExtensionCommand,
) -> Result<Outcome, RunError> {
    let host = &policy.host;
    progress(host, run, turn, &command.name).await?;
    let answer = match command.call.await {
        Ok(reply) => command_answer(reply),
        Err(error) => Err(error
            .envelope()
            .pointer("/error/message")
            .and_then(Value::as_str)
            .unwrap_or("The extension callback did not complete.")
            .into()),
    };
    let (markdown, failed) = match answer {
        Ok(text) => (text, false),
        Err(text) => (format!("**{} failed**\n\n{text}", command.name), true),
    };
    let markdown = driver::Policy::mask(policy, &run.session_id, &markdown).await;
    let mut outcome = audit(host, run, turn, markdown.clone()).await?;
    if failed {
        outcome.status = Status::Failed;
        outcome.error = Some(markdown);
    }
    Ok(outcome)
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
        .record_host_command(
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
    fn command_path_cannot_expand_the_session_root() {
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
