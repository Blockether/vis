//! Run shared workspace commands without contacting a model.

use super::*;
use crate::sqlite::statement;
use vis_core::turns::slashes::{self, Command};
use vis_engine::reducer::Outcome;

fn save_error() -> RunError {
    RunError::Store("Cannot save the browser workspace command.".into())
}

pub(super) fn preflight(host: &BrowserTurns, request: &str) -> Result<bool, ApiError> {
    let Some((command, args)) = slashes::parse(request) else {
        return Ok(false);
    };
    match command {
        Command::Cd if !args.is_empty() => Err(ApiError::new(
            409,
            "workspace-unavailable",
            "The browser cannot change the filesystem root.",
        )),
        Command::Test => Err(ApiError::new(
            503,
            "extension-tests-unavailable",
            "The browser cannot run trusted extension tests.",
        )),
        Command::NetProbe => Err(ApiError::new(
            503,
            "network-filters-unavailable",
            "The browser cannot run native network filters.",
        )),
        Command::Reload
            if matches!(args, "" | "--all")
                && !(host.0.factories.extensions && host.0.factories.broker.is_some()) =>
        {
            Err(ApiError::new(
                503,
                "extensions-unavailable",
                "The extension runtime is not available",
            ))
        }
        _ => Ok(true),
    }
}

pub(super) async fn run(
    host: &BrowserTurns,
    run: &Run,
    turn: &Turn,
) -> Result<Option<Outcome>, RunError> {
    if turn.council_entry_id.is_some() {
        return Ok(None);
    }
    let Some((command, args)) = slashes::parse(&turn.presentation.request) else {
        return Ok(None);
    };
    let gateway = host.gateway().ok_or_else(save_error)?;
    let facts = gateway
        .services()
        .store
        .session_get(run.session_id.clone())
        .await
        .map_err(|_| save_error())?
        .ok_or(RunError::StaleRun)?;
    let payload = slashes::progress(&run.turn_id, turn.position, turn.created_at, command.name());
    host.publish(&run.session_id, Event::new("turn.progress", payload))
        .await
        .map_err(|_| RunError::Events("Cannot publish the browser workspace command.".into()))?;
    let markdown = match preflight(host, &turn.presentation.request) {
        Ok(_) => match command {
            Command::Cd => Ok(slashes::show_root(
                facts.workspace.as_ref().map(|w| w.root.as_str()),
            )),
            Command::Rename => slashes::rename(&gateway, &run.session_id, args)
                .await
                .map(|text| text.unwrap_or_default()),
            Command::Reload => {
                slashes::reload(&gateway, facts.workspace.map(|w| w.root), args).await
            }
            Command::Slashes | Command::Usage => {
                slashes::read(&gateway, &facts, command, args).await
            }
            Command::Test | Command::NetProbe => unreachable!("preflight refuses this command"),
        },
        Err(error) => Err(error),
    };
    match markdown {
        Ok(text) => audit(host, run, turn, text).await.map(Some),
        Err(error) => Ok(Some(Outcome {
            status: Status::Failed,
            content: vec![],
            iteration_count: 0,
            error: error.envelope()["error"]["message"]
                .as_str()
                .map(str::to_owned),
        })),
    }
}

pub(super) async fn audit(
    host: &BrowserTurns,
    run: &Run,
    turn: &Turn,
    markdown: String,
) -> Result<Outcome, RunError> {
    let id = BrowserRandom.uuid().ok_or_else(save_error)?;
    let content = vec![json!({"id":format!("block_{id}"),"type":"prose","markdown":markdown})];
    let iteration = BrowserRandom.uuid().ok_or_else(save_error)?;
    let form = slashes::audit_forms(turn.position.unwrap_or(1), &turn.presentation.request);
    let rows = host.0.store.queries(&[statement(
            "INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,created_at,finished_at,code,tool_calls,presentation_content,eval_duration_ms,llm_full_duration_ms)
             SELECT ?2,id,1,'done',?3,?3,vis_pack_text(?4),vis_pack_doc(?5),vis_pack_doc(?6),0,0
             FROM session_turn_state WHERE session_turn_soul_id=?1 AND version=0 AND status='running' RETURNING id",
            json!([run.turn_id,iteration,BrowserClock.wall_ms(),turn.presentation.request,store::document(form),store::document(json!(content))]),
        )]).await.map_err(|_| save_error())?;
    if !rows[0][0]["id"].is_string() {
        return Err(RunError::StaleRun);
    }
    Ok(Outcome {
        status: Status::Completed,
        content,
        error: None,
        iteration_count: 1,
    })
}
