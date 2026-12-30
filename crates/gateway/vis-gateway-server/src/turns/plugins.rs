//! Owner-installed, bundled TypeScript apps. Only data crosses the process boundary.
use super::{ApiError, NativeTurns};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{process::Stdio, time::Duration};
use tokio::{io::AsyncWriteExt, process::Command, time::timeout};
use vis_contract::{
    env::Var,
    extensions::{
        PluginCommand, PluginCommandOperation as Operation, PluginInvocation, PluginSnapshot,
    },
};
use vis_gateway_core::turns::State;

const RUNNER: &str =
    include_str!("../../../../../apps/vis-companion/src/plugins/runner.generated.mjs");
const CATALOG: &str =
    include_str!("../../../../../apps/vis-companion/src/plugins/ids.generated.json");
const KEY: &str = "snapshot";

#[derive(Deserialize)]
struct Revision {
    revision: u64,
}

#[derive(Serialize)]
struct Initial {
    kind: Operation,
}

fn error(status: u16, text: &'static str) -> ApiError {
    ApiError::new(status, "plugin-error", text).public(text)
}

fn corrupt<T>(_: T) -> ApiError {
    error(500, "Invalid app state.")
}

fn unavailable<T>(_: T) -> ApiError {
    error(
        503,
        "App runtime unavailable. Install Node.js 24 or newer on the gateway.",
    )
}

async fn invoke(input: PluginInvocation) -> Result<Value, ApiError> {
    let binary = if cfg!(windows) { "node.exe" } else { "node" };
    let path = Var::Path.os().ok_or_else(|| unavailable(()))?;
    let node = std::env::split_paths(&path)
        .filter(|dir| dir.is_absolute())
        .map(|dir| dir.join(binary))
        .find(|file| file.is_file())
        .ok_or_else(|| unavailable(()))?;
    // No executable, arguments, or code come from the client. No gateway credentials.
    let mut child = Command::new(node)
        .env_clear()
        .args([
            "--permission",
            "--max-old-space-size=64",
            "--input-type=module",
            "--eval",
            RUNNER,
        ])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .kill_on_drop(true)
        .spawn()
        .map_err(unavailable)?;
    let bytes = serde_json::to_vec(&input).map_err(corrupt)?;
    child
        .stdin
        .take()
        .ok_or_else(|| unavailable(()))?
        .write_all(&bytes)
        .await
        .map_err(unavailable)?;
    let output = child.wait_with_output().await.map_err(unavailable)?;
    if !output.status.success() {
        return Err(if output.status.code() == Some(1) {
            error(
                400,
                "The app rejected the action. Refresh and check your input.",
            )
        } else {
            unavailable(())
        });
    }
    serde_json::from_slice(&output.stdout).map_err(corrupt)
}

fn check_revision(state: Option<&Value>, revision: Option<u64>) -> Result<(), ApiError> {
    let current = Revision::deserialize(state.ok_or_else(|| corrupt(()))?).map_err(corrupt)?;
    if revision != Some(current.revision) {
        return Err(error(
            409,
            "The app changed on another device. Please retry.",
        ));
    }
    Ok(())
}

pub(super) async fn run(
    host: &NativeTurns,
    command: PluginCommand,
) -> Result<PluginSnapshot, ApiError> {
    let PluginCommand {
        id,
        operation,
        revision,
        action,
    } = command;
    let catalog: Vec<&str> = serde_json::from_str(CATALOG).map_err(corrupt)?;
    if !catalog.contains(&id.as_str()) {
        return Err(error(404, "Unknown app."));
    }
    // Serialize the read, revision check and commit across all connected devices.
    let _guard = host.0.plugin_lock.lock().await;
    let store = &host.0.store;
    let old = store
        .plugin_state(id.clone(), State::Get(KEY.into()))
        .await?
        .into_value();
    let mut snapshot = if old.is_null() {
        PluginSnapshot {
            installed: false,
            state: None,
        }
    } else {
        serde_json::from_value(old).map_err(corrupt)?
    };
    match operation {
        Operation::Read => {}
        Operation::Uninstall => snapshot.installed = false,
        Operation::Install if snapshot.installed => return Ok(snapshot),
        Operation::Install | Operation::Dispatch | Operation::Worker => {
            let request = if operation == Operation::Install {
                serde_json::from_value(
                    serde_json::to_value(Initial {
                        kind: Operation::Read,
                    })
                    .map_err(corrupt)?,
                )
                .map_err(corrupt)?
            } else {
                if !snapshot.installed {
                    return Err(error(409, "Install this app first."));
                }
                if operation == Operation::Dispatch {
                    check_revision(snapshot.state.as_ref(), revision)?;
                }
                action.ok_or_else(|| error(400, "Missing app action."))?
            };
            let input = PluginInvocation {
                id: id.clone(),
                state: snapshot.state.take(),
                request,
            };
            let next = timeout(Duration::from_secs(5), invoke(input))
                .await
                .map_err(unavailable)??;
            snapshot = PluginSnapshot {
                installed: true,
                state: Some(next),
            };
        }
    }
    if operation != Operation::Read {
        let value = serde_json::to_value(&snapshot).map_err(corrupt)?;
        store
            .plugin_state(id, State::Set(KEY.into(), value))
            .await?;
    }
    if !snapshot.installed {
        snapshot.state = None;
    }
    Ok(snapshot)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::turns::behavior_tests::{Harness, Home, Scripted};

    #[tokio::test]
    async fn stale_writes_and_uninstalled_apps_cannot_change_private_state() {
        let home = Home::new();
        let h = Harness::start(
            &home,
            Scripted {
                script: Default::default(),
                titles: false,
            },
            "{}",
        )
        .await;
        let id = String::from("kanban");
        let command = |op| PluginCommand::new(id.clone(), op);
        let unknown = PluginCommand::new("unknown".into(), Operation::Install);
        assert_eq!(run(&h.turns, unknown).await.unwrap_err().status, 404);
        let state = serde_json::from_str(r#"{"revision":7,"cards":[]}"#).unwrap();
        let saved = PluginSnapshot {
            installed: true,
            state: Some(state),
        };
        let value = serde_json::to_value(&saved).unwrap();
        h.store
            .plugin_state(id.clone(), State::Set(KEY.into(), value))
            .await
            .unwrap();
        let mut stale = command(Operation::Dispatch);
        stale.revision = Some(6);
        assert_eq!(run(&h.turns, stale).await.unwrap_err().status, 409);
        assert_eq!(
            run(&h.turns, command(Operation::Read)).await.unwrap(),
            saved
        );
        let hidden = run(&h.turns, command(Operation::Uninstall)).await.unwrap();
        assert!(!hidden.installed && hidden.state.is_none());
        assert_eq!(
            run(&h.turns, command(Operation::Worker))
                .await
                .unwrap_err()
                .status,
            409
        );
        let stored = h
            .store
            .plugin_state(id, State::Get(KEY.into()))
            .await
            .unwrap()
            .into_value();
        assert_eq!(
            serde_json::from_value::<PluginSnapshot>(stored)
                .unwrap()
                .state,
            saved.state
        );
        h.stop().await;
    }
}
