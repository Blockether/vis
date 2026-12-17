//! Session review uses the workspace from the session, never a client path.
use serde_json::{Value, json};
use std::{
    path::{Path, PathBuf},
    rc::Rc,
};
use vis_engine::driver::Provider;
use vis_gateway_core::{
    ApiError, Gateway,
    services::{ApiFuture, ReviewHost},
    store::SessionFacts,
};

mod analysis;
mod git;
pub(crate) use git::{affected as history, file_badges};
pub(crate) mod journal;

pub(crate) struct Review {
    pub home: PathBuf,
    pub provider: Rc<dyn Provider>,
}

fn invalid(message: String) -> ApiError {
    ApiError::new(400, "review", message)
}

impl ReviewHost for Review {
    fn review<'a>(
        &'a self,
        gateway: &'a Gateway,
        facts: SessionFacts,
        request: Value,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let home = self.home.clone();
            let root = facts
                .root
                .as_ref()
                .map(PathBuf::from)
                .filter(|p| p.is_absolute())
                .ok_or_else(|| invalid("Review requires a workspace.".into()))?;
            let sid = facts.session.id.clone();
            let input = request.clone();
            let mut view =
                tokio::task::spawn_blocking(move || snapshot(&home, &root, &sid, &input))
                    .await
                    .map_err(|e| ApiError::new(500, "review", e.to_string()))?
                    .map_err(invalid)?;
            analysis::apply(
                gateway,
                &facts,
                &request,
                &mut view,
                Some(self.provider.clone()),
            )
            .await
            .map_err(invalid)?;
            Ok(view)
        })
    }

    fn owners<'a>(
        &'a self,
        root: String,
        sessions: Vec<(String, String)>,
        paths: Option<Vec<String>>,
        revision: Option<String>,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let home = self.home.clone();
            tokio::task::spawn_blocking(move || {
                journal::owners(
                    &home,
                    Path::new(&root),
                    &sessions,
                    paths.as_deref(),
                    revision.as_deref(),
                )
            })
            .await
            .map_err(|e| ApiError::new(500, "review", e.to_string()))?
            .map_err(invalid)
        })
    }
}

fn snapshot(home: &Path, root: &Path, sid: &str, input: &Value) -> Result<Value, String> {
    let mut local = input
        .as_object()
        .cloned()
        .ok_or("Missing Review request.")?;
    let action = input["action"].as_str().unwrap_or("read");
    if action != "read" && action != "undo_file" && input.get("path").is_some() {
        return Err("Select a file only for reading or undo.".into());
    }
    let undo = matches!(action, "undo_file" | "undo_checkpoint" | "restore");
    if undo {
        // Git adds a suffix for its own writes. The journal checks its own digest.
        if let Some((digest, _)) = input["revision"].as_str().and_then(|v| v.split_once('.')) {
            local.insert("revision".into(), json!(digest));
        }
    } else if action != "refresh" {
        local.insert("action".into(), json!("read"));
    }
    if matches!(input["scope"].as_str(), Some("head" | "base")) {
        if undo {
            return Err("Choose a session checkpoint before restoring files.".to_owned());
        }
        local.insert("scope".into(), json!("session"));
    }
    let mut view = journal::apply(home, root, sid, &Value::Object(local))?;
    git::apply(root, input, &mut view)?;
    Ok(view)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use crate::server::NativeRandom;
    use std::{fs, process::Command};
    use vis_gateway_core::ports::Random;

    #[test]
    fn git_snapshot_can_undo_a_journal_file() {
        let sid = NativeRandom.uuid().unwrap();
        let home = std::env::temp_dir().join(format!("vis-review-{sid}"));
        let root = home.join("project");
        fs::create_dir_all(&root).unwrap();
        let root = root.canonicalize().unwrap();
        assert!(
            Command::new("git")
                .current_dir(&root)
                .args(["init", "--template=", "--initial-branch=main"])
                .output()
                .unwrap()
                .status
                .success()
        );
        let path = root.join("example.txt");
        fs::write(&path, "old").unwrap();
        let read = json!({"action":"read","scope":"all"});
        snapshot(&home, &root, &sid, &read).unwrap();
        fs::write(&path, "new").unwrap();
        let view = snapshot(&home, &root, &sid, &read).unwrap();
        assert_eq!(view["git"]["branch"], "main");
        let undo = json!({"action":"undo_file","scope":"all","path":"example.txt","revision":view["revision"]});
        snapshot(&home, &root, &sid, &undo).unwrap();
        assert_eq!(fs::read_to_string(&path).unwrap(), "old");
        assert!(snapshot(&home, &root, &sid, &undo).is_err());
        fs::remove_dir_all(home).unwrap();
    }
}
