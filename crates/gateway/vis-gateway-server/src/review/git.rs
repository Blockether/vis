use std::{
    path::{Component, Path},
    process::Output,
    sync::Mutex,
};

use serde_json::{Value, json};

mod actions;
pub(crate) mod affected;
#[cfg(all(test, unix))]
use affected::language_changes;
mod compare;
mod files;
pub(crate) use files::file_badges;
mod process;

use process::{Git, Repository};

#[cfg(test)]
mod tests;

static WRITE: Mutex<()> = Mutex::new(());

const BASE_REFS: &[&str] = &[
    "refs/remotes/origin/HEAD",
    "refs/remotes/origin/main",
    "refs/remotes/origin/master",
    "refs/heads/main",
    "refs/heads/master",
];

const NULL: &str = if cfg!(windows) { "NUL" } else { "/dev/null" };

/// Add Git status and comparisons to the journal view; apply Git-only actions.
pub(super) fn apply(root: &Path, request: &Value, view: &mut Value) -> Result<(), String> {
    let action = request["action"].as_str().unwrap_or("read");
    let scope = request["scope"].as_str().unwrap_or("session");
    let writes = matches!(
        action,
        "commit" | "commit_push" | "push" | "push_branch" | "pull"
    );
    let _guard = if writes {
        Some(WRITE.lock().map_err(|_| "Review Git lock is unavailable")?)
    } else {
        None
    };
    let needs_git = writes || matches!(scope, "head" | "base");
    let root = root.canonicalize().map_err(|error| error.to_string())?;
    let Some(mut repository) = discover(&root, needs_git)? else {
        return Ok(());
    };
    // The Review route runs this synchronous operation on a blocking worker.
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .map_err(|error| error.to_string())?;
    if let Err(error) = repository.prepare(&root, &runtime) {
        return if needs_git { Err(error) } else { Ok(()) };
    }
    let mut git = repository.git(&root, &runtime);
    let journal_revision = view["revision"]
        .as_str()
        .ok_or("Missing journal revision")?
        .to_owned();
    let mut status = match actions::status(git) {
        Ok(status) => status,
        Err(_) if !needs_git => return Ok(()),
        Err(error) => return Err(error),
    };
    let mut revision = revision(&journal_revision, git, &status);
    if writes {
        if request["revision"].as_str() != Some(&revision) {
            return Err("Review changed. Refresh before running a Git action.".into());
        }
        if scope == "session" && request["merged"].as_bool() != Some(true) {
            compare::hide_merged(git, view);
        }
        actions::apply(git, request, view, &status)?;
        // Push to branch can change the upstream in local Git configuration.
        repository.prepare(&root, &runtime)?;
        git = repository.git(&root, &runtime);
        status = actions::status(git)?;
        revision = self::revision(&journal_revision, git, &status);
    }
    view["revision"] = json!(revision);
    view["git"] = json!({
        "branch": status.branch.as_deref().unwrap_or("(detached)"),
        "ahead": status.ahead,
        "behind": status.behind,
    });
    if matches!(scope, "head" | "base") {
        view["files"] = compare::files(git, request, scope)?;
    } else if scope == "session" && request["merged"].as_bool() != Some(true) {
        compare::hide_merged(git, view);
    }
    Ok(())
}

fn discover(root: &Path, required: bool) -> Result<Option<Repository>, String> {
    match Repository::find(root) {
        Ok(None) if required => Err("No Git work tree".into()),
        Ok(repository) => Ok(repository),
        Err(error) if required => Err(error),
        Err(_) => Ok(None),
    }
}

// Journal restores use the journal part; Git actions also bind to the current
// repository configuration, HEAD and index state.
fn revision(journal: &str, git: Git<'_>, status: &actions::Status) -> String {
    format!("{journal}.{}{}", git.config_revision(), status.fingerprint)
}

fn checked(output: Output, action: &str) -> Result<Vec<u8>, String> {
    if output.status.success() {
        return Ok(output.stdout);
    }
    let text = String::from_utf8_lossy(&output.stderr);
    let detail = text.trim();
    if detail.is_empty() {
        Err(format!("{action}: {}", output.status))
    } else {
        Err(format!(
            "{action}: {}",
            detail.chars().take(2048).collect::<String>()
        ))
    }
}

fn safe_path(path: &str) -> bool {
    !path.contains('\0')
        && !path
            .split('/')
            .any(|part| part.is_empty() || matches!(part, "." | ".."))
        && (!cfg!(windows) || !path.contains([':', '\\']))
        && Path::new(path).components().all(
            |part| matches!(part, Component::Normal(name) if !name.eq_ignore_ascii_case(".git")),
        )
}
