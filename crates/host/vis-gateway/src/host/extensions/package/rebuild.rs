//! Prepare packages again in the background after a runtime update.
//!
//! A load that finds an approval that a runtime update carried asks for a
//! rebuild of that store. The package still loads with its old environment.
//! The rebuild runs once in a thread. When it ends, the gateway reports failures
//! and reloads the extensions, so the new environment is used.

use super::*;
use std::{
    collections::BTreeSet,
    rc::Weak,
    sync::{Mutex, PoisonError},
};

/// One store of one runtime in one Vis home.
type Want = (PathBuf, PathBuf, String, PathBuf);

/// Stores that a load asked for, and stores that a rebuild already took.
static WANTED: Mutex<BTreeSet<Want>> = Mutex::new(BTreeSet::new());
static TAKEN: Mutex<BTreeSet<Want>> = Mutex::new(BTreeSet::new());

/// Ask for a rebuild of `store` when a runtime update carried the approval of `key`.
pub(in crate::host::extensions) fn check(
    catalog: &Path,
    key: &Value,
    (home, user, id): (&Path, &Path, &str),
    store: &Path,
) {
    if approval::carried(catalog, key).is_some() {
        want(home, user, id, store);
    }
}

/// Ask for a rebuild of `store`. A store is rebuilt at most once in a process:
/// a failed rebuild gives a notice and is not tried again.
fn want(home: &Path, user: &Path, id: &str, store: &Path) {
    let row = (
        home.to_owned(),
        user.to_owned(),
        id.to_owned(),
        store.to_owned(),
    );
    let taken = TAKEN
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .contains(&row);
    if !taken {
        WANTED
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .insert(row);
    }
}

/// Start the rebuilds that loads asked for. The notice and the reload use `gateway`.
pub(crate) fn start(gateway: &Weak<vis_core::Gateway>) {
    let rows = std::mem::take(&mut *WANTED.lock().unwrap_or_else(PoisonError::into_inner));
    for row in rows {
        let is_new = TAKEN
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .insert(row.clone());
        if !is_new {
            continue;
        }
        let (send, done) = tokio::sync::oneshot::channel();
        let (home, user, id, store) = row;
        let spawned = std::thread::Builder::new()
            .name("vis-extension-rebuild".into())
            .spawn(move || {
                let lines = rebuild_carried(&home, &user, &id, &[store]).unwrap_or_else(|error| {
                    vec![format!("Could not prepare packages again: {error}")]
                });
                let _ = send.send(lines);
            });
        if spawned.is_err() {
            continue;
        }
        let gateway = gateway.clone();
        crate::server::spawn_local(Box::pin(async move {
            let Ok(lines) = done.await else { return };
            finish(&gateway, &lines).await;
        }));
    }
}

async fn finish(gateway: &Weak<vis_core::Gateway>, lines: &[String]) {
    let Some(gw) = gateway.upgrade() else { return };
    if lines.is_empty() {
        return;
    }
    let text = lines.join("\n");
    log(&text);
    if let Some(text) = failure_notice(lines) {
        let _ = gw
            .extension_notice(
                "vis",
                None,
                json!({"text": text, "level": "warn", "scope": "global"}),
            )
            .await;
    }
    let _ = vis_core::extensions::reload(&gw, None).await;
}

#[expect(clippy::print_stderr, reason = "the gateway log is standard error")]
fn log(text: &str) {
    eprintln!("extension rebuild: {text}");
}

fn failure_notice(lines: &[String]) -> Option<String> {
    let failures = lines
        .iter()
        .filter(|line| line.starts_with("Could not"))
        .map(String::as_str)
        .collect::<Vec<_>>();
    (!failures.is_empty()).then(|| failures.join("\n"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_failed_preparations_reach_the_global_notice() {
        let mut lines = vec!["Prepared graphify again.".to_owned()];
        assert_eq!(failure_notice(&lines), None);
        lines.push("Could not prepare music.".to_owned());
        assert_eq!(
            failure_notice(&lines).as_deref(),
            Some("Could not prepare music.")
        );
    }
}
