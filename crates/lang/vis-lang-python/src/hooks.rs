//! The edit hooks: remember the workspace before a block, and check what it changed.
//!
//! `before_block` records the stamp of every Python file under the session root.
//! `after_edit` compares those stamps, asks the project interpreter which changed
//! files no longer parse, validates proposed repairs, and stores both
//! the leftovers and the repairs for the next request.
//!
//! A hook never refuses an operation: a missing parser or a failed write is
//! reported in the stored notes, not to the person mid-block.

use std::path::{Path, PathBuf};
use vis_lang::fs::PathExt as _;

use serde_json::Value;
use vis_extension::{CallContext, Error};

use crate::{errors, syntax};

/// Where the stamps of the workspace are kept.
pub const STAMPS: &str = "python_syntax_stamps";
/// Where the files that do not parse are kept, as `path:line:column: message`.
pub const ERRORS: &str = "python_syntax_errors";
/// Where the repairs of the last check are kept, with their diff.
pub const REPAIRS: &str = "python_syntax_repairs";

/// The session root of one hook call.
async fn workspace(cx: &CallContext) -> Result<PathBuf, Error> {
    cx.session_root()
        .await?
        .ok_or_else(|| errors::failed("the session has no working directory"))
}

/// Record the stamp of every Python file, so the next hook sees what changed.
///
/// # Errors
/// The host refused the state, or a directory cannot be read.
pub async fn before_block(cx: &CallContext, payload: &Value) -> Result<(), Error> {
    let root = workspace(cx).await?;
    if is_relevant(payload)
        && let Some(project) = crate::project::recognized(&root)
    {
        // A missing interpreter does not prevent the block from running.
        let _ = crate::repl::warm(cx, &project).await;
    }
    let rows = syntax::stamps(&root)
        .map_err(|error| errors::failed(format!("the workspace cannot be read: {error}")))?;
    cx.state_set(STAMPS, syntax::stamps_value(&rows)).await?;
    Ok(())
}

fn is_relevant(payload: &Value) -> bool {
    payload
        .get("args")
        .and_then(|args| args.get(0))
        .and_then(Value::as_str)
        .is_some_and(crate::scanner::Scanner::uses_python_tools)
}

/// Check the files that changed since `before_block`, and repair what it can.
///
/// # Errors
/// The host refused the state, or the parser could not run.
pub async fn after_edit(cx: &CallContext) -> Result<(), Error> {
    let root = workspace(cx).await?;
    let before: std::collections::HashMap<String, u64> = cx
        .state_get::<Value>(STAMPS)
        .await?
        .map(|value| syntax::stamps_of(&value).into_iter().collect())
        .unwrap_or_default();
    let now = syntax::stamps(&root)
        .map_err(|error| errors::failed(format!("the workspace cannot be read: {error}")))?;
    let removed = now.len() < before.len();
    let changed: Vec<PathBuf> = now
        .iter()
        .filter(|(path, stamp)| before.get(path.to_string_lossy().as_ref()) != Some(stamp))
        .map(|(path, _)| path.clone())
        .collect();
    if changed.is_empty() {
        if removed {
            return store(cx, &[], &[]).await;
        }
        return Ok(());
    }
    let mut sources = Vec::new();
    for path in &changed {
        if let Ok(text) = vis_lang::fs::read_to_string(path) {
            sources.push((path.clone(), text));
        }
    }
    let named: Vec<(String, String)> = sources
        .iter()
        .map(|(path, text)| (syntax::shown(&root, path), text.clone()))
        .collect();
    let found = syntax::check(cx, &root, &named).await?;
    let (left, repairs) = repair(cx, &root, &sources, &found).await?;
    store(cx, &left, &repairs).await
}

/// The findings that stay after one repair pass, and the repairs that were written.
async fn repair(
    cx: &CallContext,
    root: &Path,
    sources: &[(PathBuf, String)],
    found: &[syntax::Finding],
) -> Result<(Vec<syntax::Finding>, Vec<String>), Error> {
    let files: std::collections::HashMap<_, _> = sources
        .iter()
        .map(|pair| (syntax::shown(root, &pair.0), pair))
        .collect();
    let mut notes = std::collections::HashMap::new();
    let candidates: Vec<_> = found
        .iter()
        .filter_map(|finding| {
            let (_, text) = files.get(&finding.path)?;
            let proposal = crate::repair::repair(text);
            if !proposal.clean || !proposal.changed || proposal.fixes.is_empty() {
                return None;
            }
            notes.insert(finding.path.as_str(), proposal.fixes);
            Some((finding.path.clone(), proposal.source))
        })
        .collect();
    // One interpreter invocation checks all proposals, even for a bulk edit.
    let rejected = syntax::check(cx, root, &candidates)
        .await?
        .into_iter()
        .map(|finding| finding.path)
        .collect::<std::collections::HashSet<_>>();
    let mut accepted = std::collections::HashSet::new();
    let mut repairs = Vec::new();
    for (name, fixed) in candidates {
        let Some((path, text)) = files.get(&name) else {
            continue;
        };
        if !rejected.contains(&name) && write_back(path, text, &fixed) {
            if let Some(messages) = notes.remove(name.as_str()) {
                repairs.extend(
                    messages
                        .into_iter()
                        .map(|message| format!("{name}: {message}")),
                );
            }
            accepted.insert(name);
        }
    }
    let left = found
        .iter()
        .filter(|finding| !accepted.contains(&finding.path))
        .cloned()
        .collect();
    Ok((left, repairs))
}

/// Replace `path` with `fixed` when its text still reads `before`.
fn write_back(path: &Path, before: &str, fixed: &str) -> bool {
    if !vis_lang::fs::read_to_string(path).is_ok_and(|text| text == before) {
        return false;
    }
    let temporary = path.with_extension(format!(
        "{}.vis-tmp",
        path.extension()
            .and_then(|name| name.to_str())
            .unwrap_or("py")
    ));
    use std::io::Write;
    let Ok(meta) = path.link_meta() else {
        return false;
    };
    if !meta.is_file() || meta.permissions().readonly() {
        return false;
    }
    let Ok(mut file) = vis_lang::fs::create_new(&temporary) else {
        return false;
    };
    let ready = file.set_permissions(meta.permissions()).is_ok()
        && file.write_all(fixed.as_bytes()).is_ok();
    drop(file);
    let written = ready
        && vis_lang::fs::read_to_string(path).is_ok_and(|text| text == before)
        && vis_lang::fs::rename(&temporary, path).is_ok();
    if !written {
        let _ = vis_lang::fs::remove_file(&temporary);
    }
    written
}

/// Keep the leftovers and the repairs for the next request.
async fn store(
    cx: &CallContext,
    left: &[syntax::Finding],
    repairs: &[String],
) -> Result<(), Error> {
    let rows: Vec<String> = left
        .iter()
        .map(|finding| format!("{}: {}", finding.location(), finding.message))
        .collect();
    crate::prompt::save(cx, &rows, repairs).await?;
    if rows.is_empty() {
        cx.state_delete(ERRORS).await?;
    } else {
        cx.state_set(ERRORS, rows).await?;
    }
    if repairs.is_empty() {
        cx.state_delete(REPAIRS).await?;
    } else {
        cx.state_set(REPAIRS, repairs.to_vec()).await?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Scratch(PathBuf);

    impl Drop for Scratch {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    fn scratch(name: &str) -> Scratch {
        let dir = std::env::temp_dir().join(format!("vis-py-hooks-{name}-{}", std::process::id()));
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(&dir).unwrap();
        Scratch(dir)
    }

    #[test]
    fn warmup_requires_a_python_tool_in_code() {
        for (code, expected) in [
            ("print(1)", false),
            ("# await lang.check(language='python')", false),
            (r#"print("lang.repl_eval(language='python')")"#, false),
            ("await other.lang.check(language='python')", false),
            ("await lang.repl_stop(language='python')", false),
            ("await lang.repl_status(language='python')", false),
            ("await lang.check(language='javascript')", false),
            ("await lang.check(language='rust', package='python')", false),
            ("await lang.check(language='python')", true),
            (
                "await lang.format(paths=['demo.py'], language='python')",
                true,
            ),
            (
                r#"await lang . repl_eval(language = "python", code='x')"#,
                true,
            ),
            ("await lang.run_tests(\n    language='python',\n)", true),
        ] {
            assert_eq!(
                is_relevant(&serde_json::json!({"args": [code]})),
                expected,
                "{code}"
            );
        }
    }

    #[test]
    fn a_stamp_list_sees_only_the_files_that_changed() {
        let dir = scratch("stamps");
        std::fs::write(dir.0.join("a.py"), "x = 1\n").unwrap();
        std::fs::write(dir.0.join("b.txt"), "not python\n").unwrap();
        // Two writes can share one timestamp on Windows. Set the baseline explicitly.
        std::fs::File::options()
            .write(true)
            .open(dir.0.join("a.py"))
            .unwrap()
            .set_modified(std::time::UNIX_EPOCH + std::time::Duration::from_secs(1_600_000_000))
            .unwrap();
        let first = syntax::stamps(&dir.0).unwrap();
        assert_eq!(first.len(), 1);
        std::fs::write(dir.0.join("a.py"), "x = 2\n").unwrap();
        std::fs::write(dir.0.join("c.py"), "y = 3\n").unwrap();
        let second = syntax::stamps(&dir.0).unwrap();
        assert_eq!(second.len(), 2);
        let known: Vec<(String, u64)> = first
            .iter()
            .map(|(path, stamp)| (path.to_string_lossy().into_owned(), *stamp))
            .collect();
        let changed: Vec<_> = second
            .iter()
            .filter(|(path, stamp)| !known.contains(&(path.to_string_lossy().into_owned(), *stamp)))
            .collect();
        assert_eq!(changed.len(), 2);
    }

    #[test]
    fn a_repair_leaves_an_existing_scratch_file_alone() {
        let dir = scratch("collision");
        let file = dir.0.join("a.py");
        let other = dir.0.join("a.py.vis-tmp");
        std::fs::write(&file, "f(1").unwrap();
        std::fs::write(&other, "not ours").unwrap();
        assert!(!write_back(&file, "f(1", "f(1)"));
        assert_eq!(std::fs::read_to_string(other).unwrap(), "not ours");
        assert_eq!(std::fs::read_to_string(file).unwrap(), "f(1");
    }

    #[test]
    fn a_write_back_needs_the_text_it_checked() {
        let dir = scratch("write");
        let path = dir.0.join("a.py");
        std::fs::write(&path, "x = 1\n").unwrap();
        assert!(!write_back(&path, "other\n", "x = 2\n"));
        assert_eq!(std::fs::read_to_string(&path).unwrap(), "x = 1\n");
        assert!(write_back(&path, "x = 1\n", "x = 2\n"));
        assert_eq!(std::fs::read_to_string(&path).unwrap(), "x = 2\n");
        assert!(!dir.0.join("a.py.vis-tmp").exists());
    }
}
