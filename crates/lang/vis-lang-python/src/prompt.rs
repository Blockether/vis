//! What the model reads about these tools.

/// The extension's prompt.
pub const PROMPT: &str = "Python tools, not shell (signatures: doc(name)):
- Format -> py.format (paths write by default; dry=True previews; source stays in memory)
- Lint and check types -> py.check
- Test without REPL -> py.run_tests (coverage=True: gaps per file, raw JSON via py.read_coverage(report); affected=True: full discovery when dependencies are uncertain)
- Changed paths -> py.affected(); wait from a revision -> py.watch_changes(revision, timeout)
- Start with project dependencies -> py.repl_start (install failures in detail)
- Find a live REPL -> py.repl_status (it persists between calls)
- Evaluate with project packages -> py.repl_eval (not sandbox Python); call py.repl_start if stopped
- Refresh loaded source in place -> py.repl_refresh; existing imports and instances may need rebinding
- End REPL -> py.repl_stop; confirm before discarding globals";

use vis_extension::{CallContext, ContextFacts};

fn filename(session: &str) -> Option<String> {
    (!session.is_empty()
        && session.len() <= 128
        && session
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'-' | b'_')))
    .then(|| format!("syntax-{session}.txt"))
}

fn render(errors: &[String], repairs: &[String]) -> String {
    let mut text = String::new();
    for (heading, lines) in [
        ("Python syntax errors", errors),
        ("Python repairs", repairs),
    ] {
        if lines.is_empty() {
            continue;
        }
        text.push_str(heading);
        text.push_str(":\n");
        for line in lines.iter().take(12) {
            text.extend(
                line.chars()
                    .take(150)
                    .map(|c| if c.is_control() { ' ' } else { c }),
            );
            text.push('\n');
        }
        if lines.len() > 12 {
            text.push_str("…\n");
        }
    }
    text
}

pub(crate) async fn save(
    cx: &CallContext,
    errors: &[String],
    repairs: &[String],
) -> vis_extension::Result<()> {
    let caller: serde_json::Value = cx.host_call("caller", ()).await?;
    let Some(name) = caller
        .get("session_id")
        .and_then(|id| id.as_str())
        .and_then(filename)
    else {
        return Ok(());
    };
    let path = cx.state_dir().await?.join(name);
    if errors.is_empty() && repairs.is_empty() {
        match vis_lang::fs::remove_file(path) {
            Err(e) if e.kind() != std::io::ErrorKind::NotFound => return Err(e.into()),
            _ => (),
        }
    } else {
        vis_lang::fs::write(path, render(errors, repairs))?;
    }
    Ok(())
}

pub async fn report(
    cx: &CallContext,
    facts: ContextFacts,
) -> vis_extension::Result<Option<String>> {
    let Some(name) = filename(&facts.session_id) else {
        return Ok(None);
    };
    let Ok(dir) = cx.state_dir().await else {
        return Ok(None);
    };
    Ok(vis_lang::fs::read_to_string(dir.join(name))
        .ok()
        .filter(|text| !text.trim().is_empty()))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn separate_reports_are_bounded_and_clear_when_clean() {
        assert_ne!(filename("session-1"), filename("session-2"));
        assert!(filename("").is_none());
        assert!(filename("../x").is_none());
        assert_eq!(render(&[], &[]), "");
        let lines = vec!["🐈".repeat(500); 100];
        assert!(render(&lines, &lines).len() + PROMPT.len() < 16384);
        assert!(render(&[], &["x.py: closed (".into()]).contains("x.py: closed ("));
    }
}
