//! Checks and model findings for the selected review view.

use std::{rc::Rc, time::Instant};

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use vis_engine::driver::Provider;
use vis_gateway_core::{Gateway, store::SessionFacts};

mod checks;
mod model;
mod state;

#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
struct Finding {
    path: String,
    line: u64,
    body: String,
}

impl Finding {
    fn new(path: &str, line: u64, body: impl Into<String>) -> Self {
        Self {
            path: path.into(),
            line,
            body: body.into(),
        }
    }
}

#[derive(Default, Deserialize, Serialize)]
struct ResultSet {
    revision: String,
    findings: Vec<Finding>,
    summary: String,
    log: Vec<String>,
}

/// Run only after the journal and Git have built the final view. The optional
/// provider is the gateway's model driver, not a session turn or tool runner.
pub(super) async fn apply(
    gateway: &Gateway,
    facts: &SessionFacts,
    request: &Value,
    view: &mut Value,
    provider: Option<Rc<dyn Provider>>,
) -> Result<(), String> {
    let action = request["action"].as_str().unwrap_or("read");
    let Some(revision) = view["revision"].as_str().filter(|s| !s.is_empty()) else {
        return Ok(());
    };
    if matches!(action, "checks" | "tests" | "ai")
        && request["revision"]
            .as_str()
            .is_some_and(|seen| seen != revision)
    {
        return Err("Review changed. Refresh before running analysis.".into());
    }
    let revision = if matches!(request["scope"].as_str(), Some("head" | "base")) {
        // Git's comparison can change when a ref moves, even with no journal step.
        let comparison = json!([revision, view["files"]]);
        vis_codec::etag::sha256_hex(comparison.to_string().as_bytes())
    } else {
        revision.to_owned()
    };
    let paths = state::Paths::new(gateway, facts, request);
    let (mut checked, mut reviewed) = paths.load().await;
    let start = Instant::now();
    let mut save_error = false;
    match action {
        "checks" | "tests" => {
            let files = view["files"].as_array().map_or(&[][..], Vec::as_slice);
            let result = run_checks(gateway, facts, files, action == "tests", &revision).await;
            save_error = !paths.save(false, &result).await;
            checked = Some(result);
        }
        "ai" => {
            let provider = provider.ok_or("AI review has no configured model service.")?;
            let old = reviewed.as_ref().map_or(&[][..], |r| r.findings.as_slice());
            let (summary, findings) = model::review(gateway, facts, view, old, provider).await?;
            let result = ResultSet {
                revision: revision.clone(),
                summary,
                log: vec![format!(
                    "AI review: {} findings ({:.1}s).",
                    findings.len(),
                    start.elapsed().as_secs_f64()
                )],
                findings,
            };
            save_error = !paths.save(true, &result).await;
            reviewed = Some(result);
        }
        _ => {}
    }
    publish(
        view,
        &revision,
        checked.into_iter().chain(reviewed),
        save_error,
    );
    Ok(())
}

async fn run_checks(
    gateway: &Gateway,
    facts: &SessionFacts,
    files: &[Value],
    tests: bool,
    revision: &str,
) -> ResultSet {
    let start = Instant::now();
    let mut findings = checks::diff(files);
    let (language, mut log) = checks::language(gateway, facts, files, tests).await;
    findings.extend(language);
    let label = if tests { "Checks and tests" } else { "Checks" };
    log.push(format!(
        "{label}: {} findings ({:.1}s).",
        findings.len(),
        start.elapsed().as_secs_f64()
    ));
    ResultSet {
        revision: revision.to_owned(),
        summary: format!("{label}: {} findings.", findings.len()),
        findings,
        log,
    }
}

fn publish(
    view: &mut Value,
    revision: &str,
    results: impl Iterator<Item = ResultSet>,
    save_error: bool,
) {
    let mut findings = Vec::new();
    let mut summaries = Vec::new();
    let mut log = view["log"].as_array().cloned().unwrap_or_default();
    for result in results.filter(|r| r.revision == revision) {
        findings.extend(result.findings);
        if !result.summary.is_empty() {
            summaries.push(result.summary);
        }
        log.extend(result.log.into_iter().map(Value::String));
    }
    view["findings"] = json!(findings);
    view["summary"] = json!(summaries.join("\n"));
    if save_error {
        log.push(json!("Review results could not be saved."));
    }
    view["log"] = json!(log);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn current_results_replace_stale_findings_and_keep_the_view_log() {
        let mut view = json!({"log":["Refreshed"], "findings":["stale"]});
        let old = ResultSet {
            revision: "old".into(),
            findings: vec![Finding::new("a.py", 1, "Fixed")],
            ..ResultSet::default()
        };
        let valid = ResultSet {
            revision: "now".into(),
            findings: vec![Finding::new("a.py", 2, "Open")],
            summary: "One finding".into(),
            log: vec!["Checked".into()],
        };
        publish(&mut view, "now", [old, valid].into_iter(), false);
        assert_eq!(
            view["findings"],
            json!([{"path":"a.py", "line":2, "body":"Open"}])
        );
        assert_eq!(view["summary"], "One finding");
        assert_eq!(view["log"], json!(["Refreshed", "Checked"]));
        publish(&mut view, "next", std::iter::empty(), false);
        assert_eq!(view["findings"], json!([]));
        assert_eq!(view["summary"], "");
    }
}
