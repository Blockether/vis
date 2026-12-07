//! Format the gateway report after extension reload.

use super::{Target, catalog::text, presets::list};
use serde_json::Value;

#[derive(Debug, PartialEq, Eq)]
pub struct Report {
    pub title: &'static str,
    pub body: String,
    pub project: Option<Target>,
}

fn count(value: &Value, key: &str) -> u64 {
    value[key].as_u64().unwrap_or_default()
}

fn names(items: &[Value], max: usize) -> String {
    items
        .iter()
        .take(max)
        .filter_map(Value::as_str)
        .collect::<Vec<_>>()
        .join(", ")
}

fn found(scope: &Value) -> bool {
    count(scope, "loaded") > 0 || count(scope, "failed") > 0
}

fn scope_line(scope: &Value) -> String {
    let (label, lower) = match text(scope, "scope") {
        "project" => ("Project extensions", "project extensions"),
        _ => ("Machine extensions", "machine extensions"),
    };
    let dirs = list(scope, "dirs");
    let dirs = names(dirs, dirs.len());
    if !found(scope) {
        return format!("No {lower} in {dirs}.");
    }
    let extensions = list(scope, "extensions");
    let mut label_names = String::new();
    if !extensions.is_empty() {
        label_names.push_str(" (");
        label_names.push_str(&names(extensions, 8));
        if extensions.len() > 8 {
            label_names.push_str(&format!(" and {} more", extensions.len() - 8));
        }
        label_names.push(')');
    }
    format!(
        "{label} ({dirs}): {} loaded{label_names}, {} failed.",
        count(scope, "loaded"),
        count(scope, "failed")
    )
}

pub fn report(
    result: &Value,
    global: bool,
    settings_error: Option<&str>,
    project: Option<&Value>,
) -> Report {
    let failed = count(result, "failed");
    let scopes = list(result, "scopes");
    let title = if scopes.is_empty() || scopes.iter().any(found) {
        "Extensions reloaded"
    } else if global {
        "No machine extensions found"
    } else {
        "No extensions found"
    };
    let mut lines = if scopes.is_empty() {
        vec![format!(
            "{} loaded, {failed} failed.",
            count(result, "loaded")
        )]
    } else {
        scopes.iter().map(scope_line).collect()
    };
    let project = project.filter(|p| global && p.is_object());
    if let Some(project) = project {
        let project_count = count(project, "count");
        if project_count > 0 {
            let suffix = if project_count == 1 {
                "extension"
            } else {
                "extensions"
            };
            let extensions = list(project, "names");
            lines.push(format!(
                "This project has {project_count} {suffix} ({}).",
                names(extensions, extensions.len())
            ));
        }
    }
    if global {
        lines.push("Project extensions reload in Project settings.".into());
    }
    if let Some(error) = settings_error {
        lines.push(format!("Settings unavailable: {error}"));
    } else if failed > 0 {
        lines.push("Each failed extension shows its error.".into());
    }
    Report {
        title,
        body: lines.join("\n"),
        project: project.and_then(|data| {
            let id = text(data, "target_id");
            (!id.is_empty()).then(|| Target {
                scope: "project".into(),
                id: id.into(),
                label: text(data, "label").into(),
            })
        }),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn reports_empty_directories_and_names_the_project_action() {
        let empty = json!({"loaded":0,"failed":0,"scopes":[{"scope":"global","dirs":["/home/user/.vis/extensions"],"loaded":0,"failed":0,"extensions":[]}]});
        let project = json!({"target_id":"p1","count":2,"names":["clj","py"]});
        let note = report(&empty, true, None, Some(&project));
        assert_eq!(note.title, "No machine extensions found");
        assert_eq!(
            note.body,
            "No machine extensions in /home/user/.vis/extensions.\nThis project has 2 extensions (clj, py).\nProject extensions reload in Project settings."
        );
        assert_eq!(note.project.unwrap().id, "p1");
        assert_eq!(
            report(&empty, false, None, Some(&project)).title,
            "No extensions found"
        );
    }

    #[test]
    fn reports_the_counts_and_explains_partial_failures() {
        let result = json!({"loaded":3,"failed":1,"scopes":[{"scope":"global","dirs":["/home/user/.vis/extensions"],"loaded":1,"failed":0,"extensions":["memo"]},{"scope":"project","dirs":["/work/app/.vis/extensions"],"loaded":2,"failed":1,"extensions":["clj","py"]}]});
        let note = report(&result, false, None, None);
        assert_eq!(note.title, "Extensions reloaded");
        assert_eq!(
            note.body,
            "Machine extensions (/home/user/.vis/extensions): 1 loaded (memo), 0 failed.\nProject extensions (/work/app/.vis/extensions): 2 loaded (clj, py), 1 failed.\nEach failed extension shows its error."
        );
        let unavailable = report(&result, false, Some("Offline"), None);
        assert!(unavailable.body.ends_with("Settings unavailable: Offline"));
        assert!(!unavailable.body.contains("Each failed extension"));
    }
}
