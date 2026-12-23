use super::{Fact, Facts, render, render_with};
use serde_json::Value;

const RULES: &str = "Runtime rules.\n{{#shell_on}}Prefer `{{shell}}`.\n{{/shell_on}}{{^shell_on}}Shell is off. Turn on '{{shell_setting}}'.\n{{/shell_on}}";

#[test]
fn a_template_keeps_the_section_for_the_shell_setting() {
    let (verb, setting, other) = if cfg!(windows) {
        ("powershell", "PowerShell commands", "bash")
    } else {
        ("bash", "Bash commands", "powershell")
    };
    let on = render(
        RULES,
        Facts {
            shell_on: true,
            session_root: "",
        },
    );
    assert_eq!(on, format!("Runtime rules.\nPrefer `{verb}`.\n"));
    let off = render(
        RULES,
        Facts {
            shell_on: false,
            session_root: "",
        },
    );
    assert_eq!(
        off,
        format!("Runtime rules.\nShell is off. Turn on '{setting}'.\n")
    );
    assert!(!on.contains(other) && !off.contains(other));
}

#[test]
fn the_session_root_shows_only_when_known() {
    let template = "{{#session_root}}Commands start in `{{session_root}}`. {{/session_root}}Run.";
    let facts = |session_root| Facts {
        shell_on: true,
        session_root,
    };
    assert_eq!(
        render(template, facts("~/vis")),
        "Commands start in `~/vis`. Run."
    );
    assert_eq!(render(template, facts("")), "Run.");
}

#[test]
fn plain_text_and_malformed_tags_stay_as_written() {
    let facts = Facts {
        shell_on: true,
        session_root: "",
    };
    assert_eq!(render("No tags {here}.", facts), "No tags {here}.");
    assert_eq!(
        render("{{nope}} {{#nope}}x{{/nope}}", facts),
        "{{nope}} {{#nope}}x{{/nope}}"
    );
    assert_eq!(render("{{#shell_on}}open", facts), "{{#shell_on}}open");
    assert_eq!(
        render("{{/shell_on}} {{open", facts),
        "{{/shell_on}} {{open"
    );
    assert_eq!(
        render("{{^windows}}{{#shell_on}}a{{/shell_on}}{{/windows}}", facts),
        if cfg!(windows) { "" } else { "a" }
    );
}

#[test]
fn a_line_with_only_a_section_tag_is_removed() {
    let template = "Rules.\n  {{#shell_on}}\nUse `{{shell}}`.\n  {{/shell_on}}\nEnd.";
    let on = render(
        template,
        Facts {
            shell_on: true,
            session_root: "",
        },
    );
    let verb = if cfg!(windows) { "powershell" } else { "bash" };
    assert_eq!(on, format!("Rules.\nUse `{verb}`.\nEnd."));
    assert_eq!(
        render(
            template,
            Facts {
                shell_on: false,
                session_root: ""
            }
        ),
        "Rules.\nEnd."
    );
}

/// Spec files from github.com/mustache/spec (MIT, see the LICENSE beside them).
const SPEC: [(&str, &str); 3] = [
    (
        "interpolation",
        include_str!("../../../../tests/fixtures/mustache/interpolation.json"),
    ),
    (
        "sections",
        include_str!("../../../../tests/fixtures/mustache/sections.json"),
    ),
    (
        "inverted",
        include_str!("../../../../tests/fixtures/mustache/inverted.json"),
    ),
];

/// Spec cases that differ on purpose: an unknown name stays as written so prompt
/// inspection shows it, and the text is not HTML.
const DIFFERENT: [(&str, &str); 4] = [
    ("interpolation", "HTML Escaping"),
    ("interpolation", "Basic Context Miss Interpolation"),
    ("sections", "Context Misses"),
    ("inverted", "Context Misses"),
];

/// Whether a spec case uses only flat data and the tags this renderer has.
fn supported(case: &Value) -> bool {
    let flat = case["data"].as_object().is_some_and(|data| {
        data.values()
            .all(|value| !value.is_object() && !value.is_array())
    });
    let template = case["template"].as_str().unwrap_or_default();
    let tags = template
        .split("{{")
        .skip(1)
        .filter_map(|tag| tag.split_once("}}").map(|(tag, _)| tag.trim()));
    let plain = tags.into_iter().all(|tag| {
        let name = tag.trim_start_matches(['#', '^', '/']).trim();
        !name.is_empty()
            && !name.contains('.')
            && !tag.starts_with(['{', '&', '=', '!', '>', '<', '$'])
    });
    flat && plain && case.get("partials").is_none()
}

fn spec_render(case: &Value) -> String {
    let data = &case["data"];
    render_with(
        case["template"].as_str().unwrap_or_default(),
        &|name| match data.get(name) {
            Some(Value::String(text)) => Fact::Text(text.as_str().into()),
            Some(Value::Bool(flag)) => Fact::Flag(*flag),
            Some(Value::Number(number)) => Fact::Text(number.to_string().into()),
            Some(Value::Null) => Fact::Text("".into()),
            _ => Fact::Unknown,
        },
    )
}

#[test]
fn the_mustache_spec_cases_for_variables_and_sections_pass() {
    let mut run = 0;
    let mut failed = Vec::new();
    for (file, text) in SPEC {
        let spec: Value = serde_json::from_str(text).expect("spec JSON");
        for case in spec["tests"].as_array().expect("spec tests") {
            if !supported(case) {
                continue;
            }
            run += 1;
            let name = case["name"].as_str().unwrap_or_default();
            let passed = spec_render(case) == case["expected"].as_str().unwrap_or_default();
            if passed == DIFFERENT.contains(&(file, name)) {
                failed.push(format!("{file}: {name}: {:?}", spec_render(case)));
            }
        }
    }
    assert!(failed.is_empty(), "{run} cases run; wrong: {failed:#?}");
    assert!(run > 40, "only {run} spec cases are supported");
}
