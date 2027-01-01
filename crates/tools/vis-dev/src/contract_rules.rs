//! Keep only the contract rules that the gateway checks itself.

use serde_json::{Map, Value, json};
use std::path::Path;
use vis_dev::openapi;

/// The documents and the definitions that the gateway names. Each brings the ones it refers to.
const ROOTS: [(&str, &[&str]); 7] = [
    ("activity", &["presentation"]),
    (
        "agents",
        &[
            "answer",
            "ask",
            "cancel",
            "record_request",
            "result",
            "run",
            "spawn",
        ],
    ),
    ("automations", &["automation_input", "automation_patch"]),
    (
        "council",
        &[
            "get_request",
            "page_request",
            "publish",
            "space_request",
            "threads_request",
            "wake",
        ],
    ),
    (
        "gateway",
        &[
            "session_tool_request",
            "client_call_result",
            "client_extensions",
            "council_watch_request",
            "provider_account_add",
            "provider_reset",
            "sdk_event_request",
            "sdk_notification_request",
            "secret_set_request",
            "speech_request",
            "visualization_state",
        ],
    ),
    (
        "view",
        &[
            "anchor",
            "component",
            "input_view",
            "live_op",
            "live_view",
            "operator_action",
        ],
    ),
    ("voice", &["start"]),
];

pub(crate) fn generate(root: &Path) -> Vec<u8> {
    let mut kept = Kept {
        root,
        documents: Map::new(),
        rules: Map::new(),
    };
    for (document, names) in ROOTS {
        for name in names {
            kept.keep(document, name);
        }
    }
    // The fault line templates of the contract, for the node refusal text.
    let mut messages = kept
        .document("common")
        .get("x-vis-error-messages")
        .cloned()
        .unwrap_or_default();
    if let Some(table) = messages.as_object_mut() {
        table.remove("description");
        table.remove("rules");
    }
    let mut rules = kept.rules;
    rules.insert("$messages".into(), messages);
    let mut compact = Value::Object(rules);
    compact.sort_all_objects();
    serde_json::to_vec(&compact).expect("encode contract rules")
}

struct Kept<'a> {
    root: &'a Path,
    documents: Map<String, Value>,
    /// Each rule under `document/definition`.
    rules: Map<String, Value>,
}

/// A keyword that no check of the gateway needs.
fn is_left_out(document: &str, key: &str) -> bool {
    // The gateway leaves these rules of a View to its readers.
    let of_view = [
        "contentEncoding",
        "exclusiveMinimum",
        "format",
        "pattern",
        "propertyNames",
    ];
    let checked = [
        "x-vis-fill",
        "x-vis-max-line-length",
        "x-vis-max-lines",
        "x-vis-patch-targets",
    ];
    matches!(
        key,
        "$comment" | "description" | "readOnly" | "title" | "writeOnly"
    ) || document == "view" && of_view.contains(&key)
        || key.starts_with("x-vis-") && !checked.contains(&key)
}

impl Kept<'_> {
    fn document(&mut self, name: &str) -> &Value {
        let root = self.root;
        let read = || openapi::read_schema(root, name);
        self.documents.entry(name).or_insert_with(read)
    }

    fn keep(&mut self, document: &str, name: &str) {
        let place = format!("{document}/{name}");
        if self.rules.contains_key(&place) {
            return;
        }
        self.rules.insert(place.clone(), Value::Null);
        let rule = self.document(document).pointer(&format!("/$defs/{name}"));
        let rule = rule.expect("a contract definition").clone();
        let compact = self.rule(document, &rule);
        self.rules.insert(place, compact);
    }

    /// `document/definition`, or `document/definition/field`, of a reference.
    fn target(&mut self, document: &str, path: &str) -> String {
        let (file, place) = path.split_once("#/$defs/").expect("a named reference");
        let document = file.strip_suffix(".json").unwrap_or(document);
        if (document, place) == ("common", "non_blank_string") {
            return "common/non_blank_string".into();
        }
        let (name, field) = match place.split_once("/properties/") {
            Some((name, field)) => (name, format!("/{field}")),
            None => (place, String::new()),
        };
        let is_plain = |name: &str| !name.contains(['/', '~']);
        let is_known = is_plain(name) && is_plain(field.trim_start_matches('/'));
        assert!(is_known, "a deep reference {path}");
        self.keep(document, name);
        format!("{document}/{name}{field}")
    }

    fn rule(&mut self, document: &str, rule: &Value) -> Value {
        let Some(fields) = rule.as_object() else {
            return rule.clone();
        };
        // The gateway checks only the length of a text beside its reference. A View has its own
        // checks for the rest.
        let beside = ["$ref", "default", "maxLength", "minLength", "x-vis-fill"];
        let is_checked =
            |key: &String| is_left_out(document, key) || beside.contains(&key.as_str());
        assert!(
            document == "view" || !fields.contains_key("$ref") || fields.keys().all(is_checked),
            "a rule beside a reference of {document}.json: {rule}"
        );
        let mut kept = Map::new();
        for (key, value) in fields.iter().filter(|(key, _)| !is_left_out(document, key)) {
            // The one form beside null: a value fits at most one of them.
            let is_optional = key == "anyOf" && {
                let forms = value.as_array().expect("a list of rules");
                forms.len() == 2 && forms.contains(&json!({"type": "null"}))
            };
            let key = if is_optional { "oneOf" } else { key.as_str() };
            let value = match key {
                "$ref" => self
                    .target(document, value.as_str().expect("a path"))
                    .into(),
                "allOf" | "oneOf" => {
                    let rules = value.as_array().expect("a list of rules").iter();
                    rules.map(|rule| self.rule(document, rule)).collect()
                }
                "properties" => {
                    let rules = value.as_object().expect("the rules of fields").iter();
                    let rules = rules.map(|(key, rule)| (key.clone(), self.rule(document, rule)));
                    Value::Object(rules.collect())
                }
                "additionalProperties" | "else" | "if" | "items" | "not" | "then" => {
                    self.rule(document, value)
                }
                "const"
                | "default"
                | "dependentRequired"
                | "enum"
                | "exclusiveMinimum"
                | "format"
                | "maxItems"
                | "maximum"
                | "maxLength"
                | "maxProperties"
                | "minItems"
                | "minimum"
                | "minLength"
                | "minProperties"
                | "pattern"
                | "required"
                | "type"
                | "uniqueItems"
                | "x-vis-fill"
                | "x-vis-max-line-length"
                | "x-vis-max-lines"
                | "x-vis-patch-targets" => value.clone(),
                _ => panic!("the gateway does not check {key} of {document}.json"),
            };
            kept.insert(key.to_owned(), value);
        }
        Value::Object(kept)
    }
}
