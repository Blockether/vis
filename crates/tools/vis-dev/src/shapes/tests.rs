use super::*;
use serde_json::{Value, json};

type Edit = fn(&mut Value);

fn root() -> std::path::PathBuf {
    let mut path = std::env::current_dir().unwrap();
    while !path.join("contract/schema").is_dir() {
        assert!(path.pop(), "run this in the workspace");
    }
    path
}

fn contract() -> Documents {
    static CONTRACT: std::sync::OnceLock<Documents> = std::sync::OnceLock::new();
    CONTRACT
        .get_or_init(|| Documents::read(&root()).unwrap())
        .clone()
}

/// The generated modules after `edit` changes a copy of one schema file.
fn edited(file: &str, edit: impl FnOnce(&mut Value)) -> Result<Vec<(String, String)>, String> {
    let mut documents = contract();
    edit(documents.file(file));
    render(&mut documents, list::AGENTS)
}

fn refusal(file: &str, edit: impl FnOnce(&mut Value)) -> String {
    edited(file, edit).unwrap_err()
}

/// One closed object with a field `value`, read as the shape `Probe`.
fn probe(value: Value) -> Result<String, String> {
    let shape = Shape {
        name: "Probe",
        module: "task",
        file: "task",
        pointer: "/$defs/probe",
        derives: &[],
        ids: &[],
        is_open: false,
    };
    let mut documents = contract();
    documents.file("task")["$defs"]["probe"] =
        json!({"type": "object", "additionalProperties": false, "properties": {"value": value}});
    render(&mut documents, &[shape]).map(|mut files| files.remove(0).1)
}

#[test]
fn the_committed_structs_are_current() {
    let root = root();
    for (name, source) in generate(&root).unwrap() {
        let path = root.join("crates/wire/vis-contract/src").join(name);
        assert_eq!(std::fs::read_to_string(path).unwrap(), source);
    }
}

#[test]
fn each_change_of_a_field_changes_the_struct() {
    let before = edited("task", |_| ()).unwrap();
    let changes: [(&str, Edit); 7] = [
        ("added", |task| {
            task["properties"]["colour"] = json!({"type": "string"});
        }),
        ("removed", |task| {
            task["properties"].as_object_mut().unwrap().remove("label");
        }),
        ("renamed", |task| {
            let fields = task["properties"].as_object_mut().unwrap();
            let label = fields.remove("label").unwrap();
            fields.insert("caption".into(), label);
        }),
        ("another type", |task| {
            task["properties"]["label"] = json!({"type": "integer"});
        }),
        ("another reference", |task| {
            task["properties"]["state"] = json!({"$ref": "#/$defs/kind"});
        }),
        ("null allowed", |task| {
            task["properties"]["label"]["type"] = json!(["string", "null"]);
        }),
        ("required", |task| {
            task["required"]
                .as_array_mut()
                .unwrap()
                .push("label".into());
        }),
    ];
    for (name, change) in changes {
        assert_ne!(edited("task", change).unwrap(), before, "{name}");
    }
}

#[test]
fn null_and_absent_have_their_own_types() {
    let source = |required: bool, kind: Value| {
        let files = edited("task", |task| {
            task["properties"]["label"] = json!({"type": kind});
            if required {
                task["required"]
                    .as_array_mut()
                    .unwrap()
                    .push("label".into());
            }
        });
        files.unwrap().remove(1).1
    };
    assert!(source(true, json!("string")).contains("    pub label: String,"));
    assert!(source(true, json!(["string", "null"])).contains("    pub label: Option<String>,"));
    let optional =
        "    #[serde(skip_serializing_if = \"Option::is_none\")]\n    pub label: Option<String>,";
    assert!(source(false, json!("string")).contains(optional));
    let both = "Nullable::is_absent\")]\n    pub label: crate::nullable::Nullable<String>,";
    assert!(source(false, json!(["string", "null"])).contains(both));
}

#[test]
fn a_known_form_gives_its_type() {
    for (schema, kind) in [
        (json!({"type": "integer"}), "i64"),
        (json!({"type": "integer", "minimum": -1}), "i64"),
        (json!({"type": "integer", "minimum": 1}), "u64"),
        (json!({"type": "boolean"}), "bool"),
        (
            json!({"type": "array", "items": {"type": ["integer", "null"]}}),
            "Vec<Option<i64>>",
        ),
        (
            json!({"$ref": "agents.json#/$defs/agent/properties/after"}),
            "Vec<String>",
        ),
        (
            json!({"$ref": "agents.json#/$defs/agent/properties/status"}),
            "crate::vocab::AgentStatus",
        ),
        (
            json!({"$ref": "gateway.json#/$defs/session_team/properties/total"}),
            "u64",
        ),
    ] {
        let source = probe(schema.clone()).unwrap();
        assert!(
            source.contains(&format!("    pub value: Option<{kind}>,")),
            "{schema}\n{source}"
        );
        let nullable = probe(json!({"anyOf": [schema, {"type": "null"}]})).unwrap();
        assert!(
            nullable.contains(&format!("Nullable<{kind}>,")),
            "{nullable}"
        );
    }
}

#[test]
fn a_bound_and_a_note_become_comments() {
    let source =
        probe(json!({"type": "string", "description": "A [name].", "maxLength": 9})).unwrap();
    assert!(
        source.contains("    /// A \\[name\\].\n    /// Bounds: `maxLength` 9.\n"),
        "{source}"
    );
}

#[test]
fn an_unknown_form_is_refused_with_its_place() {
    let place = "task.json/$defs/probe/properties/value";
    for (schema, at) in [
        (json!({}), ""),
        (json!(true), ""),
        (json!({"type": "number"}), ""),
        (json!({"type": "null"}), ""),
        (json!({"type": ["string", "integer"]}), ""),
        (json!({"type": "object"}), ""),
        (
            json!({"type": "object", "properties": {"a": {"type": "string"}}}),
            "",
        ),
        (json!({"type": "array"}), ""),
        (
            json!({"type": "array", "items": {"type": "object"}}),
            "/items",
        ),
        (json!({"const": 1}), ""),
        (json!({"enum": ["a", "b"]}), ""),
        (json!({"type": "string", "default": "a"}), "/default"),
        (json!({"type": "string", "not": {"const": "a"}}), "/not"),
        (json!({"type": "string", "x-vis-new": 1}), "/x-vis-new"),
        (json!({"allOf": [{"type": "string"}]}), ""),
        (
            json!({"anyOf": [{"type": "string"}, {"type": "integer"}]}),
            "/anyOf",
        ),
        (json!({"oneOf": [{"type": "null"}]}), "/oneOf"),
        (
            json!({"$ref": "#/$defs/kind", "maxLength": 3}),
            "/maxLength",
        ),
        (json!({"$ref": "#/$defs/probe/properties/value"}), "/$ref"),
        (json!({"$ref": "other"}), "/$ref"),
    ] {
        let error = probe(schema.clone()).unwrap_err();
        assert!(
            error.starts_with(&format!("{place}{at}: ")),
            "{schema}: {error}"
        );
    }
    let missing = probe(json!({"$ref": "#/$defs/nothing"})).unwrap_err();
    assert!(
        missing.starts_with("task.json/$defs/nothing: "),
        "{missing}"
    );
}

#[test]
fn an_unknown_form_of_an_object_is_refused_with_its_place() {
    let set = |key: &'static str, value: Value| {
        move |task: &mut Value| {
            task["$defs"]["origin"][key] = value;
        }
    };
    for key in [
        "if",
        "allOf",
        "oneOf",
        "dependentRequired",
        "patternProperties",
    ] {
        let error = refusal("task", set(key, json!({})));
        assert!(
            error.starts_with(&format!("task.json/$defs/origin/{key}: ")),
            "{error}"
        );
    }
    for (key, value) in [
        ("additionalProperties", json!(true)),
        ("additionalProperties", json!({"type": "string"})),
        ("required", json!(["nothing"])),
        ("type", json!("array")),
        ("properties", json!({"notPlain": {"type": "string"}})),
    ] {
        let error = refusal("task", set(key, value));
        assert!(
            error.starts_with("task.json/$defs/origin"),
            "{key}: {error}"
        );
    }
    let error = refusal("agents", |agents| {
        let clock = &mut agents["$defs"]["team_clock"];
        clock["properties"]["turn_id"] = json!({"type": "integer"});
    });
    assert!(
        error.starts_with("agents.json/$defs/team_clock/properties/turn_id: "),
        "{error}"
    );
}

/// The TypeScript type `Probe` of one gateway definition, and whether it is an open place.
fn typescript_probe(value: Value) -> Result<(String, bool), String> {
    let mut documents = contract();
    documents.file("gateway")["$defs"]["probe"] = value;
    let source = typescript::print(&documents)?;
    let is_open = source.contains("//   gateway.json/$defs/probe");
    let at = source
        .find("\nexport type Probe ")
        .or_else(|| source.find("\nexport interface Probe "));
    let text = source.split_at(at.unwrap() + 1).1;
    let end = text.find("\n\n").unwrap_or(text.trim_end().len());
    Ok((text.split_at(end).0.trim_end().to_owned(), is_open))
}

#[test]
fn the_committed_typescript_types_are_current() {
    let root = root();
    let path = root.join("apps/vis-companion/src/lib/wire.generated.ts");
    let source = typescript(&root).unwrap();
    assert_eq!(std::fs::read_to_string(path).unwrap(), source);
    for word in ["any", "unknown"] {
        for form in [
            format!(": {word};"),
            format!("= {word};"),
            format!("{word}[]"),
        ] {
            assert!(!source.contains(&form), "{form}");
        }
    }
}

#[test]
fn typescript_types_follow_the_schema() {
    let cases = [
        (
            json!({"type":"object","additionalProperties":false,"required":["id"],"properties":{
                "id":{"type":"string"},"at":{"type":["integer","null"],"description":"A time."}}}),
            "export interface Probe {\n  id: string;\n  /** A time. */\n  at?: number | null;\n}",
        ),
        (json!({"enum":["a","b"]}), "export type Probe = 'a' | 'b';"),
        (
            json!({"type":"array","items":{"$ref":"#/$defs/session"}}),
            "export type Probe = Session[];",
        ),
        (
            json!({"type":"object","additionalProperties":{"type":"integer"}}),
            "export type Probe = { [key: string]: number };",
        ),
        (
            json!({"type":"array","prefixItems":[{"type":"string"},{"type":"integer"}],"minItems":1,"items":false}),
            "export type Probe = [string, number?];",
        ),
    ];
    for (schema, expected) in cases {
        assert_eq!(
            typescript_probe(schema).unwrap(),
            (expected.to_owned(), false)
        );
    }
}

#[test]
fn typescript_lists_an_open_place() {
    let (source, is_open) = typescript_probe(json!({"type":"object"})).unwrap();
    assert_eq!(source, "export type Probe = { [key: string]: JsonValue };");
    assert!(is_open);
}

#[test]
fn typescript_refuses_a_form_without_a_rule() {
    for (schema, reason) in [
        (
            json!({"type":"string","unevaluatedItems":false}),
            "this keyword is not supported",
        ),
        (json!({"type":"decimal"}), "is not supported"),
        (
            json!({"properties":{"id":{"type":"string"}}}),
            "fields without the type",
        ),
        (
            json!({"type":"object","required":["id"]}),
            "no schema for the required",
        ),
    ] {
        let error = typescript_probe(schema).unwrap_err();
        assert!(error.contains("gateway.json/$defs/probe"), "{error}");
        assert!(error.contains(reason), "{error}");
    }
}
