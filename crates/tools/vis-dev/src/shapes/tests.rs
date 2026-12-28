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
    render(&documents, list::SHAPES)
}

fn refusal(file: &str, edit: impl FnOnce(&mut Value)) -> String {
    edited(file, edit).unwrap_err()
}

/// One closed object with a field `value`, read as the shape `Probe` of the module `task`.
fn probe(value: Value) -> Result<String, String> {
    let shape = Shape {
        name: "Probe",
        module: "task",
        file: "task",
        pointer: "/$defs/probe",
        derives: &[],
        ids: &[],
    };
    let mut documents = contract();
    documents.file("task")["$defs"]["probe"] =
        json!({"type": "object", "additionalProperties": false, "properties": {"value": value}});
    let files = render(&documents, &[shape])?;
    let mut files = files.into_iter();
    Ok(files.find(|(name, _)| name == "task_gen.rs").unwrap().1)
}

#[test]
fn the_committed_structs_are_current() {
    let root = root();
    for (name, source) in generate(&root).unwrap() {
        let path = root.join("crates/wire/vis-contract/src").join(name);
        assert_eq!(std::fs::read_to_string(path).unwrap(), source);
    }
}

/// The hook before a push formats each `.rs` file and compares.
#[test]
fn the_committed_structs_have_the_style_of_rustfmt() {
    let root = root();
    let names = generate(&root).unwrap().into_iter().map(|(name, _)| name);
    let paths = names.map(|name| root.join("crates/wire/vis-contract/src").join(name));
    let status = std::process::Command::new("rustfmt")
        .args(["--edition", "2024", "--check"])
        .args(paths)
        .status()
        .unwrap();
    assert!(status.success());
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
        let mut files = files.unwrap().into_iter();
        files.find(|(name, _)| name == "task_gen.rs").unwrap().1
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
        (
            json!({"type": "integer", "minimum": 0, "maximum": u32::MAX}),
            "u32",
        ),
        (json!({"type": "number"}), "f64"),
        (json!({"type": "boolean"}), "bool"),
        (json!({"const": true}), "bool"),
        (json!({"type": "object"}), "crate::open::Object"),
        (
            json!({"type": "array", "items": {"type": ["integer", "null"]}}),
            "Vec<Option<i64>>",
        ),
        (
            json!({"type": "object", "additionalProperties": {"type": "integer"}}),
            "std::collections::BTreeMap<String, i64>",
        ),
        (
            json!({"$ref": "agents.json#/$defs/agent/properties/after"}),
            "Vec<String>",
        ),
        (
            json!({"$ref": "agents.json#/$defs/role"}),
            "crate::agents::Role",
        ),
        (json!({"enum": ["a", "live-view"]}), "ProbeValue"),
        (json!({"type": ["string", "integer"]}), "ProbeValue"),
        (
            json!({"type": "object", "properties": {"a": {"type": "string"}}}),
            "ProbeValue",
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
fn any_json_can_be_null() {
    for schema in [json!({}), json!(true), json!({"description": "Any."})] {
        let source = probe(schema).unwrap();
        assert!(source.contains("Nullable<crate::open::Any>,"), "{source}");
    }
}

/// Two objects that `kind` tells apart. `count` is text in one and a number in the other.
fn tagged() -> Value {
    let row = |words: Value, count: &str| {
        json!({"type": "object", "additionalProperties": false, "required": ["kind", "count"],
            "properties": {"kind": words, "count": {"type": count}, "note": {"type": "string"}}})
    };
    json!({"oneOf": [row(json!({"enum": ["a", "b"]}), "string"),
        row(json!({"const": "c"}), "number")]})
}

#[test]
fn a_tagged_union_has_a_variant_for_each_word() {
    let source = probe(tagged()).unwrap();
    for part in [
        "#[serde(tag = \"kind\", try_from = \"ProbeValueFields\")]\npub enum ProbeValue {",
        "    A(ProbeValueA),\n",
        "    B(ProbeValueB),\n",
        "    C(ProbeValueC),\n",
        "pub struct ProbeValueA {\n    pub count: String,\n",
        "pub struct ProbeValueC {\n    pub count: f64,\n",
        "impl ProbeValueC {",
        "impl From<ProbeValueC> for ProbeValue {",
        "    count: Option<serde_json::Value>,\n    note: Option<String>,\n}",
    ] {
        assert!(source.contains(part), "{part}\n{source}");
    }
}

#[test]
fn a_union_of_json_types_has_a_branch_for_each() {
    let object = json!({"type": "object", "properties": {"message": {"type": "string"}}});
    let source = probe(json!({"anyOf": [{"type": "string"}, object]})).unwrap();
    assert!(
        source.contains("    Text(String),\n    Object(Box<ProbeValueObject>),"),
        "{source}"
    );
}

#[test]
fn a_node_of_a_view_stays_as_it_came() {
    let node = json!({"$ref": "view.json#/$defs/component"});
    let source = probe(json!({"type": "array", "items": node})).unwrap();
    assert!(
        source.contains("    pub value: Option<Vec<crate::open::Any>>,"),
        "{source}"
    );
}

#[test]
fn a_float_takes_eq_from_each_type_around_it() {
    let inner = |kind: &str| {
        let row = json!({"type": "object", "properties": {"a": {"type": kind}}});
        let source = probe(json!({"type": "array", "items": row})).unwrap();
        source.matches(", Eq, ").count()
    };
    assert_eq!((inner("integer"), inner("number")), (2, 0));
}

#[test]
fn the_same_words_twice_are_refused() {
    let words = json!({"enum": ["a", "b"]});
    let row = |words: &Value| json!({"type": "object", "properties": {"kind": words}});
    let pair = json!({"type": "object", "properties": {"one": row(&words), "two": row(&words)}});
    let error = probe(pair).unwrap_err();
    assert!(error.contains("has the same words"), "{error}");
}

#[test]
fn a_copy_of_a_recursive_shape_must_be_equal() {
    let error = refusal("activity", |activity| {
        activity["$defs"]["row2"]["properties"]["summary"] = json!({"type": "integer"});
    });
    assert!(
        error.starts_with("activity.json/$defs/row2: \"summary\""),
        "{error}"
    );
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
        (json!({"type": "null"}), ""),
        (json!({"type": "array"}), ""),
        (json!({"const": 1}), ""),
        (json!({"enum": ["a", null, 2]}), "/enum"),
        (json!({"enum": ["Not a word"]}), ""),
        (json!({"enum": ["a_b", "a-b"]}), ""),
        (json!({"type": "string", "items": {}}), "/items"),
        (json!({"type": "string", "new": 1}), "/new"),
        (json!({"allOf": [{"type": "string"}]}), ""),
        (
            json!({"anyOf": [{"type": "string"}, {"type": "string", "minLength": 1}]}),
            "",
        ),
        (json!({"oneOf": [{"type": "null"}]}), "/oneOf"),
        (
            json!({"type": "object", "patternProperties": {"^a": {"type": "string"}}}),
            "/patternProperties",
        ),
        (json!({"$ref": "#/$defs/kind", "items": {}}), "/items"),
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
    for (key, value) in [
        ("allOf", json!([{"properties": {"a": {"type": "string"}}}])),
        ("oneOf", json!([{"properties": {"a": {"type": "string"}}}])),
        ("patternProperties", json!({})),
    ] {
        let error = refusal("task", set(key, value));
        assert!(
            error.starts_with("task.json/$defs/origin/"),
            "{key}: {error}"
        );
    }
    for (key, value) in [
        ("required", json!(["nothing"])),
        ("type", json!("array")),
        ("properties", json!({"turn": {"type": "decimal"}})),
    ] {
        let error = refusal("task", set(key, value));
        assert!(
            error.starts_with("task.json/$defs/origin"),
            "{key}: {error}"
        );
    }
    let error = refusal("gateway", |gateway| {
        gateway["$defs"]["step"]["properties"]["id"] = json!({"type": "integer"});
    });
    assert!(
        error.starts_with("gateway.json/$defs/step/properties/id: "),
        "{error}"
    );
}

#[test]
fn an_id_has_its_own_type() {
    let source = |name: &str, value: Value| {
        let files = edited("task", |task| task["properties"][name] = value).unwrap();
        let mut files = files.into_iter();
        files.find(|(name, _)| name == "task_gen.rs").unwrap().1
    };
    let text = json!({"type": "string"});
    let list = json!({"type": "array", "items": text});
    assert!(source("into_turn_id", text).contains("into_turn_id: Option<crate::ids::TurnId>,"));
    assert!(source("turn_ids", list).contains("turn_ids: Option<Vec<crate::ids::TurnId>>,"));
    // Voice has its own sessions.
    let voice = source("voice_session_id", json!({"type": "string"}));
    assert!(voice.contains("voice_session_id: Option<crate::ids::VoiceSessionId>,"));
    assert!(source("turn_id", json!({"type": "integer"})).contains("turn_id: Option<i64>,"));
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

/// `gateway.json` holds many domains. Its name put a new type in a module that held them all.
#[test]
fn a_new_type_of_the_gateway_needs_the_module_of_its_domain() {
    let refused = refusal("gateway", |schema| {
        schema["$defs"]["probe"] = json!({"type": "object", "additionalProperties": false,
            "properties": {"value": {"type": "string"}}});
        schema["$defs"]["space"]["properties"]["probe"] = json!({"$ref": "#/$defs/probe"});
    });
    assert!(
        refused.contains("Name the module of `/$defs/probe`"),
        "{refused}"
    );
}
