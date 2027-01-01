use std::collections::{BTreeMap, BTreeSet};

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
fn the_committed_types_are_current() {
    let root = root();
    for (path, source) in generate(&root).unwrap() {
        let committed = std::fs::read_to_string(root.join(&path)).unwrap();
        assert!(committed == source, "stale: {}", path.display());
    }
}

/// The hook before a push formats each `.rs` file and compares.
#[test]
fn the_committed_structs_have_the_style_of_rustfmt() {
    let root = root();
    let paths = generate(&root).unwrap().into_iter().map(|(path, _)| path);
    let paths = paths.filter(|path| path.extension().is_some_and(|kind| kind == "rs"));
    let status = std::process::Command::new("rustfmt")
        .args(["--edition", "2024", "--check"])
        .args(paths.map(|path| root.join(path)))
        .status()
        .unwrap();
    assert!(status.success());
}

#[test]
fn an_open_object_can_embed_disjoint_fields_from_another() {
    let files = edited("gateway", |_| ()).unwrap();
    let gateway = files
        .iter()
        .find(|(file, _)| file == "gateway_gen.rs")
        .unwrap();
    assert!(
        gateway
            .1
            .contains("#[serde(flatten)]\n    pub error_details: ErrorDetails,")
    );
    let error = refusal("gateway", |gateway| {
        gateway["$defs"]["error_body"]["properties"]["id"] = json!({"type": "string"});
    });
    assert!(error.contains("must have disjoint fields"), "{error}");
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
        (json!({"const": false}), "bool"),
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

/// A union that has each JSON type and lists of itself is any JSON. A smaller one is not.
#[test]
fn a_union_of_all_json_types_is_any_json() {
    let source = |words: Value| {
        probe(json!({"oneOf": [{"type": words},
            {"type": "array", "items": {"$ref": "#/$defs/probe/properties/value"}},
            {"type": "object", "additionalProperties": {"$ref": "#/$defs/probe/properties/value"}}]}))
    };
    let all = source(json!(["null", "boolean", "number", "string"])).unwrap();
    assert!(all.contains("Nullable<crate::open::Any>,"), "{all}");
    let some = source(json!("string")).unwrap();
    assert!(some.contains("List(Vec<ProbeValue>)"), "{some}");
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
fn a_type_with_a_secret_prints_no_value() {
    let source = probe(json!({"type": "string", "writeOnly": true})).unwrap();
    assert!(!source.contains("Debug,"), "{source}");
    let quiet = "f.debug_struct(\"Probe\").finish_non_exhaustive()";
    assert!(source.contains(quiet), "{source}");
}

/// serde reads an absent `Option` as null, so a request could leave out what it must send.
#[test]
fn a_request_refuses_an_absent_value_that_can_be_null() {
    let mut files = edited("gateway", |_| {}).unwrap().into_iter();
    let extensions = files
        .find(|(name, _)| name == "extensions_gen.rs")
        .unwrap()
        .1;
    let fields = extensions
        .split_once("#[serde(deny_unknown_fields)]\npub struct StateValue {\n")
        .unwrap()
        .1
        .split_once("\n}")
        .unwrap()
        .0;
    let rule = "#[serde(deserialize_with = \"crate::open::required\")]\n    \
                pub value: Option<crate::open::Any>,";
    assert!(fields.contains(rule), "{fields}");
}

#[test]
fn the_empty_word_has_a_variant() {
    let source = probe(json!({"enum": ["", "a"]})).unwrap();
    assert!(source.contains("Empty => \"\","), "{source}");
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

/// The object `a` allows other keys, so its `note` can be anything. That must not refuse the object.
#[test]
fn a_field_of_another_form_has_no_type_in_an_open_form() {
    let text = json!({"type": "string"});
    let form = |word: &str, name: &str, is_open: bool| {
        json!({"type": "object", "additionalProperties": is_open, "required": ["kind"],
            "properties": {"kind": {"const": word}, name: text}})
    };
    let fields = |is_open| {
        probe(json!({"oneOf": [form("a", "count", is_open), form("b", "note", false)]})).unwrap()
    };
    let closed = "    count: Option<String>,\n    note: Option<String>,\n}";
    let open = "    count: Option<String>,\n    note: Option<serde_json::Value>,\n}";
    assert!(fields(false).contains(closed), "{}", fields(false));
    assert!(fields(true).contains(open), "{}", fields(true));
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

/// The generated file `name` of the contract as it is.
fn generated(name: &str) -> String {
    let mut files = edited("task", |_| {}).unwrap().into_iter();
    files.find(|(file, _)| file == name).unwrap().1
}

#[test]
fn a_node_of_a_view_has_its_type() {
    let node = json!({"$ref": "view.json#/$defs/component"});
    let source = probe(json!({"type": "array", "items": node})).unwrap();
    assert!(
        source.contains("Option<Vec<crate::view::Component>>,"),
        "{source}"
    );
}

/// One struct for the fields of all nodes would be almost empty.
#[test]
fn rust_reads_the_word_of_a_node_before_its_fields() {
    let view = generated("view_gen.rs");
    for part in [
        "#[serde(tag = \"type\")]\npub enum Component {",
        "    Table(Box<ComponentTable>),\n",
        "impl crate::open::Tagged for Component {\n    type Word = ComponentWord;",
        "ComponentWord::Table => crate::open::boxed(fields).map(Self::Table),",
    ] {
        assert!(view.contains(part), "{part}");
    }
    assert!(!view.contains("struct ComponentFields"));
}

/// The table `x-vis-patch-targets` says which fields of a node an operation changes.
#[test]
fn a_node_takes_the_fields_that_the_contract_names() {
    let mut files = edited("view", |view| {
        view["$defs"]["live_op"]["x-vis-patch-targets"]["set"]["code"] = json!(["label"]);
    });
    let files = files.as_mut().unwrap();
    let view = &files
        .iter()
        .find(|(name, _)| name == "view_gen.rs")
        .unwrap()
        .1;
    let code = "impl ComponentCode {\n    fn set(&mut self, op: &LiveOpSet) {\n        \
                crate::open::put_some(&mut self.label, op.label.as_ref());\n    }\n}";
    assert!(view.contains(code));
    assert!(!generated("view_gen.rs").contains(code));
}

/// A client shows `1` and `1.0` in different ways, so a view keeps what its owner sent.
#[test]
fn a_view_keeps_the_kind_of_a_number() {
    let view = generated("view_gen.rs");
    assert!(view.contains("pub values: Vec<crate::open::Number>,"));
    let source = probe(json!({"type": "number"})).unwrap();
    assert!(source.contains("pub value: Option<f64>,"), "{source}");
}

/// A field that only one of two objects has tells them apart.
#[test]
fn two_objects_of_a_union_need_a_mark() {
    let object = |name: &str, field: &str, required: Value| {
        json!({"title": name, "type": "object", "additionalProperties": false,
            "properties": {field: {"type": "string"}, "id": {"type": "string"}},
            "required": required})
    };
    let read = |second: Value| {
        let mut documents = contract();
        let task = documents.file("task");
        task["$defs"]["probe_one"] = object("One", "a", json!(["id"]));
        task["$defs"]["probe_two"] = object("Two", "b", second);
        let row = json!({"anyOf": [{"$ref": "#/$defs/probe_one"}, {"$ref": "#/$defs/probe_two"}]});
        task["$defs"]["probe"] = json!({"type": "object", "properties": {"value": row}});
        let shape = Shape {
            name: "Probe",
            module: "task",
            file: "task",
            pointer: "/$defs/probe",
            derives: &[],
            ids: &[],
        };
        let files = render(&documents, &[shape])?;
        let source = files.into_iter().find(|(name, _)| name == "task_gen.rs");
        Ok::<_, String>(source.unwrap().1)
    };
    let source = read(json!(["id", "b"])).unwrap();
    for part in [
        "    ProbeOne(Box<ProbeOne>),\n    ProbeTwo(Box<ProbeTwo>),",
        "Any::Object(_) if value.get(\"b\").is_some() =>",
    ] {
        assert!(source.contains(part), "{part}\n{source}");
    }
    let error = read(json!(["id"])).unwrap_err();
    assert!(
        error.contains("tells the values of this union apart"),
        "{error}"
    );
}

/// Each operation has an `op`, so only the columns tell the table of the gateway apart.
#[test]
fn the_word_of_a_union_is_no_mark() {
    let view = generated("view_gen.rs");
    let code = "Any::Object(_) if value.get(\"columns\").is_some() => {\n                \
                crate::open::exact(value).map(Self::LiveTable)";
    assert!(view.contains(code));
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
        activity["$defs"]["leaf_row"]["properties"]["summary"] = json!({"type": "integer"});
    });
    assert!(
        error.starts_with("activity.json/$defs/leaf_row: \"summary\""),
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

/// A type would lose the null of one form without a word about it.
#[test]
fn a_null_that_a_union_would_lose_is_refused() {
    let form = |word: &str, note: Value| {
        json!({"type": "object", "additionalProperties": false, "required": ["kind"],
            "properties": {"kind": {"const": word}, "note": note}})
    };
    let text = json!({"type": "string"});
    let text_or_null = json!({"type": ["string", "null"]});
    let mut nullable = form("a", text.clone());
    nullable["type"] = json!(["object", "null"]);
    let mut open = form("b", text.clone());
    open["additionalProperties"] = json!(true);
    open["properties"].as_object_mut().unwrap().remove("note");
    for (rows, at, reason) in [
        (
            json!([nullable, form("b", text.clone())]),
            "/oneOf/0",
            "null is no form",
        ),
        (
            json!([form("a", text_or_null.clone()), form("b", text)]),
            "",
            "only one form of this union allows null",
        ),
        (
            json!([form("a", text_or_null), open]),
            "",
            "\"note\" can be null, but",
        ),
        (
            json!([{"const": "a"}, {"enum": ["b", null]}]),
            "/oneOf/1",
            "null in a part of a union",
        ),
    ] {
        let error = probe(json!({"oneOf": rows})).unwrap_err();
        let place = format!("task.json/$defs/probe/properties/value{at}: {reason}");
        assert!(error.starts_with(&place), "{error}");
    }
}

#[test]
fn each_host_service_has_a_row_and_its_messages() {
    let mut documents = contract();
    let host = documents.file("extension-host");
    let definitions = host["$defs"].as_object().unwrap();
    let messages: BTreeSet<_> = definitions
        .keys()
        .filter_map(|name| name.strip_suffix("_service"))
        .filter(|name| *name != "host")
        .collect();
    let names = host["$defs"]["host_service"]["enum"].as_array().unwrap();
    let names: BTreeSet<_> = names.iter().map(|name| name.as_str().unwrap()).collect();
    let rows = host["x-vis-services"].as_object().unwrap();
    let rows: BTreeSet<_> = rows.keys().map(String::as_str).collect();
    assert_eq!(names, messages);
    assert_eq!(names, rows);
}

/// The declaration of the struct with this name in the generated files.
fn structure(files: &[(String, String)], name: &str) -> String {
    let head = format!("pub struct {name} {{");
    let source = files.iter().find(|(_, source)| source.contains(&head));
    let (_, source) = source.unwrap_or_else(|| panic!("no struct {name}"));
    let at = source.find(&head).unwrap();
    let start = source[..at].rfind("\n\n").unwrap();
    let end = source[at..].find("\n}\n").unwrap();
    source[start..at + end].trim().to_owned()
}

#[test]
fn the_keys_that_have_no_field_are_a_map_of_their_type() {
    let with = |properties: Value, others: Value| {
        edited("task", |task| {
            task["$defs"]["own"] = json!({"type": "object", "properties": properties,
                "additionalProperties": others});
            task["properties"]["own"] = json!({"$ref": "#/$defs/own"});
        })
    };
    let count = json!({"count": {"type": "integer"}});
    let files = with(count.clone(), json!({"type": "string"})).unwrap();
    let own = structure(&files, "Own");
    let others = "#[serde(flatten)]\n    pub others: std::collections::BTreeMap<String, String>,";
    assert!(own.contains(others) && !own.contains("drops them"), "{own}");
    let files = with(count, json!(true)).unwrap();
    assert!(structure(&files, "Own").contains("drops them"));
    let clash = with(
        json!({"others": {"type": "string"}}),
        json!({"type": "string"}),
    );
    assert!(clash.unwrap_err().contains("the map of the other keys"));
}

#[test]
fn a_reference_can_say_what_it_needs() {
    let files = edited("task", |task| {
        task["$defs"]["own"] = json!({"type": "object", "additionalProperties": false,
            "properties": {"path": {"type": "string"}, "line": {"type": "integer"}}});
        task["properties"]["own"] = json!({"$ref": "#/$defs/own", "required": ["path", "line"]});
    });
    let task = files.unwrap();
    let (_, source) = task.iter().find(|(name, _)| name == "task_gen.rs").unwrap();
    assert!(source.contains("Bounds: needs `path`, `line`."), "{source}");
}

#[test]
fn a_reference_takes_a_bound_of_a_field_but_no_type() {
    let with = |field: Value| {
        edited("task", |task| {
            task["$defs"]["own"] = json!({"type": "object", "additionalProperties": false,
                "properties": {"path": {"type": "string"}}});
            task["properties"]["own"] =
                json!({"$ref": "#/$defs/own", "properties": {"path": field}});
        })
    };
    let files = with(json!({"maxLength": 4096})).unwrap();
    assert!(structure(&files, "Task").contains("pub own: Option<Own>,"));
    let error = with(json!({"type": "string"})).unwrap_err();
    assert!(error.contains("fields beside a reference"), "{error}");
}

#[test]
fn a_list_of_whole_numbers_is_a_number_with_a_bound() {
    let source = probe(json!({"enum": [1, 2]})).unwrap();
    assert!(source.contains("Bounds: only 1 or 2.\n"), "{source}");
    assert!(source.contains("pub value: Option<u64>,"), "{source}");
    let mixed = probe(json!({"enum": [1, "two"]})).unwrap_err();
    assert!(mixed.contains("this is not a list of words"), "{mixed}");
}

#[test]
fn a_shape_that_must_refuse_an_unknown_key_does() {
    let documents = contract();
    let files = render(&documents, list::SHAPES).unwrap();
    for (file, pointer) in list::STRICT_SHAPES {
        let place = format!("`{file}.json` `{pointer}`.");
        let source = files.iter().find(|(_, source)| source.contains(&place));
        let (_, source) = source.unwrap_or_else(|| panic!("{place} has no type"));
        let tail = &source[source.find(&place).unwrap()..];
        let attributes = &tail[..tail.find("pub struct").unwrap()];
        assert!(attributes.contains("deny_unknown_fields"), "{place}");
    }
}

#[test]
fn a_declared_type_has_the_empty_value_of_an_absent_field() {
    let with = |default: Value| {
        edited("language-result", |file| {
            file["$defs"]["build_artifact"]["properties"]["size_bytes"]["default"] = default;
        })
    };
    let own = structure(&with(json!(0)).unwrap(), "BuildArtifact");
    assert!(own.contains("#[serde(default)]\n    pub size_bytes: u64,"));
    let refused = with(json!(1)).unwrap_err();
    assert!(
        refused.contains("this is not the empty value of the type"),
        "{refused}"
    );
}

#[test]
fn a_union_leaves_the_keys_of_its_envelope_to_it() {
    let documents = contract();
    let files = render(&documents, list::SHAPES).unwrap();
    for (file, pointer, keys) in list::ENVELOPES {
        let union = documents.value(&model::At::new(file, pointer)).unwrap();
        for form in union["oneOf"].as_array().unwrap() {
            let at = model::At::new(file, form["$ref"].as_str().unwrap().trim_start_matches('#'));
            let form = documents.value(&at).unwrap();
            for key in *keys {
                assert!(
                    form["required"].to_string().contains(key),
                    "{pointer} {key}"
                );
            }
        }
    }
    for (_, pointer, name) in list::FORMS {
        let own = structure(&files, name);
        assert!(!own.contains("pub id:"), "{pointer}: {own}");
    }
}

#[test]
fn a_strict_reader_takes_only_the_one_flag() {
    let file = |name: &str| {
        let files = edited("runtime-protocol", |_| {}).unwrap();
        files.into_iter().find(|(file, _)| file == name).unwrap().1
    };
    assert!(file("worker_gen.rs").contains("pub access_requests: Option<crate::open::True>,"));
    assert!(file("package_tool_gen.rs").contains("pub ok: crate::open::True,"));
    let source = probe(json!({"const": true, "type": "boolean"})).unwrap();
    assert!(source.contains("pub value: Option<bool>,"), "{source}");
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
        ("not", json!({"required": ["nothing"]})),
        ("if", json!({"properties": {"nothing": {"const": 1}}})),
        ("dependentRequired", json!({"turn": ["nothing"]})),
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
fn a_typescript_type_is_never_any() {
    let source = typescript::print(&contract()).unwrap();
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
        (
            json!({"type":"object","additionalProperties":false}),
            "export type Probe = Record<PropertyKey, never>;",
        ),
        // Any JSON beside the fields says nothing new.
        (
            json!({"type":"object","$ref":"#/$defs/turn_start_data","properties":{"id":{"type":"string"}}}),
            "export interface Probe {\n  id?: string;\n}",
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
fn typescript_gives_each_event_its_payload() {
    let documents = contract();
    let source = typescript::print(&documents).unwrap();
    let map = source.split("export interface EventPayloads {").nth(1);
    let map = map.unwrap().split("\n}").next().unwrap();
    for (event, payload) in [
        ("notification", "NotificationPayload"),
        ("'session.deleted'", "SessionDeletedPayload"),
        ("'turn.completed'", "TurnTerminalPayload"),
        ("'view.patch'", "ViewPatchEvent"),
    ] {
        assert!(map.contains(&format!("\n  {event}: {payload};")), "{map}");
    }
    let rows = map.lines().filter(|line| line.ends_with(';')).count();
    assert_eq!(rows, events::rows(&documents).unwrap().len());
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

/// The SDK types of a definition `shape` in a file of its own, `case.json`.
fn sdk_probe(shape: &Value) -> Result<String, String> {
    let text = json!({"type": "string"});
    let part = |word: &str| json!({"type": "object", "required": ["type"], "properties": {"type": {"const": word}}});
    let mut documents = contract();
    documents.file("case")["$defs"] = json!({
        "shape": shape,
        "name": text,
        "agent": {"type": "object", "properties": {
            "id": text,
            "turn_ids": {"type": "array", "items": text},
            "status": {"enum": ["running", "failed"]},
            "usage": {"type": "object", "properties": {"tokens": {"type": "integer"}}},
        }},
        "part": {"oneOf": [part("image"), part("text")]},
    });
    let mut printer = sdk::Printer::new(&documents);
    printer.named(&model::At::new("case", "/$defs/shape"))?;
    Ok(printer.blocks.join("\n"))
}

/// An object with the required field `value`.
fn record(value: &Value) -> Value {
    json!({"type": "object", "required": ["value"], "properties": {"value": value}})
}

#[test]
fn sdk_types_follow_the_schema() {
    let text = json!({"type": "string"});
    for (schema, kind) in [
        (json!({"$ref": "#/$defs/agent/properties/id"}), "str"),
        (
            json!({"$ref": "#/$defs/agent/properties/turn_ids"}),
            "list[str]",
        ),
        (
            json!({"$ref": "#/$defs/agent/properties/status"}),
            r#"Literal["running", "failed"]"#,
        ),
        (
            json!({"$ref": "#/$defs/agent/properties/usage"}),
            "CaseAgentUsage",
        ),
        (json!({"$ref": "#/$defs/name", "maxLength": 9}), "CaseName"),
        (
            json!({"allOf": [{"$ref": "#/$defs/name"}], "maxLength": 9}),
            "CaseName",
        ),
        (
            json!({"allOf": [text, {"enum": ["a", 1]}]}),
            r#"Literal["a"]"#,
        ),
        (
            json!({"allOf": [{"$ref": "#/$defs/part"}, {"properties": {"type": {"enum": ["image"]}}}]}),
            "CasePartImage",
        ),
        (
            json!({"type": "object", "additionalProperties": text}),
            "dict[str, str]",
        ),
        (
            json!({"type": "object", "propertyNames": {"enum": ["a", "b"]},
                "additionalProperties": {"type": ["string", "null"]}}),
            r#"dict[Literal["a", "b"], str | None]"#,
        ),
        // No class has open keys with a type.
        (
            json!({"type": "object", "properties": {"count": {"type": "integer"}},
                "additionalProperties": text}),
            "dict[str, int | str]",
        ),
        (
            json!({"type": "object", "patternProperties": {"^p": text},
                "additionalProperties": false}),
            "dict[str, str]",
        ),
        (json!({"enum": [1, 2]}), "Literal[1, 2]"),
        (json!({"const": 4}), "Literal[4]"),
        (json!({"const": true}), "Literal[True]"),
        (
            json!({"anyOf": [{"const": "a"}, {"type": "null"}, {"enum": ["b", "a"]}]}),
            r#"Literal["a", "b"] | None"#,
        ),
        (
            json!({"not": {"type": "null"}}),
            "str | int | float | bool | list[JSONValue] | dict[str, JSONValue]",
        ),
        (json!({}), "JSONValue"),
        (json!(true), "JSONValue"),
    ] {
        let source = sdk_probe(&record(&schema)).unwrap();
        let field = format!("    value: {kind}\n");
        assert!(source.contains(&field), "{schema}\n{source}");
    }
}

/// The place of a branch says nothing to a reader, and a new branch moves it.
#[test]
fn sdk_types_name_each_branch_of_a_union() {
    let text = json!({"type": "string"});
    let row = |keys: &[&str]| {
        let fields = keys.iter().map(|key| ((*key).to_owned(), text.clone()));
        let fields: serde_json::Map<String, Value> = fields.collect();
        json!({"type": "object", "required": keys, "properties": fields})
    };
    let tagged = |word: &str| json!({"type": "object", "required": ["kind"], "properties": {"kind": {"const": word}}});
    let titled = json!({"title": "all others", "type": "object", "required": ["kind"], "properties": {"kind": text}});
    for (shape, names) in [
        (
            json!({"oneOf": [tagged("set-value"), tagged("clear"), titled]}),
            &["CaseShapeSetValue", "CaseShapeClear", "CaseShapeAllOthers"][..],
        ),
        (
            json!({"oneOf": [row(&["id", "view"]), row(&["id", "patches"])]}),
            &["CaseShapeView", "CaseShapePatches"],
        ),
        (
            record(&json!({"anyOf": [row(&["id"]), {"type": "null"}]})),
            &["CaseShapeValue"],
        ),
        (
            json!({"type": "array", "items": {"oneOf": [tagged("a"), tagged("b")]}}),
            &["CaseShapeItemA", "CaseShapeItemB"],
        ),
    ] {
        let source = sdk_probe(&shape).unwrap();
        for name in names {
            assert!(
                source.contains(&format!("class {name}(TypedDict)")),
                "{source}"
            );
        }
    }
    let error = sdk_probe(&json!({"oneOf": [row(&["id"]), row(&["id"])]})).unwrap_err();
    assert!(error.contains("Give it a `title`"), "{error}");
}

#[test]
fn sdk_objects_have_the_fields_of_each_part() {
    let text = json!({"type": "string"});
    let cases = [
        // Only one branch may match, so each class leaves out the key of the other one.
        (
            json!({"type": "object", "required": ["key"],
                "properties": {"key": text, "run": text, "command": text},
                "oneOf": [{"required": ["run"]}, {"required": ["command"]}]}),
            "class CaseShapeRun(TypedDict):\n    key: str\n    run: str\n\n\
             class CaseShapeCommand(TypedDict):\n    key: str\n    command: str\n\n\
             CaseShape: TypeAlias = CaseShapeRun | CaseShapeCommand\n",
        ),
        (
            json!({"type": "object", "properties": {"value": text}, "allOf": [
                {"$ref": "#/$defs/agent"}, {"required": ["value"]}]}),
            "    usage: NotRequired[CaseShapeUsage]\n    value: str\n",
        ),
        (
            json!({"allOf": [{"$ref": "#/$defs/agent", "required": ["id"]},
                {"properties": {"status": {"const": "failed"}}}]}),
            "class CaseShape(TypedDict):\n    id: str\n    turn_ids: NotRequired[list[str]]\n    \
             status: NotRequired[Literal[\"failed\"]]\n",
        ),
        // A class can name itself, also through a reference into its definition.
        (
            json!({"type": "object", "properties": {"last": {"$ref": "#/$defs/shape/properties/row"},
                "row": {"type": "object", "properties": {
                    "next": {"$ref": "#/$defs/shape/properties/row"}}}}}),
            "class CaseShapeRow(TypedDict):\n    next: NotRequired[CaseShapeRow]\n",
        ),
        // `in` is a keyword. A type with quotes in it stands in the other quotes, as Ruff asks.
        (
            json!({"type": "object", "properties": {"in": text, "of": {"enum": ["a"]}}}),
            "CaseShape = TypedDict(\n    \"CaseShape\",\n    {\n        \"in\": \"NotRequired[str]\",\n        \
             \"of\": 'NotRequired[Literal[\"a\"]]',\n    },\n)\n",
        ),
    ];
    for (shape, part) in cases {
        let source = sdk_probe(&shape).unwrap();
        assert!(source.contains(part), "{shape}\n{source}");
    }
}

#[test]
fn sdk_refuses_a_form_without_a_true_type() {
    let text = json!({"type": "string"});
    let with = |key: &str, rule: Value| {
        let mut schema = record(&text);
        schema[key] = rule;
        schema
    };
    let new = json!({"required": ["new"]});
    for (schema, reason) in [
        (
            json!({"type": "array", "prefixItems": [text]}),
            "this keyword is not supported",
        ),
        (
            json!({"type": "object", "patternProperties": {"a": text}}),
            "give one pattern",
        ),
        (
            json!({"type": "text"}),
            "the type \"text\" is not supported",
        ),
        (json!({"const": {"a": 1}}), "no literal type"),
        (json!({"const": 0.5}), "no literal type"),
        (
            json!({"properties": {"a": text}}),
            "fields or items without a type",
        ),
        (json!({"items": text}), "fields or items without a type"),
        (
            json!({"type": "object", "required": ["a"]}),
            "no schema for the required \"a\"",
        ),
        (
            with("required", json!(["a"])),
            "no schema for the required \"a\"",
        ),
        (
            with("additionalProperties", text.clone()),
            "extra keys with a type beside fields",
        ),
        (with("then", new.clone()), "it adds the field \"new\""),
        (
            with(
                "allOf",
                json!([{"properties": {"b": text}, "if": {}, "then": new}]),
            ),
            "it adds the field \"new\"",
        ),
        (
            json!({"allOf": [text, {"type": "integer"}]}),
            "no value can match",
        ),
        (json!({"type": "string", "enum": [1]}), "no value can match"),
        (
            with(
                "allOf",
                json!([{"$ref": "gateway.json#/$defs/session_team"}]),
            ),
            "no value can match",
        ),
        (
            json!({"type": "array", "items": {"$ref": "#/$defs/shape/properties/value"}}),
            "this reference leads to itself",
        ),
        (
            json!({"type": "object", "allOf": [{"$ref": "#/$defs/shape/properties/value"}]}),
            "this reference leads to itself",
        ),
    ] {
        let error = sdk_probe(&record(&schema)).unwrap_err();
        assert!(
            error.starts_with("case.json/$defs/shape/properties/value"),
            "{schema}: {error}"
        );
        assert!(error.contains(reason), "{schema}: {error}");
    }
    // A definition has the same rules as a field.
    let error = sdk_probe(&with("additionalProperties", text.clone())).unwrap_err();
    assert!(
        error.starts_with("case.json/$defs/shape: extra keys"),
        "{error}"
    );
}

/// The payload of `view.patch` names its fields beside a union of `required`.
#[test]
fn an_sdk_event_has_the_fields_beside_its_union() {
    let source = sdk::print(&contract()).unwrap();
    let (_, class) = source.split_once("class ViewPatchData(").unwrap();
    let (class, _) = class.split_once("\n\n\n").unwrap();
    for field in [
        "is_elided: NotRequired[Literal[True]]",
        "last_seq: NotRequired[int]",
    ] {
        assert!(class.contains(field), "{class}");
    }
}

/// The places where the schema itself allows any JSON, by reason. A new open place fails the test
/// below: give it a schema, or a reason here.
const OPEN: &[(&str, &[&str])] = &[
    (
        "The installed plugin defines its action fields, tool replies and persisted state.",
        &[
            "gateway.json/$defs/plugin_command/properties/action",
            "gateway.json/$defs/plugin_snapshot/properties/result",
            "gateway.json/$defs/plugin_snapshot/properties/state",
        ],
    ),
    (
        "The person, the extension or the model chooses this data.",
        &[
            "content.json/$defs/block/oneOf/6/properties/error",
            "content.json/$defs/block/oneOf/6/properties/input",
            "content.json/$defs/block/oneOf/6/properties/output",
            "extension-host.json/$defs/gateway-request_service/properties/payload/properties/body",
            "extension.json/$defs/parameter/properties/default",
            "gateway.json/$defs/bus_signal/properties/data",
            "gateway.json/$defs/client_call_result/oneOf/0/properties/result",
            "gateway.json/$defs/client_calls/properties/calls/items/properties/args/items",
            "gateway.json/$defs/client_calls/properties/calls/items/properties/kwargs",
            "gateway.json/$defs/decision_question/oneOf/0/properties/instructions",
            "gateway.json/$defs/decision_question/oneOf/1/properties/instructions",
            "gateway.json/$defs/decision_question/oneOf/2/properties/instructions",
            "gateway.json/$defs/decision_request/properties/state",
            "gateway.json/$defs/sdk_state_entries/properties/value",
            "gateway.json/$defs/session_tool_request/properties/args/items",
            "gateway.json/$defs/session_tool_request/properties/kwargs",
            "gateway.json/$defs/sdk_state_entry/properties/value",
            "gateway.json/$defs/sdk_value/properties/value",
            "gateway.json/$defs/sdk_view_close/properties/selection_snapshots",
            "gateway.json/$defs/setting/properties/own_value",
            "gateway.json/$defs/setting_value",
            "gateway.json/$defs/turn_start_data",
            "sdk.json/$defs/operation/properties/defaults",
            "provider.json/$defs/limit_row/properties/subject",
            "runtime-session.json/$defs/error/properties/data",
            "runtime-session.json/$defs/eval_reply/properties/value/properties/value",
            "runtime-session.json/$defs/invoke/properties/args/oneOf/0",
            "runtime-session.json/$defs/invoke/properties/args/oneOf/1/items",
            "runtime-session.json/$defs/invoke/properties/kwargs",
            "runtime-session.json/$defs/session_context/properties/extensions/additionalProperties",
            "toggle.json/$defs/contribution/properties/choices/items",
            "toggle.json/$defs/contribution/properties/default",
            "view.json/$defs/view_state",
        ],
    ),
    (
        "Another standard owns this shape.",
        &[
            "extension.json/$defs/provider_preset/properties/extra_body",
            "extension.json/$defs/tool/properties/result",
            "extension.json/properties/$defs/additionalProperties",
            "gateway.json/$defs/mcp_app_rpc_answer/oneOf/0/properties/result",
            "gateway.json/$defs/openapi_document/properties/components",
            "gateway.json/$defs/openapi_document/properties/info",
            "gateway.json/$defs/openapi_document/properties/paths",
            "gateway.json/$defs/openapi_document/properties/security/items",
            "gateway.json/$defs/openapi_document/properties/servers/items",
            "gateway.json/$defs/openapi_document/properties/tags/items",
            "gateway.json/$defs/turn_request/properties/extra_body",
        ],
    ),
    (
        "The operation defines its answer, and each operation has its own type.",
        &["runtime-session.json/$defs/success_reply/properties/value"],
    ),
    (
        "`view.json` describes this node, and the gateway checks it there.",
        &[
            "gateway.json/$defs/app_envelope/properties/nodes/items",
            "gateway.json/$defs/app_envelope/properties/view",
            "gateway.json/$defs/sdk_input_request/properties/nodes/items",
            "gateway.json/$defs/sdk_view_update/oneOf/0/properties/nodes/items",
            "gateway.json/$defs/sdk_view_update/oneOf/1/properties/ops/items/anyOf/1/properties/node_spec",
        ],
    ),
    (
        "The gateway compiles this expression and refuses an unknown one.",
        &[
            "view.json/$defs/action/oneOf/0/properties/$set/items",
            "view.json/$defs/expr",
        ],
    ),
    (
        "Schema gap: the type of a form default and its checks is in another schema.",
        &[
            "view.json/$defs/component/oneOf/17/properties/default",
            "view.json/$defs/component/oneOf/17/properties/validate/items",
            "view.json/$defs/component/oneOf/32/properties/default",
            "view.json/$defs/component/oneOf/32/properties/validate/items",
            "view.json/$defs/component/oneOf/33/properties/validate/items",
            "view.json/$defs/component/oneOf/34/properties/default",
            "view.json/$defs/component/oneOf/34/properties/validate/items",
            "view.json/$defs/component/oneOf/35/properties/default",
            "view.json/$defs/component/oneOf/35/properties/validate/items",
            "view.json/$defs/component/oneOf/36/properties/default",
            "view.json/$defs/component/oneOf/36/properties/validate/items",
            "view.json/$defs/component/oneOf/37/properties/default",
            "view.json/$defs/component/oneOf/37/properties/validate/items",
            "view.json/$defs/component/oneOf/38/properties/default",
            "view.json/$defs/component/oneOf/38/properties/validate/items",
            "view.json/$defs/component/oneOf/39/properties/default",
            "view.json/$defs/component/oneOf/39/properties/validate/items",
        ],
    ),
];

#[test]
fn each_open_place_in_the_sdk_types_has_a_reason() {
    let documents = contract();
    let mut printer = sdk::Printer::new(&documents);
    printer.file().unwrap();
    let open: BTreeSet<String> = printer.open.iter().map(ToString::to_string).collect();
    let known = OPEN.iter().flat_map(|(_, places)| *places);
    assert_eq!(open, known.map(ToString::to_string).collect());
}

/// Rules between the fields of one object. The type has the true fields, but it also takes a value
/// that breaks the rule. A new rule fails the test below.
const LOOSE: &[(&str, &[&str])] = &[
    ("activity.json/$defs/block/oneOf/14", &["dependentRequired"]),
    (
        "automations.json/$defs/webhook_filter",
        &["minProperties", "maxProperties"],
    ),
    ("config.json/$defs/environmentSource", &["minProperties"]),
    (
        "config.json/$defs/environmentSource/allOf/0",
        &["if", "then"],
    ),
    ("extension.json/$defs/app", &["if", "then"]),
    ("extension.json/$defs/parameter/allOf/0", &["if", "then"]),
    ("extension.json/$defs/setting", &["if", "then"]),
    (
        "extension.json/$defs/setting_callbacks",
        &["dependentRequired"],
    ),
    ("extension.json/allOf/0", &["if", "then"]),
    ("extension.json/allOf/1", &["else", "if", "then"]),
    ("extension.json/allOf/2", &["if", "then"]),
    ("extension.json/allOf/3", &["if", "then"]),
    (
        "gateway.json/$defs/decision_request",
        &["if", "not", "then"],
    ),
    (
        "gateway.json/$defs/decision_request/allOf/0",
        &["if", "then"],
    ),
    (
        "gateway.json/$defs/decision_request/allOf/1",
        &["if", "then"],
    ),
    (
        "gateway.json/$defs/error_response/properties/error/oneOf/1",
        &["not"],
    ),
    (
        "gateway.json/$defs/session_attached",
        &["else", "if", "then"],
    ),
    (
        "gateway.json/$defs/settings_target/allOf/0",
        &["else", "if", "then"],
    ),
    ("gateway.json/$defs/space_message", &["if", "not", "then"]),
    ("gateway.json/$defs/space_share", &["else", "if", "then"]),
    ("gateway.json/$defs/space_share/allOf/0", &["if", "then"]),
    (
        "gateway.json/$defs/space_write",
        &["dependentRequired", "else", "if"],
    ),
    ("gateway.json/$defs/view_outcome", &["else", "if", "then"]),
    (
        "provider.json/$defs/limit_footer_cell",
        &["dependentRequired"],
    ),
    ("provider.json/$defs/reset_credits", &["else", "if", "then"]),
    (
        "runtime-protocol.json/$defs/bind_request",
        &["dependentRequired"],
    ),
    ("runtime-session.json/$defs/invoke", &["if", "then"]),
    ("session-services.json/$defs/shell_input", &["not"]),
    ("shell-result.json/$defs/shell_result", &["else", "if"]),
    ("symbol.json/$defs/parameter/allOf/0", &["if", "then"]),
    ("symbol.json/$defs/parameter/allOf/1", &["if", "then"]),
    ("symbol.json/$defs/type", &["if", "then"]),
    ("symbol.json/$defs/type/allOf/0", &["if", "then"]),
    ("task.json/$defs/cancel", &["else", "if", "then"]),
    ("toggle.json/$defs/contribution/allOf/0", &["if", "then"]),
    ("toggle.json/$defs/contribution/allOf/1", &["if", "then"]),
    ("toggle.json/$defs/contribution/allOf/2", &["if", "then"]),
    ("toggle.json/$defs/contribution/allOf/3", &["if", "then"]),
    (
        "view.json/$defs/component/oneOf/28",
        &["else", "if", "then"],
    ),
    (
        "view.json/$defs/component/oneOf/28/allOf/0",
        &["if", "then"],
    ),
    (
        "view.json/$defs/component/oneOf/28/allOf/1",
        &["if", "then"],
    ),
    (
        "view.json/$defs/component/oneOf/39",
        &["else", "if", "then"],
    ),
    ("view.json/$defs/media", &["else", "if", "then"]),
    ("view.json/$defs/thread_change", &["else", "if", "then"]),
    ("voice.json/$defs/speech_text/allOf/1", &["not"]),
    ("voice.json/$defs/speech_text/allOf/2", &["not"]),
    ("voice.json/$defs/speech_text/allOf/3", &["not"]),
];

#[test]
fn each_rule_that_an_sdk_type_cannot_say_is_known() {
    let documents = contract();
    let mut printer = sdk::Printer::new(&documents);
    printer.file().unwrap();
    let loose = printer.reader.loose.iter();
    let loose: BTreeMap<_, _> = loose
        .map(|(at, rules)| (at.to_string(), rules.as_slice()))
        .collect();
    let known = LOOSE.iter().map(|(at, rules)| ((*at).to_owned(), *rules));
    assert_eq!(loose, known.collect());
}
