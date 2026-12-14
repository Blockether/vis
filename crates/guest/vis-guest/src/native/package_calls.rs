//! Map package service payloads to the existing host tool dispatcher.

use crate::runtime::{
    Object,
    services::{FILES, SESSION_GREP},
};
use serde_json::{Value, json};

pub use crate::runtime::services::{SESSION_ASK_FORM, file_bindings};

/// The facts of the session first, then the target or the pattern.
fn discovery(name: &str, payload: &mut Object) -> Vec<Value> {
    let keys: &[&str] = if name == "doc" {
        &["facts", "target", "live"]
    } else {
        &["facts", "pattern"]
    };
    keys.iter()
        .map(|key| payload.remove(*key).unwrap_or_default())
        .collect()
}

pub fn arguments(
    service: &str,
    mut payload: Object,
) -> Option<(Option<&'static str>, Vec<Value>, Option<Object>)> {
    if service == SESSION_GREP {
        // The search handler reads the spec map as its one argument.
        return Some((Some("grep"), vec![Value::Object(payload)], None));
    }
    let Some((_, name, required, optional)) = FILES.iter().find(|row| row.0 == service) else {
        return Some((None, vec![], Some(payload)));
    };
    if required.iter().any(|key| !payload.contains_key(*key))
        || payload
            .keys()
            .any(|key| !required.contains(&key.as_str()) && !optional.contains(&key.as_str()))
    {
        return None;
    }
    let take = |payload: &mut Object, key| payload.remove(key).unwrap_or_default();
    let (args, kwargs) = match *name {
        "ls" => (
            vec![take(&mut payload, "paths")],
            payload
                .remove("options")
                .and_then(|v| v.as_object().cloned()),
        ),
        "show" => (vec![take(&mut payload, "path")], Some(payload)),
        "doc" | "apropos" => (discovery(name, &mut payload), None),
        "edit" => (
            vec![
                take(&mut payload, "path"),
                take(&mut payload, "old"),
                take(&mut payload, "new"),
            ],
            Some(payload),
        ),
        "__vis_attach_page__" => {
            let source = take(&mut payload, "source");
            let mut input = match source {
                Value::String(path) => Object::from_iter([("path".into(), json!(path))]),
                Value::Object(input) => input
                    .into_iter()
                    .filter(|(k, _)| matches!(k.as_str(), "base64" | "filename" | "app"))
                    .collect(),
                _ => Object::new(),
            };
            input.insert("options".into(), take(&mut payload, "options"));
            (vec![Value::Object(input)], None)
        }
        "list_attachments" => (vec![take(&mut payload, "filename")], None),
        "__vis_get_attachment__" | "__vis_read_attachment__" | "__vis_reinspect_attachment__" => (
            vec![
                take(&mut payload, "target"),
                take(&mut payload, "version"),
                json!(true),
            ],
            None,
        ),
        _ => (vec![take(&mut payload, "request")], None),
    };
    Some((Some(*name), args, kwargs))
}

pub fn result(name: Option<&str>, value: Value) -> Option<Value> {
    match name {
        Some("__vis_attach_page__") => {
            let decoded: Value = serde_json::from_str(value.as_str()?).ok()?;
            match decoded.get("error") {
                Some(error) => Some(json!({"__vis_file_error__":error})),
                None => Some(decoded),
            }
        }
        Some(
            "__vis_get_attachment__" | "__vis_read_attachment__" | "__vis_reinspect_attachment__",
        ) if value.is_object() => Some(
            json!({"__vis_file_error__":{"kind": value["version_error"], "message": value["message"]}}),
        ),
        Some("__vis_get_attachment__") => serde_json::from_str(value.as_str()?).ok(),
        _ => Some(value),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn edit_passes_verbose_for_single_and_batch_changes() {
        for mut input in [
            json!({"path":"x","old":"a","new":"b"}),
            json!({"path":"x","old":[["a","b"]]}),
        ] {
            input["verbose"] = json!(true);
            let (_, _, options) =
                arguments("session.edit", input.as_object().unwrap().clone()).unwrap();
            assert_eq!(options.unwrap().get("verbose"), Some(&json!(true)));
        }
    }

    #[test]
    fn attachment_calls_use_the_session_file_port_contract() {
        let source = json!({"source":{"base64":"eA==","filename":"a","ignored":1}, "options":{}});
        let (door, args, _) =
            arguments("session.attach", source.as_object().unwrap().clone()).unwrap();
        assert_eq!(door, Some("__vis_attach_page__"));
        assert_eq!(
            args,
            vec![json!({"base64":"eA==","filename":"a","options":{}})]
        );
        assert_eq!(
            result(door, json!(r#"{"id":"test"}"#)),
            Some(json!({"id":"test"}))
        );
        assert_eq!(
            result(door, json!(r#"{"error":{"kind":"TypeError"}}"#)),
            Some(json!({"__vis_file_error__":{"kind":"TypeError"}}))
        );
        let options =
            Object::from_iter([("target".into(), json!("a")), ("version".into(), json!(-1))]);
        let (door, args, _) = arguments("session.read_attachment", options).unwrap();
        assert_eq!(door, Some("__vis_read_attachment__"));
        assert_eq!(args, vec![json!("a"), json!(-1), json!(true)]);
        assert_eq!(result(door, json!("eA==")), Some(json!("eA==")));
    }

    #[test]
    fn grep_is_a_bound_session_service_with_its_spec_as_one_argument() {
        let grep = file_bindings()
            .into_iter()
            .find(|b| b.tool == "session.grep")
            .expect("A session binds the file search");
        assert_eq!(grep.contract["parameters"][0]["kind"], "var_keyword");
        let spec = json!({"query":["fn main"],"paths":["src"],"is_literal":true});
        let (door, args, kwargs) =
            arguments("session.grep", spec.as_object().unwrap().clone()).unwrap();
        assert_eq!(door, Some("grep"));
        assert_eq!(args, vec![spec]);
        assert_eq!(kwargs, None);
    }

    #[test]
    fn show_attachment_is_a_bound_session_file_service() {
        assert!(
            file_bindings()
                .iter()
                .any(|b| b.tool == "session.show_attachment")
        );
        let options = Object::from_iter([("target".into(), json!("a.png"))]);
        let (door, args, _) = arguments("session.show_attachment", options).unwrap();
        assert_eq!(door, Some("__vis_reinspect_attachment__"));
        assert_eq!(args, vec![json!("a.png"), Value::Null, json!(true)]);
        assert_eq!(
            result(door, json!({"version_error":"ValueError","message":"bad"})),
            Some(json!({"__vis_file_error__":{"kind":"ValueError","message":"bad"}}))
        );
        let row = json!(["id", "a.png", "image/png", 3]);
        assert_eq!(result(door, row.clone()), Some(row));
    }
}
