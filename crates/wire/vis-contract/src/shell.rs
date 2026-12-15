//! The body of a request that starts a Shell process.
//!
//! HTTP clients, extension workers and the Rust SDK send this one shape.

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// Start a Shell process: `POST /v1/sessions/:sid/shell`.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each bool is one key of the sdk_shell_request wire contract"
)]
pub struct ShellStart {
    /// Shell text to run; `args` follow it as separate words.
    pub command: String,
    /// Shell id to reuse; absent picks a new one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    /// Variables to set; `None` removes one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub env: Option<BTreeMap<String, Option<String>>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub stdin: Option<Stdin>,
    /// Run on a terminal (a PTY or ConPTY).
    #[serde(default, skip_serializing_if = "is_false")]
    pub is_tty: bool,
    /// Keep stdin open after the first bytes, for `input` calls.
    #[serde(default, skip_serializing_if = "is_false")]
    pub is_stdin_open: bool,
    /// Run in the session jail.
    #[serde(default, skip_serializing_if = "is_false")]
    pub is_jailed: bool,
    /// Words after the command, as `"$@"` in Bash. They are not quoted again.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub args: Vec<String>,
    /// Extra writable paths, for a jailed process.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub allow_read_write: Vec<String>,
    /// Seconds before the process is stopped.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub timeout: Option<f64>,
}

/// First bytes for stdin: text, or `{"base64": text}`.
#[derive(Clone, Debug, Deserialize, PartialEq, Eq, Serialize)]
#[serde(untagged)]
pub enum Stdin {
    Text(String),
    Base64(Base64),
}

#[derive(Clone, Debug, Deserialize, PartialEq, Eq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Base64 {
    pub base64: String,
}

#[expect(
    clippy::trivially_copy_pass_by_ref,
    reason = "serde skip_serializing_if passes a reference"
)]
const fn is_false(value: &bool) -> bool {
    !*value
}

impl ShellStart {
    #[must_use]
    pub fn new(command: impl Into<String>) -> Self {
        Self {
            command: command.into(),
            ..Self::default()
        }
    }

    /// The rules that serde cannot state. The old stdin modes `tty` and `null` are refused.
    #[must_use]
    pub fn is_valid(&self) -> bool {
        !self.command.is_empty()
            && self.id.as_deref() != Some("")
            && !matches!(&self.stdin, Some(Stdin::Text(text)) if text == "tty" || text == "null")
            && self.timeout.is_none_or(|t| t.is_finite() && t > 0.0)
            && self.allow_read_write.iter().all(|path| !path.is_empty())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    fn parse(body: Value) -> Option<ShellStart> {
        serde_json::from_value::<ShellStart>(body)
            .ok()
            .filter(ShellStart::is_valid)
    }

    #[test]
    fn fields_are_the_contract_keys() {
        let schema: Value =
            serde_json::from_str(include_str!("../../../../contract/schema/gateway.json")).unwrap();
        let request = &schema["$defs"]["sdk_shell_request"];
        let mut keys: Vec<&str> = request["properties"]
            .as_object()
            .unwrap()
            .keys()
            .map(String::as_str)
            .collect();
        keys.sort_unstable();
        let full = ShellStart {
            command: "c".into(),
            id: Some("i".into()),
            cwd: Some("d".into()),
            env: Some(BTreeMap::new()),
            stdin: Some(Stdin::Text("s".into())),
            is_tty: true,
            is_stdin_open: true,
            is_jailed: true,
            args: vec!["a".into()],
            allow_read_write: vec!["/w".into()],
            timeout: Some(1.0),
        };
        let value = serde_json::to_value(full).unwrap();
        let mut fields: Vec<&str> = value
            .as_object()
            .unwrap()
            .keys()
            .map(String::as_str)
            .collect();
        fields.sort_unstable();
        assert_eq!(fields, keys);
        assert_eq!(request["required"], json!(["command"]));
    }

    #[test]
    fn accepts_what_clients_send_and_refuses_the_rest() {
        let ok = parse(
            json!({"command":"node","args":["a b"],"env":{"A":"1","B":null},
            "stdin":{"base64":"aGk="},"cwd":null,"id":"repl","timeout":2,"is_jailed":true}),
        )
        .unwrap();
        assert_eq!(
            ok.stdin,
            Some(Stdin::Base64(Base64 {
                base64: "aGk=".into()
            }))
        );
        assert_eq!(ok.timeout, Some(2.0));
        assert_eq!(
            parse(json!({"command":"true","stdin":null})),
            Some(ShellStart::new("true"))
        );
        for bad in [
            json!({}),
            json!({"command":""}),
            json!({"command":"true","extra":1}),
            json!({"command":"true","is_jailed":"yes"}),
            json!({"command":"true","is_jailed":null}),
            json!({"command":"true","id":""}),
            json!({"command":"true","cwd":1}),
            json!({"command":"true","stdin":"tty"}),
            json!({"command":"true","stdin":"null"}),
            json!({"command":"true","stdin":{"base64":"x","more":1}}),
            json!({"command":"true","args":[1]}),
            json!({"command":"true","args":null}),
            json!({"command":"true","timeout":0}),
            json!({"command":"true","timeout":-1}),
            json!({"command":"true","env":{"A":1}}),
            json!({"command":"true","allow_read_write":[""]}),
        ] {
            assert!(parse(bad.clone()).is_none(), "{bad}");
        }
    }

    #[test]
    fn serializes_only_what_was_set() {
        let mut start = ShellStart::new("true");
        start.is_jailed = true;
        assert_eq!(
            serde_json::to_value(start).unwrap(),
            json!({"command":"true","is_jailed":true})
        );
    }
}
