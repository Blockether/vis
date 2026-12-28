//! A Shell process: the request that starts it and the result of each call. `vis-gen` writes
//! the result from `contract/schema`.
//!
//! The request is written by hand: it refuses unknown keys and null flags, which the generated
//! types let through. HTTP clients, extension workers and the Rust SDK send this one shape.

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

include!("shell_gen.rs");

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
    /// Start from the gateway base environment; `false` starts empty.
    #[serde(default = "yes", skip_serializing_if = "is_true")]
    pub inherit_env: bool,
    /// Start the process in a new session.
    #[serde(default, skip_serializing_if = "is_false")]
    pub start_new_session: bool,
    /// Steps the jail applies before the command starts.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub launch_ops: Vec<LaunchOp>,
}

/// Write to the stdin of a Shell process: `POST /v1/sessions/:sid/shell/:shell-id/input`.
#[derive(Clone, Debug, Deserialize, PartialEq, Eq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ShellInput {
    pub text: String,
    /// Append a newline, except when a pipe closes with empty text.
    #[serde(default = "yes")]
    pub is_enter: bool,
    /// Close the pipe after the text. A terminal ignores it.
    #[serde(default)]
    pub is_last: bool,
}

/// The most launch steps of one start.
pub const MAX_LAUNCH_OPS: usize = 16;

/// One declarative step before exec, applied by the launcher.
#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq, Serialize)]
#[serde(tag = "op", rename_all = "snake_case", deny_unknown_fields)]
pub enum LaunchOp {
    Setpgid {},
    Umask {
        value: u32,
    },
    /// Raise niceness by 1 to 19.
    Nice {
        value: i32,
    },
    /// `None` means unlimited.
    Setrlimit {
        resource: Rlimit,
        // The reader makes the key required.
        #[serde(deserialize_with = "Option::deserialize")]
        soft: Option<u64>,
        #[serde(deserialize_with = "Option::deserialize")]
        hard: Option<u64>,
    },
    ResetSignal {
        signal: i32,
    },
}

/// A resource that `setrlimit` limits.
#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Rlimit {
    As,
    Core,
    Cpu,
    Data,
    Fsize,
    Memlock,
    Nofile,
    Nproc,
    Stack,
}

impl LaunchOp {
    /// The bounds that serde cannot state.
    #[must_use]
    pub const fn is_valid(&self) -> bool {
        match *self {
            Self::Setpgid {} => true,
            Self::Umask { value } => value <= 0o777,
            Self::Nice { value } => 1 <= value && value <= 19,
            Self::Setrlimit { soft, hard, .. } => match (soft, hard) {
                (Some(soft), Some(hard)) => soft <= hard,
                (None, Some(_)) => false,
                (_, None) => true,
            },
            Self::ResetSignal { signal } => 1 <= signal && signal <= 128,
        }
    }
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

#[expect(
    clippy::trivially_copy_pass_by_ref,
    reason = "serde skip_serializing_if passes a reference"
)]
const fn is_true(value: &bool) -> bool {
    *value
}

const fn yes() -> bool {
    true
}

impl ShellStart {
    #[must_use]
    pub fn new(command: impl Into<String>) -> Self {
        Self {
            command: command.into(),
            inherit_env: true,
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
            && self.launch_ops.len() <= MAX_LAUNCH_OPS
            && self.launch_ops.iter().all(LaunchOp::is_valid)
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
            inherit_env: false,
            start_new_session: true,
            launch_ops: vec![LaunchOp::Setpgid {}],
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
    fn input_has_the_contract_keys_and_defaults() {
        let schema: Value =
            serde_json::from_str(include_str!("../../../../contract/schema/gateway.json")).unwrap();
        let input = &schema["$defs"]["sdk_shell_input"];
        let short: ShellInput = serde_json::from_value(json!({"text":"y"})).unwrap();
        assert!(short.is_enter && !short.is_last);
        let sent = json!(short);
        let keys = |value: &Value| {
            let mut keys: Vec<_> = value.as_object().unwrap().keys().cloned().collect();
            keys.sort_unstable();
            keys
        };
        assert_eq!(keys(&sent), keys(&input["properties"]));
        for wrong in [
            json!({"text":"y","is_enter":null}),
            json!({"text":"y","data":"z"}),
            json!({"is_last":true}),
        ] {
            assert!(serde_json::from_value::<ShellInput>(wrong).is_err());
        }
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
        assert!(ok.inherit_env);
        let ops = parse(
            json!({"command":"true","inherit_env":false,"start_new_session":true,
            "launch_ops":[{"op":"setpgid"},{"op":"umask","value":18},{"op":"nice","value":19},
            {"op":"setrlimit","resource":"nofile","soft":64,"hard":null},
            {"op":"reset_signal","signal":15}]}),
        )
        .unwrap();
        assert!(!ops.inherit_env && ops.start_new_session);
        assert_eq!(ops.launch_ops.len(), 5);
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
            json!({"command":"true","inherit_env":null}),
            json!({"command":"true","start_new_session":"yes"}),
            json!({"command":"true","pass_fds":[3]}),
            json!({"command":"true","launch_ops":[{"op":"fork"}]}),
            json!({"command":"true","launch_ops":[{"op":"setpgid","value":1}]}),
            json!({"command":"true","launch_ops":[{"op":"umask","value":512}]}),
            json!({"command":"true","launch_ops":[{"op":"nice","value":0}]}),
            json!({"command":"true","launch_ops":[{"op":"nice","value":20}]}),
            json!({"command":"true","launch_ops":[{"op":"reset_signal","signal":0}]}),
            json!({"command":"true","launch_ops":[{"op":"reset_signal","signal":129}]}),
            json!({"command":"true","launch_ops":[{"op":"setrlimit","resource":"cpu","soft":2,"hard":1}]}),
            json!({"command":"true","launch_ops":[{"op":"setrlimit","resource":"cpu","soft":null,"hard":1}]}),
            json!({"command":"true","launch_ops":[{"op":"setrlimit","resource":"cpu","soft":1}]}),
            json!({"command":"true","launch_ops":[{"op":"setrlimit","resource":"rss","soft":1,"hard":1}]}),
            json!({"command":"true","launch_ops":vec![json!({"op":"setpgid"}); 17]}),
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
