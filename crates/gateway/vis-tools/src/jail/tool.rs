//! One call of a package tool in the jail.

use crate::worker::host::{CommandPaths, Package, PackageEnvironment, PackageToolCommand};
use serde::Deserialize;
use serde_json::{Map, Value};
use std::{fmt, io, process::ExitStatus, time::Instant};
use vis_policy::Profile;

/// One call of the package tool that the host validated. The tool reads one JSON
/// request line and writes one JSON reply. The deadline covers I/O and exit.
pub struct PackageTool<'a> {
    pub package: &'a Package,
    pub command: PackageToolCommand,
    pub paths: CommandPaths<'a>,
    pub request: &'a Map<String, Value>,
    pub profile: Profile,
    pub environment: &'a PackageEnvironment,
    pub deadline: Instant,
    pub output_limit: usize,
}

impl fmt::Debug for PackageTool<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("PackageTool")
            .field("command", &self.command)
            .finish_non_exhaustive()
    }
}

/// The keys of a package tool reply that say how the operation ended.
#[derive(Default, Deserialize)]
struct Reply {
    ok: Option<bool>,
    #[serde(default)]
    error: Value,
}

#[derive(Deserialize)]
struct Refusal {
    message: String,
}

/// Read a JSON object. A derived reader alone also takes a list as the fields in
/// their order.
fn object<'de, T: Deserialize<'de>>(value: &'de Value) -> Option<T> {
    value
        .is_object()
        .then(|| T::deserialize(value).ok())
        .flatten()
}

/// Read the reply of a package tool that ended. A refusal gives its own text as the error.
pub fn read_reply(bytes: &[u8], status: ExitStatus) -> io::Result<Value> {
    let reply: Value = serde_json::from_slice(bytes).map_err(io::Error::other)?;
    let Reply { ok, error } = object(&reply).unwrap_or_default();
    let refusal = match ok {
        Some(true) if status.success() => return Ok(reply),
        Some(true) => "Make the package tool exit with status zero on success.".into(),
        Some(false) => object(&error)
            .map(|Refusal { message }| message)
            .filter(|message| !message.trim().is_empty())
            .unwrap_or_else(|| {
                "The package tool refused the operation. Check its error reply.".into()
            }),
        None => "Set ok to true or false in the package tool reply.".into(),
    };
    Err(io::Error::other(refusal))
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_testkit::load_fixture;

    #[test]
    fn a_refusal_of_the_contract_gives_its_message() {
        let samples = load_fixture("runtime-protocol");
        let samples = samples["valid"].as_object().unwrap().values();
        let mut refusals = 0;
        for sample in samples.filter(|sample| sample["definition"] == "package_error") {
            let value = &sample["value"];
            let refusal = read_reply(value.to_string().as_bytes(), ExitStatus::default());
            assert_eq!(value["error"]["message"], refusal.unwrap_err().to_string());
            refusals += 1;
        }
        assert!(refusals > 0);
    }

    #[test]
    fn a_package_tool_reply_gives_its_answer_or_its_refusal() {
        let read = |reply: &str| read_reply(reply.as_bytes(), ExitStatus::default());
        assert_eq!(read(r#"{"ok":true,"id":7}"#).unwrap()["id"], 7);
        let refused = "The package tool refused the operation. Check its error reply.";
        for (reply, text) in [
            (
                r#"{"ok":false,"error":{"message":"No network."}}"#,
                "No network.",
            ),
            (r#"{"ok":false,"error":{"message":" "}}"#, refused),
            (r#"{"ok":false,"error":"broken"}"#, refused),
            (r#"{"ok":false}"#, refused),
            (
                r#"{"ok":"yes"}"#,
                "Set ok to true or false in the package tool reply.",
            ),
            ("{}", "Set ok to true or false in the package tool reply."),
            // A derived reader takes a list as the fields in their order.
            (
                "[true,[]]",
                "Set ok to true or false in the package tool reply.",
            ),
            (r#"{"ok":false,"error":["No network."]}"#, refused),
        ] {
            assert_eq!(read(reply).unwrap_err().to_string(), text, "{reply}");
        }
    }
}
