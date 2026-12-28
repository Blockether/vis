//! What an extension worker answers to the gateway: `contract/schema/runtime-protocol.json`.
//!
//! These types are written by hand: they refuse unknown keys, which the generated types let
//! through.

use crate::open::Object;
use serde::{Deserialize, Serialize};

pub const PROTOCOL_VERSION: u8 = 1;
/// The worker takes the arguments of a call as its own.
pub const CALL_OWNED_INPUT: &str = "call_owned_input";
/// The worker names the call that each host call belongs to.
pub const CALL_OWNED_BUS: &str = "call_owned_bus";

/// The answer to `hello`.
#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Capabilities {
    pub protocol_version: u8,
    pub capabilities: Vec<String>,
}

impl Capabilities {
    #[must_use]
    pub fn supports(&self, capability: &str) -> bool {
        self.capabilities.iter().any(|name| name == capability)
    }
}

/// The answer to `bind`: the targets that the worker can run.
#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Bound {
    pub bound: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub grants: Option<Vec<Object>>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    #[test]
    fn fields_are_the_contract_keys() {
        let schema: Value = serde_json::from_str(include_str!(
            "../../../../contract/schema/runtime-protocol.json"
        ))
        .unwrap();
        let hello = json!(Capabilities {
            protocol_version: PROTOCOL_VERSION,
            capabilities: vec![CALL_OWNED_INPUT.into()],
        });
        let bound = json!(Bound {
            bound: vec!["read".into()],
            grants: Some(Vec::new()),
        });
        for (name, sent) in [("hello_result", hello), ("bind_result", bound)] {
            let fields = &schema["$defs"][name]["properties"];
            let keys = |value: &Value| {
                let mut keys: Vec<_> = value.as_object().unwrap().keys().cloned().collect();
                keys.sort_unstable();
                keys
            };
            assert_eq!(keys(&sent), keys(fields), "{name}");
        }
        assert_eq!(
            schema["$defs"]["hello_result"]["properties"]["protocol_version"]["const"],
            json!(PROTOCOL_VERSION)
        );
    }
}
