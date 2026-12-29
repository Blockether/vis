//! What a service answers. A runtime reads it as JSON; the host reads the type.

use super::{
    attachments::{SessionFile, ShownFile},
    discovery::Hit,
    shell::ShellAnswer,
};
use serde::Serialize;

#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum Answer {
    /// A text to show, or base64 bytes.
    Text(String),
    Paths(Vec<String>),
    Edited(Printed<String>),
    Found(Displayed<Vec<Hit>>),
    Attached(Printed<SessionFile>),
    Files(Vec<SessionFile>),
    File(SessionFile),
    Shown(ShownFile),
    Shell(ShellAnswer),
}

/// The `print_envelope` of the contract: the runtime prints the text, then gives the value.
#[derive(Clone, Debug, Serialize)]
pub struct Printed<T> {
    #[serde(rename = "__vis_print__")]
    pub text: Option<String>,
    pub value: T,
}

impl<T> Printed<T> {
    /// The value of a call that prints nothing.
    pub const fn silent(value: T) -> Self {
        Self { text: None, value }
    }
}

/// The `display_envelope` of the contract: a person reads the text, a program the value.
#[derive(Clone, Debug, Serialize)]
pub struct Displayed<T> {
    #[serde(rename = "__vis_display__")]
    pub text: String,
    pub value: T,
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_testkit::assert_schema;

    #[test]
    fn an_envelope_has_the_shape_of_the_contract() {
        let hit = Hit {
            name: "a".into(),
            kind: "tool".into(),
            body: String::new(),
        };
        let found = Displayed {
            text: "tool a".into(),
            value: vec![hit],
        };
        assert_schema("runtime", "display_envelope", &serde_json::json!(found));
        let edited = serde_json::json!(Printed::silent("a | 2 +-"));
        assert_schema("runtime", "print_envelope", &edited);
        assert!(edited["__vis_print__"].is_null(), "{edited}");
    }
}
