//! What a session can reach: the facts that its runtime sends to `doc` and `apropos`.

use super::arguments::text;
use crate::runtime::Object;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use vis_contract::foreign;

/// Read the page of one name, or the list of all names.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Doc {
    #[serde(deserialize_with = "foreign::object")]
    pub facts: Facts,
    #[serde(deserialize_with = "text")]
    pub target: String,
    #[serde(deserialize_with = "foreign::object")]
    pub live: Live,
}

/// Find names by a regular expression.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Apropos {
    #[serde(deserialize_with = "foreign::object")]
    pub facts: Facts,
    #[serde(deserialize_with = "text")]
    pub pattern: String,
}

/// What the runtime knows of its session. Only the runtime has its names, the docs, signatures
/// and kinds of its tools, and the gists of its own `def`s.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Facts {
    #[serde(deserialize_with = "foreign::words")]
    pub names: Vec<String>,
    #[serde(deserialize_with = "foreign::object")]
    pub docs: Texts,
    #[serde(deserialize_with = "foreign::object")]
    pub kinds: Texts,
    #[serde(deserialize_with = "foreign::object")]
    pub calls: Texts,
    /// The arguments of a tool. They follow its name.
    #[serde(deserialize_with = "foreign::object")]
    pub sigs: Texts,
    /// The helpers that the session defined itself.
    #[serde(deserialize_with = "foreign::object")]
    pub def_docs: Texts,
    #[serde(deserialize_with = "foreign::object")]
    pub def_calls: Texts,
}

/// Empty for a value of another type.
#[derive(Clone, Debug, Default, Deserialize)]
struct Text(#[serde(deserialize_with = "text")] String);

/// One text for each name.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(transparent)]
pub struct Texts(BTreeMap<String, Text>);

impl Texts {
    /// None when the name has no text, or an empty one.
    pub fn get(&self, name: &str) -> Option<&str> {
        let text = self.0.get(name).map(|text| text.0.as_str());
        text.filter(|text| !text.is_empty())
    }

    pub fn has(&self, name: &str) -> bool {
        self.0.contains_key(name)
    }

    pub fn names(&self) -> impl Iterator<Item = &str> {
        self.0.keys().map(String::as_str)
    }

    pub fn set(&mut self, name: String, text: String) {
        self.0.insert(name, Text(text));
    }
}

/// What the runtime found at the name itself.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Live {
    #[serde(deserialize_with = "text")]
    pub doc: String,
    #[serde(deserialize_with = "text")]
    pub signature: String,
}

impl Doc {
    pub(super) fn read(arguments: Object) -> Self {
        foreign::view(arguments)
    }
}

impl Apropos {
    pub(super) fn read(arguments: Object) -> Self {
        foreign::view(arguments)
    }
}

/// One tool, guide or skill that `apropos` finds.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub struct Hit {
    pub name: String,
    pub kind: String,
    pub body: String,
}
