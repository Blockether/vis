//! The contract of the session wire as rules that check a frame. A rule knows only the keywords
//! that this wire uses: a schema with another keyword does not load.

use super::wire::sha256;
use serde::{
    Deserialize, Deserializer,
    de::{self, IgnoredAny, MapAccess, Visitor, value::MapAccessDeserializer},
};
use serde_json::Value;
use std::{collections::HashMap, fmt, sync::LazyLock};
use vis_contract::foreign;

type Rules = HashMap<String, Rule>;

static SESSION: LazyLock<Rules> =
    LazyLock::new(|| document(include_bytes!("runtime-session.gen.json.zst")));
static PACKAGE: LazyLock<Rules> =
    LazyLock::new(|| known(include_bytes!("runtime-package.gen.json.zst")));
static RUNTIME: LazyLock<Rules> = LazyLock::new(|| known(include_bytes!("runtime.gen.json.zst")));

fn document<T: for<'de> Deserialize<'de>>(bytes: &'static [u8]) -> HashMap<String, T> {
    #[derive(Deserialize)]
    struct Schema<T> {
        #[serde(rename = "$defs")]
        defs: HashMap<String, T>,
    }
    let bytes = vis_codec::compression::embedded(bytes);
    let schema: Schema<T> = serde_json::from_slice(&bytes).expect("session wire schema");
    schema.defs
}

/// The rules of another document. The session wire refers to a few of them. The others can use
/// more keywords, so they are not here.
fn known(bytes: &'static [u8]) -> Rules {
    let defs = document::<Value>(bytes).into_iter();
    defs.filter_map(|(name, rule)| Some((name, Rule::deserialize(rule).ok()?)))
        .collect()
}

macro_rules! definitions {
    ($($(#[$meta:meta])* $variant:ident = $name:literal,)+) => {
        /// A definition of `runtime-session.json` that the host checks.
        #[derive(Clone, Copy, Debug, Eq, PartialEq)]
        #[cfg_attr(test, derive(Deserialize))]
        pub(crate) enum Definition {
            $($(#[$meta])* #[cfg_attr(test, serde(rename = $name))] $variant,)+
        }

        impl Definition {
            const fn name(self) -> &'static str {
                match self {
                    $($(#[$meta])* Self::$variant => $name,)+
                }
            }
        }

        #[cfg(test)]
        const ALL: &[Definition] = &[$(Definition::$variant,)+];
    };
}

definitions! {
    Ack = "ack",
    CancelReply = "cancel_reply",
    Capture = "capture",
    CaptureReply = "capture_reply",
    Codec = "codec",
    Configure = "configure",
    #[cfg(test)]
    Diagnostics = "diagnostics",
    #[cfg(test)]
    DiagnosticsReply = "diagnostics_reply",
    Error = "error",
    ErrorReply = "error_reply",
    Eval = "eval",
    EvalReply = "eval_reply",
    Features = "features",
    Hello = "hello",
    HelloReply = "hello_reply",
    Id = "id",
    Interrupt = "interrupt",
    Invoke = "invoke",
    InvokeBlobReply = "invoke_blob_reply",
    InvokeCancel = "invoke_cancel",
    Output = "output",
    Restore = "restore",
    #[cfg(test)]
    SessionContext = "session_context",
    Shutdown = "shutdown",
    #[cfg(test)]
    SuccessReply = "success_reply",
}

impl Definition {
    pub(super) fn accepts(self, value: &Value) -> bool {
        let rule = SESSION.get(self.name());
        rule.is_some_and(|rule| rule.accepts(Document::Session, value))
    }
}

/// The largest value of the limit `name`.
pub(super) fn limit(name: &str) -> Option<usize> {
    let limits = SESSION.get("limits")?.checks()?.properties.as_ref()?;
    let maximum = limits.get(name)?.checks()?.maximum?;
    usize::try_from(maximum).ok()
}

/// A document that defines names.
#[derive(Clone, Copy)]
enum Document {
    Session,
    Package,
    Runtime,
}

impl Document {
    fn rules(self) -> &'static Rules {
        match self {
            Self::Session => &SESSION,
            Self::Package => &PACKAGE,
            Self::Runtime => &RUNTIME,
        }
    }
}

/// The definition that a `$ref` names.
#[derive(Deserialize)]
#[serde(try_from = "String")]
struct Reference {
    /// None in a reference to the same document.
    document: Option<Document>,
    name: String,
}

impl TryFrom<String> for Reference {
    type Error = &'static str;

    fn try_from(text: String) -> Result<Self, Self::Error> {
        let unknown = "a reference outside the session wire";
        let (file, name) = text.split_once("#/$defs/").ok_or(unknown)?;
        let document = match file {
            "" => None,
            "runtime-package.json" => Some(Document::Package),
            "runtime.json" => Some(Document::Runtime),
            _ => return Err(unknown),
        };
        let name = name.to_owned();
        Ok(Self { document, name })
    }
}

enum Rule {
    /// `true` accepts each value, `false` none.
    Fixed(bool),
    Checks(Box<Checks>),
}

impl<'de> Deserialize<'de> for Rule {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Read;
        impl<'de> Visitor<'de> for Read {
            type Value = Rule;

            fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
                out.write_str("a rule")
            }
            fn visit_bool<E: de::Error>(self, fixed: bool) -> Result<Rule, E> {
                Ok(Rule::Fixed(fixed))
            }
            fn visit_map<A: MapAccess<'de>>(self, fields: A) -> Result<Rule, A::Error> {
                let checks = Checks::deserialize(MapAccessDeserializer::new(fields))?;
                Ok(Rule::Checks(Box::new(checks)))
            }
        }
        from.deserialize_any(Read)
    }
}

impl Rule {
    fn checks(&self) -> Option<&Checks> {
        match self {
            Self::Fixed(_) => None,
            Self::Checks(checks) => Some(checks),
        }
    }

    fn accepts(&self, home: Document, value: &Value) -> bool {
        match self {
            Self::Fixed(fixed) => *fixed,
            Self::Checks(checks) => checks.accept(home, value),
        }
    }
}

/// The keywords of a rule. A keyword for text, a number, a list or an object refuses a value of
/// another type.
#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields, rename_all = "camelCase")]
struct Checks {
    #[serde(rename = "description")]
    _description: IgnoredAny,
    #[serde(rename = "$ref")]
    reference: Option<Reference>,
    #[serde(rename = "type")]
    kind: Option<Kind>,
    #[serde(rename = "const", deserialize_with = "foreign::given")]
    fixed: Option<Value>,
    #[serde(rename = "enum")]
    choices: Option<Vec<Value>>,
    one_of: Option<Vec<Rule>>,
    not: Option<Rule>,

    minimum: Option<u64>,
    maximum: Option<u64>,

    min_length: Option<usize>,
    max_length: Option<usize>,
    #[serde(rename = "x-vis-max-bytes")]
    max_bytes: Option<usize>,
    pattern: Option<Pattern>,

    items: Option<Rule>,
    min_items: Option<usize>,
    max_items: Option<usize>,
    unique_items: Option<bool>,

    properties: Option<Rules>,
    pattern_properties: Option<PatternProperties>,
    additional_properties: Option<Rule>,
    property_names: Option<Names>,
    max_properties: Option<usize>,
    required: Option<Vec<String>>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct PatternProperties {
    #[serde(rename = "^p[1-9][0-9]*$")]
    shells: Rule,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Names {
    pattern: Pattern,
}

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Kind {
    String,
    Integer,
    Object,
    Array,
    Boolean,
}

impl Kind {
    fn is_of(self, value: &Value) -> bool {
        match self {
            Self::String => value.is_string(),
            Self::Integer => value.is_u64(),
            Self::Object => value.is_object(),
            Self::Array => value.is_array(),
            Self::Boolean => value.is_boolean(),
        }
    }
}

#[derive(Clone, Copy, Deserialize)]
enum Pattern {
    #[serde(rename = r"\S")]
    NotBlank,
    #[serde(rename = r"^(?:/|[A-Za-z]:[\\/]|\\\\)")]
    AbsolutePath,
    #[serde(rename = r"^[0-9a-f]{64}$(?![\s\S])")]
    Sha256,
    #[serde(rename = "^[a-z][a-z0-9-]{0,39}$")]
    RuntimeId,
    #[serde(rename = r"[\r\n\u2028\u2029]")]
    LineEnd,
    #[serde(rename = "^p[1-9][0-9]*$")]
    ShellId,
}

impl Pattern {
    fn is_in(self, text: &str) -> bool {
        match self {
            Self::NotBlank => !text.trim().is_empty(),
            Self::AbsolutePath => {
                text.starts_with('/')
                    || text.starts_with(r"\\")
                    || matches!(text.as_bytes(), [drive, b':', b'/' | b'\\', ..] if drive.is_ascii_alphabetic())
            }
            Self::Sha256 => sha256(text),
            Self::RuntimeId => {
                let is_part = |b: u8| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-';
                text.len() <= 40
                    && text.starts_with(|c: char| c.is_ascii_lowercase())
                    && text.bytes().all(is_part)
            }
            Self::LineEnd => text.contains(['\r', '\n', '\u{2028}', '\u{2029}']),
            Self::ShellId => shell_id(text),
        }
    }
}

/// Whether the rule has no such keyword, or the keyword accepts.
fn holds<T>(keyword: Option<&T>, accepts: impl FnOnce(&T) -> bool) -> bool {
    keyword.is_none_or(accepts)
}

impl Checks {
    fn accept(&self, home: Document, value: &Value) -> bool {
        holds(self.kind.as_ref(), |kind| kind.is_of(value))
            && self.accept_number(value)
            && self.accept_text(value)
            && self.accept_list(home, value)
            && self.accept_object(home, value)
            && holds(self.fixed.as_ref(), |fixed| fixed == value)
            && holds(self.choices.as_ref(), |all| all.contains(value))
            && holds(self.reference.as_ref(), |to| {
                let document = to.document.unwrap_or(home);
                let rule = document.rules().get(&to.name);
                rule.is_some_and(|rule| rule.accepts(document, value))
            })
            && holds(self.one_of.as_ref(), |all| {
                all.iter().filter(|rule| rule.accepts(home, value)).count() == 1
            })
            && holds(self.not.as_ref(), |rule| !rule.accepts(home, value))
    }

    fn accept_number(&self, value: &Value) -> bool {
        let number = value.as_u64();
        holds(self.minimum.as_ref(), |least| {
            number.is_some_and(|n| n >= *least)
        }) && holds(self.maximum.as_ref(), |most| {
            number.is_some_and(|n| n <= *most)
        })
    }

    fn accept_text(&self, value: &Value) -> bool {
        let Some(text) = value.as_str() else {
            return self.max_bytes.is_none()
                && self.min_length.is_none()
                && self.max_length.is_none()
                && self.pattern.is_none();
        };
        holds(self.max_bytes.as_ref(), |most| text.len() <= *most)
            && holds(self.min_length.as_ref(), |least| {
                text.chars().count() >= *least
            })
            && holds(self.max_length.as_ref(), |most| {
                text.chars().count() <= *most
            })
            && holds(self.pattern.as_ref(), |pattern| pattern.is_in(text))
    }

    fn accept_list(&self, home: Document, value: &Value) -> bool {
        let Some(all) = value.as_array() else {
            return self.min_items.is_none()
                && self.max_items.is_none()
                && self.items.is_none()
                && self.unique_items.is_none();
        };
        let is_new = |(at, item): (usize, &Value)| all.iter().take(at).all(|other| other != item);
        holds(self.min_items.as_ref(), |least| all.len() >= *least)
            && holds(self.max_items.as_ref(), |most| all.len() <= *most)
            && holds(self.items.as_ref(), |rule| {
                all.iter().all(|item| rule.accepts(home, item))
            })
            && holds(self.unique_items.as_ref(), |unique| {
                !unique || all.iter().enumerate().all(is_new)
            })
    }

    fn accept_object(&self, home: Document, value: &Value) -> bool {
        let Some(fields) = value.as_object() else {
            return self.max_properties.is_none()
                && self.required.is_none()
                && self.properties.is_none()
                && self.property_names.is_none();
        };
        holds(self.max_properties.as_ref(), |most| fields.len() <= *most)
            && holds(self.required.as_ref(), |names| {
                names.iter().all(|name| fields.contains_key(name))
            })
            && fields.iter().all(|(name, item)| {
                holds(self.property_names.as_ref(), |names| {
                    names.pattern.is_in(name)
                }) && self.accept_field(home, name, item)
            })
    }

    fn accept_field(&self, home: Document, name: &str, item: &Value) -> bool {
        let declared = self.properties.as_ref().and_then(|all| all.get(name));
        if declared.is_some_and(|rule| !rule.accepts(home, item)) {
            return false;
        }
        let patterns = self.pattern_properties.as_ref();
        if let Some(PatternProperties { shells }) = patterns.filter(|_| shell_id(name)) {
            return shells.accepts(home, item);
        }
        declared.is_some()
            || holds(self.additional_properties.as_ref(), |rule| {
                rule.accepts(home, item)
            })
    }
}

fn shell_id(name: &str) -> bool {
    matches!(name.as_bytes(), [b'p', b'1'..=b'9', rest @ ..] if rest.iter().all(u8::is_ascii_digit))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Follow each reference of `rule` and count them.
    fn references(rule: &Rule, home: Document) -> usize {
        let Rule::Checks(checks) = rule else {
            return 0;
        };
        let own = checks.reference.as_ref().map_or(0, |to| {
            let document = to.document.unwrap_or(home);
            let rule = document.rules().get(&to.name);
            let rule = rule.unwrap_or_else(|| panic!("{} is not defined", to.name));
            // The rules of the session are rows of their own.
            let is_outside = !matches!(document, Document::Session);
            1 + if is_outside {
                references(rule, document)
            } else {
                0
            }
        });
        let shells = checks.pattern_properties.iter().map(|all| &all.shells);
        let parts = checks.properties.iter().flat_map(HashMap::values);
        let parts = parts
            .chain(shells)
            .chain(checks.one_of.iter().flatten())
            .chain(&checks.not)
            .chain(&checks.items)
            .chain(&checks.additional_properties);
        own + parts.map(|rule| references(rule, home)).sum::<usize>()
    }

    #[test]
    fn each_definition_and_each_reference_has_a_rule() {
        for definition in ALL {
            assert!(SESSION.contains_key(definition.name()), "{definition:?}");
        }
        let rules = SESSION.values();
        let found: usize = rules.map(|rule| references(rule, Document::Session)).sum();
        assert!(found > 50, "{found}");
    }

    #[test]
    fn a_rule_with_another_keyword_does_not_load() {
        for (rule, loads) in [
            (r#"{"type":"string","maxLength":4}"#, true),
            (r#"{"type":"string","format":"date"}"#, false),
            (r#"{"pattern":"^a$"}"#, false),
            (r##"{"$ref":"other.json#/$defs/id"}"##, false),
        ] {
            assert_eq!(serde_json::from_str::<Rule>(rule).is_ok(), loads, "{rule}");
        }
    }
}
