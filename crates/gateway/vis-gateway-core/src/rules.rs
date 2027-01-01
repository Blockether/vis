//! The rules of the contract for values from outside, read once into types, and the check of a
//! value against them.

use serde::{
    Deserialize, Deserializer,
    de::{Error, MapAccess, Visitor, value::MapAccessDeserializer},
};
use serde_json::Value;
use std::{
    collections::HashMap,
    fmt::{self, Display, Formatter},
    iter,
    sync::OnceLock,
};
use vis_schema::Pattern;

/// A value that the contract names.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Shape {
    AccountAdd,
    ActivityPresentation,
    AgentAnswer,
    AgentCancel,
    AgentQuestion,
    AgentRecordRequest,
    AgentReport,
    AgentSpawn,
    AgentTasks,
    Anchor,
    AutomationInput,
    AutomationPatch,
    SessionToolRequest,
    ClientCallResult,
    ClientExtensions,
    Component,
    CouncilGetRequest,
    CouncilPageRequest,
    CouncilPublish,
    CouncilSpaceRequest,
    CouncilThreadsRequest,
    CouncilWake,
    CouncilWatch,
    CreditReset,
    EventPublish,
    InputView,
    LiveOp,
    LiveView,
    NotificationRequest,
    OperatorAction,
    SecretWrite,
    SpeechText,
    Submission,
    VisualizationState,
    VoiceStart,
}

impl Shape {
    const fn name(self) -> &'static str {
        match self {
            Self::AccountAdd => "gateway/provider_account_add",
            Self::ActivityPresentation => "activity/presentation",
            Self::AgentAnswer => "agents/answer",
            Self::AgentCancel => "agents/cancel",
            Self::AgentQuestion => "agents/ask",
            Self::AgentRecordRequest => "agents/record_request",
            Self::AgentReport => "agents/result",
            Self::AgentSpawn => "agents/spawn",
            Self::AgentTasks => "agents/run",
            Self::Anchor => "view/anchor",
            Self::AutomationInput => "automations/automation_input",
            Self::AutomationPatch => "automations/automation_patch",
            Self::SessionToolRequest => "gateway/session_tool_request",
            Self::ClientCallResult => "gateway/client_call_result",
            Self::ClientExtensions => "gateway/client_extensions",
            Self::Component => "view/component",
            Self::CouncilGetRequest => "council/get_request",
            Self::CouncilPageRequest => "council/page_request",
            Self::CouncilPublish => "council/publish",
            Self::CouncilSpaceRequest => "council/space_request",
            Self::CouncilThreadsRequest => "council/threads_request",
            Self::CouncilWake => "council/wake",
            Self::CouncilWatch => "gateway/council_watch_request",
            Self::CreditReset => "gateway/provider_reset",
            Self::EventPublish => "gateway/sdk_event_request",
            Self::InputView => "view/input_view",
            Self::LiveOp => "view/live_op",
            Self::LiveView => "view/live_view",
            Self::NotificationRequest => "gateway/sdk_notification_request",
            Self::OperatorAction => "view/operator_action",
            Self::SecretWrite => "gateway/secret_set_request",
            Self::SpeechText => "gateway/speech_request",
            Self::Submission => "view/submission",
            Self::VisualizationState => "gateway/visualization_state",
            Self::VoiceStart => "voice/start",
        }
    }

    fn rule(self) -> &'static Rule {
        rules().named.get(self.name()).unwrap_or(&NONE)
    }

    pub(crate) fn form(self) -> Option<&'static Form> {
        self.rule().form()
    }

    /// True when `value` keeps the rules of the contract.
    pub(crate) fn fits(self, value: &Value) -> bool {
        fits(self.rule(), value)
    }

    /// The first bound that a value breaks, when its type reads it already. A type reads null
    /// where a field can be absent.
    pub(crate) fn bound(self, value: &Value) -> Option<Fault> {
        let mut faults = faults(self.rule(), value).into_iter();
        faults.find(|fault| fault.keyword != "type")
    }

    /// The first rule that `value` breaks.
    pub(crate) fn fault(self, value: &Value) -> Option<Fault> {
        faults(self.rule(), value).into_iter().next()
    }
}

/// The rule of a name that the contract does not know: no value fits.
static NONE: Rule = Rule::All(false);

/// One broken rule: the path in the value, the keyword and the words for its message.
pub(crate) struct Fault {
    pub(crate) path: String,
    pub(crate) keyword: &'static str,
    pub(crate) values: Vec<(&'static str, String)>,
}

impl Fault {
    /// The keyword and its message, in the words of the contract.
    pub(crate) fn message(&self) -> (&'static str, String) {
        let messages = &rules().messages;
        let (rule, template) = if self.keyword == "blank" {
            ("pattern", &messages.blank)
        } else {
            let template = messages.keywords.get(self.keyword);
            (self.keyword, template.unwrap_or(&messages.default))
        };
        let values = self.values.iter().map(|(key, value)| match *key {
            "property" => (*key, messages.clip(value)),
            _ => (*key, value.as_str()),
        });
        let mut values: Vec<_> = values.collect();
        values.push(("rule", rule));
        (rule, render(template, &values))
    }
}

/// `template` with a value for each `{key}`.
pub(crate) fn render(template: &str, values: &[(&str, &str)]) -> String {
    let mut out = String::new();
    let mut rest = template;
    while let Some((before, tail)) = rest.split_once('{') {
        out.push_str(before);
        match tail.split_once('}') {
            Some((key, after)) if key.bytes().all(|b| b.is_ascii_lowercase() || b == b'_') => {
                let value = values.iter().find(|(name, _)| *name == key);
                out.push_str(value.map_or("", |(_, value)| value));
                rest = after;
            }
            _ => {
                out.push('{');
                rest = tail;
            }
        }
    }
    out + rest
}

#[derive(Deserialize)]
pub(crate) struct Rules {
    #[serde(rename = "$messages")]
    pub(crate) messages: Messages,
    #[serde(flatten)]
    named: HashMap<String, Rule>,
}

/// The message table of the contract, `x-vis-error-messages` in `common.json`.
#[derive(Deserialize)]
pub(crate) struct Messages {
    pub(crate) most_shown: usize,
    pub(crate) most_name_chars: usize,
    pub(crate) line: String,
    pub(crate) node: String,
    pub(crate) more: String,
    pub(crate) blank: String,
    pub(crate) default: String,
    pub(crate) keywords: HashMap<String, String>,
}

impl Messages {
    /// The start of a name that a person wrote.
    pub(crate) fn clip<'a>(&self, name: &'a str) -> &'a str {
        let end = name.char_indices().nth(self.most_name_chars);
        end.and_then(|(at, _)| name.get(..at)).unwrap_or(name)
    }
}

#[expect(
    clippy::expect_used,
    reason = "the contract rules are embedded at build time"
)]
pub(crate) fn rules() -> &'static Rules {
    static RULES: OnceLock<Rules> = OnceLock::new();
    RULES.get_or_init(|| {
        let bytes =
            vis_codec::compression::decompress(include_bytes!("rules.gen.json.zst"), 128 * 1024)
                .expect("compressed contract rules");
        serde_json::from_slice(&bytes).expect("generated contract rules")
    })
}

/// For each operation: the types of the nodes that it changes, and their keys.
#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
pub(crate) struct Targets {
    pub(crate) set: HashMap<String, Vec<String>>,
    pub(crate) set_value: HashMap<String, Vec<String>>,
    pub(crate) append: HashMap<String, Vec<String>>,
    pub(crate) remove: HashMap<String, Vec<String>>,
    pub(crate) clear: HashMap<String, Vec<String>>,
    pub(crate) replace: HashMap<String, Vec<String>>,
}

/// One rule of the contract.
pub(crate) enum Rule {
    /// Each value fits, or none.
    All(bool),
    Of(Box<Form>),
}

/// The keywords that the contract uses. A new one needs its own check here.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase", deny_unknown_fields)]
pub(crate) struct Form {
    /// The rule that decides instead of this one.
    #[serde(rename = "$ref")]
    target: Option<Target>,
    #[serde(rename = "type", deserialize_with = "one_or_more")]
    types: Vec<Type>,
    #[serde(rename = "const")]
    pub(crate) constant: Option<Box<Value>>,
    #[serde(rename = "enum")]
    allowed: Vec<Value>,
    pub(crate) one_of: Choices,
    all_of: Vec<Rule>,
    not: Option<Rule>,
    #[serde(rename = "if")]
    condition: Option<Rule>,
    then: Option<Rule>,
    #[serde(rename = "else")]
    otherwise: Option<Rule>,
    properties: Fields,
    additional_properties: Option<Rule>,
    required: Vec<String>,
    dependent_required: HashMap<String, Vec<String>>,
    min_properties: Option<usize>,
    max_properties: Option<usize>,
    items: Option<Rule>,
    min_items: Option<usize>,
    max_items: Option<usize>,
    unique_items: bool,
    /// The most lines in the texts of all items together.
    #[serde(rename = "x-vis-max-lines")]
    max_lines: Option<usize>,
    /// The most characters in one of these lines.
    #[serde(rename = "x-vis-max-line-length")]
    max_line_length: Option<usize>,
    min_length: Option<usize>,
    max_length: Option<usize>,
    #[serde(deserialize_with = "pattern")]
    pattern: Option<Pattern>,
    format: Option<Format>,
    minimum: Option<f64>,
    exclusive_minimum: Option<f64>,
    maximum: Option<f64>,
    pub(crate) default: Option<Box<Value>>,
    #[serde(rename = "x-vis-fill")]
    pub(crate) fill: Option<Fill>,
    #[serde(rename = "x-vis-patch-targets")]
    pub(crate) targets: Option<Box<Targets>>,
}

/// Where a key that is left out gets its value.
#[derive(Deserialize)]
#[serde(untagged)]
pub(crate) enum Fill {
    /// `true`: from the default of its rule.
    Default(bool),
    /// From another key of the same item.
    Key(String),
}

#[derive(Deserialize)]
#[serde(untagged)]
enum OneOrMore<T> {
    One(T),
    More(Vec<T>),
}

fn one_or_more<'de, D: Deserializer<'de>>(from: D) -> Result<Vec<Type>, D::Error> {
    Ok(match OneOrMore::deserialize(from)? {
        OneOrMore::One(one) => vec![one],
        OneOrMore::More(more) => more,
    })
}

fn pattern<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Pattern>, D::Error> {
    let text = String::deserialize(from)?;
    Ok(Some(Pattern::new(&text)))
}

/// A form of a text that the gateway checks.
#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Format {
    /// An HTTP address with a host.
    Uri,
    Uuid,
}

impl Format {
    fn is_of(self, text: &str) -> bool {
        match self {
            Self::Uuid => vis_codec::id::is_uuid(text),
            Self::Uri => {
                let rest = text.strip_prefix("https://");
                let rest = rest.or_else(|| text.strip_prefix("http://"));
                let host = rest.and_then(|rest| rest.split(['/', '?', '#']).next());
                host.is_some_and(|host| !host.is_empty())
                    && !text.contains(|c: char| c.is_whitespace() || c.is_control())
            }
        }
    }

    const fn name(self) -> &'static str {
        match self {
            Self::Uri => "HTTP address",
            Self::Uuid => "UUID",
        }
    }
}

/// A JSON Schema type.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "lowercase")]
enum Type {
    Null,
    Boolean,
    Integer,
    Number,
    String,
    Array,
    Object,
}

impl Type {
    fn of(value: &Value) -> Self {
        match value {
            Value::Null => Self::Null,
            Value::Bool(_) => Self::Boolean,
            Value::Number(n) if n.is_i64() || n.is_u64() => Self::Integer,
            Value::Number(_) => Self::Number,
            Value::String(_) => Self::String,
            Value::Array(_) => Self::Array,
            Value::Object(_) => Self::Object,
        }
    }

    const fn name(self) -> &'static str {
        match self {
            Self::Null => "null",
            Self::Boolean => "boolean",
            Self::Integer => "integer",
            Self::Number => "number",
            Self::String => "string",
            Self::Array => "array",
            Self::Object => "object",
        }
    }

    fn takes(self, found: Self) -> bool {
        self == found || self == Self::Number && found == Self::Integer
    }
}

/// The JSON Schema type of `value`.
pub fn json_type(value: &Value) -> &'static str {
    Type::of(value).name()
}

enum Target {
    /// Text with more than spaces.
    NotBlank,
    /// A named rule, or the rule of one of its fields.
    Named {
        name: String,
        field: Option<String>,
        rule: OnceLock<&'static Rule>,
    },
}

impl<'de> Deserialize<'de> for Target {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let path = String::deserialize(from)?;
        if path == "common/non_blank_string" {
            return Ok(Self::NotBlank);
        }
        let field = path.match_indices('/').nth(1);
        let (name, field) = match field.and_then(|(at, _)| path.split_at_checked(at)) {
            Some((name, field)) => (name, field.strip_prefix('/')),
            None => (path.as_str(), None),
        };
        Ok(Self::Named {
            name: name.to_owned(),
            field: field.map(str::to_owned),
            rule: OnceLock::new(),
        })
    }
}

/// The rules of the fields of an object, in the order of the contract.
#[derive(Default)]
pub(crate) struct Fields(Vec<(Box<str>, Rule)>);

impl Fields {
    pub(crate) fn get(&self, key: &str) -> Option<&Rule> {
        let field = self.0.iter().find(|(name, _)| **name == *key);
        field.map(|(_, rule)| rule)
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = (&str, &Rule)> {
        self.0.iter().map(|(name, rule)| (&**name, rule))
    }

    /// True when each field of `given` has a rule here and keeps it. It says nothing about the
    /// fields that are not there.
    pub(crate) fn fit(&'static self, given: &serde_json::Map<String, Value>) -> bool {
        let is_ok =
            |(key, value): (&String, &Value)| self.get(key).is_some_and(|rule| fits(rule, value));
        given.iter().all(is_ok)
    }
}

impl<'de> Deserialize<'de> for Fields {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Read;
        impl<'de> Visitor<'de> for Read {
            type Value = Fields;
            fn expecting(&self, out: &mut Formatter<'_>) -> fmt::Result {
                out.write_str("the rules of fields")
            }
            fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Fields, A::Error> {
                let fields = iter::from_fn(|| map.next_entry().transpose());
                fields.collect::<Result<_, _>>().map(Fields)
            }
        }
        from.deserialize_map(Read)
    }
}

/// The rules of which exactly one must hold.
#[derive(Default, Deserialize)]
#[serde(from = "Vec<Rule>")]
pub(crate) struct Choices {
    rules: Vec<Rule>,
    /// The place of the choice for each `type`, when each choice has its own one.
    types: HashMap<String, usize>,
}

impl From<Vec<Rule>> for Choices {
    fn from(rules: Vec<Rule>) -> Self {
        let own = |rule: &Rule| {
            let fixed = rule.form()?.properties.get("type")?.form()?;
            fixed.constant.as_ref()?.as_str().map(str::to_owned)
        };
        let places = rules.iter().enumerate();
        let types = places.map(|(at, rule)| Some((own(rule)?, at)));
        let types: HashMap<_, _> = types.collect::<Option<_>>().unwrap_or_default();
        let is_distinct = types.len() == rules.len();
        Self {
            types: if is_distinct { types } else { HashMap::new() },
            rules,
        }
    }
}

impl Choices {
    pub(crate) fn of_type(&self, kind: &str) -> Option<&Rule> {
        self.rules.get(*self.types.get(kind)?)
    }

    /// The choices that `value` can match. The others fail at its `type`.
    fn for_value(&self, value: &Value) -> &[Rule] {
        let kind = value.get("type").and_then(Value::as_str);
        match kind.filter(|_| !self.types.is_empty()) {
            Some(kind) => self.of_type(kind).map_or(&[], std::slice::from_ref),
            None => &self.rules,
        }
    }
}

impl<'de> Deserialize<'de> for Rule {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Read;
        impl<'de> Visitor<'de> for Read {
            type Value = Rule;
            fn expecting(&self, out: &mut Formatter<'_>) -> fmt::Result {
                out.write_str("a rule")
            }
            fn visit_bool<E: Error>(self, all: bool) -> Result<Rule, E> {
                Ok(Rule::All(all))
            }
            fn visit_map<A: MapAccess<'de>>(self, map: A) -> Result<Rule, A::Error> {
                Form::deserialize(MapAccessDeserializer::new(map)).map(|form| Rule::Of(form.into()))
            }
        }
        from.deserialize_any(Read)
    }
}

impl Rule {
    pub(crate) fn form(&self) -> Option<&Form> {
        match self {
            Self::All(_) => None,
            Self::Of(form) => Some(form),
        }
    }

    /// The form after the references.
    fn settled(&'static self) -> Option<&'static Form> {
        let mut form = self.form()?;
        while let Some(next) = form.target.as_ref().and_then(Target::rule) {
            form = next.form()?;
        }
        Some(form)
    }

    pub(crate) fn default(&self) -> Option<&Value> {
        self.form()?.default.as_deref()
    }

    /// True when a list may have `count` items.
    pub(crate) fn holds(&'static self, count: usize) -> bool {
        self.settled().is_some_and(|form| {
            form.min_items.is_none_or(|least| count >= least)
                && form.max_items.is_none_or(|most| count <= most)
        })
    }

    /// True when a list may have `item` in it.
    pub(crate) fn item_fits(&'static self, item: &Value) -> bool {
        let rule = self.settled().and_then(|form| form.items.as_ref());
        rule.is_none_or(|rule| fits(rule, item))
    }

    /// The named form of the items of a list.
    pub(crate) fn item_form(&'static self) -> Option<&'static Form> {
        let item = self.form()?.items.as_ref()?.form()?;
        item.target.as_ref()?.rule()?.form()
    }
}

impl Form {
    pub(crate) const fn fields(&self) -> &Fields {
        &self.properties
    }

    pub(crate) fn required(&self) -> impl Iterator<Item = &str> {
        self.required.iter().map(String::as_str)
    }
}

impl Target {
    /// The named rule. No value fits a name without one.
    fn rule(&'static self) -> Option<&'static Rule> {
        let Self::Named { name, field, rule } = self else {
            return None;
        };
        Some(rule.get_or_init(|| {
            let named = rules().named.get(name);
            let of_field = |field: &String| named?.form()?.properties.get(field);
            field.as_ref().map_or(named, of_field).unwrap_or(&NONE)
        }))
    }
}

/// The place of a value in the checked one.
#[derive(Clone, Copy)]
enum At<'a> {
    Root,
    Key(&'a Self, &'a str),
    Item(&'a Self, usize),
}

impl Display for At<'_> {
    fn fmt(&self, out: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Root => Ok(()),
            Self::Key(parent, key) => {
                write!(
                    out,
                    "{parent}/{}",
                    key.replace('~', "~0").replace('/', "~1")
                )
            }
            Self::Item(parent, at) => write!(out, "{parent}/{at}"),
        }
    }
}

/// A test stops at the first broken rule.
struct Broken;
type Checked = Result<(), Broken>;

/// A check of one value: a test, or a list of all broken rules.
struct Check {
    faults: Option<Vec<Fault>>,
}

fn fits(rule: &'static Rule, value: &Value) -> bool {
    let mut test = Check { faults: None };
    test.rule(rule, value, At::Root).is_ok()
}

/// The rules that `value` breaks.
pub(crate) fn faults(rule: &'static Rule, value: &Value) -> Vec<Fault> {
    let faults = Some(Vec::new());
    let mut check = Check { faults };
    match check.rule(rule, value, At::Root) {
        Ok(()) | Err(Broken) => check.faults.unwrap_or_default(),
    }
}

// One count per thread: each test counts only its own calls.
#[cfg(test)]
thread_local! {
    pub(crate) static CALLS: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

impl Check {
    fn broken(
        &mut self,
        at: At<'_>,
        keyword: &'static str,
        values: impl FnOnce() -> Vec<(&'static str, String)>,
    ) -> Checked {
        let faults = self.faults.as_mut().ok_or(Broken)?;
        faults.push(Fault {
            path: at.to_string(),
            keyword,
            values: values(),
        });
        Ok(())
    }

    fn rule(&mut self, rule: &'static Rule, value: &Value, at: At<'_>) -> Checked {
        #[cfg(test)]
        CALLS.with(|calls| calls.set(calls.get() + 1));
        let form = match rule {
            Rule::All(true) => return Ok(()),
            Rule::All(false) => return self.broken(at, "false", Vec::new),
            Rule::Of(form) => form,
        };
        if let Some(target) = &form.target {
            match target.rule() {
                Some(rule) => self.rule(rule, value, at)?,
                None => self.not_blank(value, at)?,
            }
            let text = value.as_str();
            return text.map_or(Ok(()), |text| self.text(form, text, at));
        }
        self.one_of(&form.one_of, value, at)?;
        self.words(form, value, at)?;
        let found = Type::of(value);
        if !form.types.is_empty() && !form.types.iter().any(|kind| kind.takes(found)) {
            return self.wrong_type(&form.types, found, at);
        }
        match value {
            Value::Object(fields) => self.object(form, fields, at)?,
            Value::Array(items) => self.array(form, items, at)?,
            Value::String(text) => self.text(form, text, at)?,
            Value::Number(number) => self.number(form, number, at)?,
            Value::Null | Value::Bool(_) => {}
        }
        self.conditions(form, value, at)
    }

    fn wrong_type(&mut self, types: &[Type], found: Type, at: At<'_>) -> Checked {
        self.broken(at, "type", || {
            let types: Vec<_> = types.iter().map(|kind| kind.name()).collect();
            vec![
                ("expected", types.join(" or ")),
                ("actual", found.name().to_owned()),
            ]
        })
    }

    fn not_blank(&mut self, value: &Value, at: At<'_>) -> Checked {
        match value.as_str() {
            None => self.wrong_type(&[Type::String], Type::of(value), at),
            Some(text) if text.trim_matches(|c| c <= ' ').is_empty() => {
                self.broken(at, "blank", Vec::new)
            }
            Some(_) => Ok(()),
        }
    }

    /// A failed `oneOf` gives the faults of the one form whose
    /// discriminator `const` holds, or one line without the faults of its forms.
    fn one_of(&mut self, choices: &'static Choices, value: &Value, at: At<'_>) -> Checked {
        let fit = choices.for_value(value).iter();
        let fit = fit.filter(|rule| fits(rule, value)).take(2).count();
        if choices.rules.is_empty() || fit == 1 {
            return Ok(());
        }
        let found = Type::of(value);
        let is_meant = |rule: &&'static Rule| {
            let form = rule.settled();
            let mut types = form.iter().flat_map(|form| &form.types).peekable();
            if types.peek().is_some() && !types.any(|kind| kind.takes(found)) {
                return false;
            }
            let mut fields = form.into_iter().flat_map(|form| form.properties.iter());
            fields.all(|(key, field)| {
                let fixed = field.form().and_then(|form| form.constant.as_deref());
                fixed.is_none_or(|fixed| value.get(key).is_none_or(|value| value == fixed))
            })
        };
        let mut meant = choices.rules.iter().filter(is_meant);
        match (meant.next(), meant.next()) {
            (Some(rule), None) if self.faults.is_some() => self.rule(rule, value, at),
            _ => self.broken(at, "oneOf", Vec::new),
        }
    }

    /// The `const` and `enum` rules.
    fn words(&mut self, form: &Form, value: &Value, at: At<'_>) -> Checked {
        if let Some(fixed) = form.constant.as_deref().filter(|fixed| *fixed != value) {
            self.broken(at, "const", || vec![("allowed", shown(fixed))])?;
        }
        if form.allowed.is_empty() || form.allowed.contains(value) {
            return Ok(());
        }
        self.broken(at, "enum", || {
            let allowed: Vec<_> = form.allowed.iter().map(shown).collect();
            vec![("allowed", allowed.join(", "))]
        })
    }

    fn least(
        &mut self,
        keyword: &'static str,
        limit: Option<usize>,
        count: usize,
        at: At<'_>,
    ) -> Checked {
        let limit = limit.filter(|limit| count < *limit);
        limit.map_or(Ok(()), |limit| {
            self.broken(at, keyword, || sizes(limit, count))
        })
    }

    fn most(
        &mut self,
        keyword: &'static str,
        limit: Option<usize>,
        count: usize,
        at: At<'_>,
    ) -> Checked {
        let limit = limit.filter(|limit| count > *limit);
        limit.map_or(Ok(()), |limit| {
            self.broken(at, keyword, || sizes(limit, count))
        })
    }

    fn object(
        &mut self,
        form: &'static Form,
        fields: &serde_json::Map<String, Value>,
        at: At<'_>,
    ) -> Checked {
        self.least("minProperties", form.min_properties, fields.len(), at)?;
        self.most("maxProperties", form.max_properties, fields.len(), at)?;
        for key in form.required().filter(|key| !fields.contains_key(*key)) {
            self.broken(at, "required", || vec![("property", key.to_owned())])?;
        }
        for (key, needed) in &form.dependent_required {
            let mut needed = needed.iter().filter(|_| fields.contains_key(key));
            if let Some(key) = needed.find(|key| !fields.contains_key(*key)) {
                self.broken(at, "dependentRequired", || vec![("property", key.clone())])?;
            }
        }
        for (key, value) in fields {
            if let Some(rule) = form.properties.get(key) {
                self.rule(rule, value, At::Key(&at, key))?;
                continue;
            }
            match &form.additional_properties {
                Some(Rule::All(false)) => {
                    let property = || vec![("property", key.clone())];
                    self.broken(at, "additionalProperties", property)?;
                }
                Some(rule) => self.rule(rule, value, At::Key(&at, key))?,
                None => {}
            }
        }
        Ok(())
    }

    fn array(&mut self, form: &'static Form, items: &[Value], at: At<'_>) -> Checked {
        self.least("minItems", form.min_items, items.len(), at)?;
        self.most("maxItems", form.max_items, items.len(), at)?;
        if let Some(rule) = &form.items {
            for (place, item) in items.iter().enumerate() {
                self.rule(rule, item, At::Item(&at, place))?;
            }
        }
        self.lines(form, items, at)?;
        let mut rows = items.iter().enumerate();
        let is_twice = |(place, item)| items.iter().take(place).any(|seen| seen == item);
        if form.unique_items && rows.any(is_twice) {
            return self.broken(at, "uniqueItems", Vec::new);
        }
        Ok(())
    }

    /// The lines in the texts of all items together.
    fn lines(&mut self, form: &Form, items: &[Value], at: At<'_>) -> Checked {
        if form.max_lines.is_none() && form.max_line_length.is_none() {
            return Ok(());
        }
        let texts = items.iter().filter_map(|item| item.get("text")?.as_str());
        let lines = texts.flat_map(|text| text.split('\n'));
        // One line past the limit is enough for the answer.
        let read = form
            .max_lines
            .map_or(usize::MAX, |most| most.saturating_add(1));
        let lengths = lines.take(read).map(|line| line.chars().count());
        let (count, longest) = lengths.fold((0_usize, 0), |(count, longest), length| {
            (count.saturating_add(1), length.max(longest))
        });
        self.most("x-vis-max-lines", form.max_lines, count, at)?;
        self.most("x-vis-max-line-length", form.max_line_length, longest, at)
    }

    fn text(&mut self, form: &Form, text: &str, at: At<'_>) -> Checked {
        if let Some(pattern) = &form.pattern
            && !pattern.is_in(text)
        {
            self.broken(at, "pattern", Vec::new)?;
        }
        if let Some(format) = form.format.filter(|format| !format.is_of(text)) {
            self.broken(at, "format", || vec![("limit", format.name().to_owned())])?;
        }
        if form.min_length.is_none() && form.max_length.is_none() {
            return Ok(());
        }
        let count = text.chars().count();
        self.least("minLength", form.min_length, count, at)?;
        self.most("maxLength", form.max_length, count, at)
    }

    fn number(&mut self, form: &Form, number: &serde_json::Number, at: At<'_>) -> Checked {
        if form.minimum.is_none() && form.maximum.is_none() && form.exclusive_minimum.is_none() {
            return Ok(());
        }
        let Some(number) = number.as_f64() else {
            return Ok(());
        };
        if let Some(limit) = form.minimum.filter(|limit| number < *limit) {
            self.broken(at, "minimum", || vec![("limit", limit.to_string())])?;
        }
        if let Some(limit) = form.exclusive_minimum.filter(|limit| number <= *limit) {
            self.broken(at, "exclusiveMinimum", || {
                vec![("limit", limit.to_string())]
            })?;
        }
        if let Some(limit) = form.maximum.filter(|limit| number > *limit) {
            self.broken(at, "maximum", || vec![("limit", limit.to_string())])?;
        }
        Ok(())
    }

    fn conditions(&mut self, form: &'static Form, value: &Value, at: At<'_>) -> Checked {
        if let Some(condition) = &form.condition {
            let branch = if fits(condition, value) {
                &form.then
            } else {
                &form.otherwise
            };
            if let Some(rule) = branch {
                self.rule(rule, value, at)?;
            }
        }
        if form.not.as_ref().is_some_and(|rule| fits(rule, value)) {
            self.broken(at, "not", Vec::new)?;
        }
        form.all_of
            .iter()
            .try_for_each(|rule| self.rule(rule, value, at))
    }
}

fn sizes(limit: usize, count: usize) -> Vec<(&'static str, String)> {
    vec![("limit", limit.to_string()), ("count", count.to_string())]
}

/// A word of the contract as a message shows it.
fn shown(word: &Value) -> String {
    match word {
        Value::Null => String::new(),
        Value::String(text) => text.clone(),
        Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => word.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::Shape;
    use serde_json::json;

    fn is_shell_output(output: &serde_json::Value) -> bool {
        let shell = json!({"type": "shell", "command": ["ls"], "output": output});
        let activity = json!({"headline": "Shell", "summary": "", "content": [shell]});
        Shape::ActivityPresentation.fits(&activity)
    }

    // JSON Schema cannot say that the limit of lines is for all parts together.
    #[test]
    fn the_parts_of_a_shell_output_share_one_limit_of_lines() {
        let lines = |count: usize| vec!["x"; count].join("\n");
        let output = |first: usize, second: usize| json!([{"stream": "stdout", "text": lines(first)}, {"stream": "stderr", "text": lines(second)}]);
        assert!(is_shell_output(&json!([])));
        assert!(is_shell_output(&output(399, 1)));
        assert!(!is_shell_output(&output(400, 1)));
        let long = |chars: usize| json!([{"stream": "stdout", "text": "x".repeat(chars)}]);
        assert!(is_shell_output(&long(4096)));
        assert!(!is_shell_output(&long(4097)));
        assert!(!is_shell_output(
            &json!([{"stream": "stdout", "text": "a\rb"}])
        ));
    }

    #[test]
    fn a_progress_has_a_value_and_a_total_or_neither() {
        let is_ok = |progress: serde_json::Value| {
            let activity = json!({"headline": "Load", "summary": "", "content": [progress]});
            Shape::ActivityPresentation.fits(&activity)
        };
        assert!(is_ok(json!({"type": "progress", "label": "a"})));
        assert!(is_ok(
            json!({"type": "progress", "label": "a", "value": 0, "total": 2})
        ));
        assert!(!is_ok(
            json!({"type": "progress", "label": "a", "value": 0})
        ));
        assert!(!is_ok(
            json!({"type": "progress", "label": "a", "value": 0, "total": 0})
        ));
    }
}
