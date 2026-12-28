//! Strict NDJSON for one native session generation.

use serde::{
    Deserialize, Serialize,
    de::{
        self, DeserializeSeed, IgnoredAny, IntoDeserializer, MapAccess, SeqAccess, Visitor,
        value::StrDeserializer,
    },
};
use serde_json::{Map, Value};
use std::{
    collections::{HashMap, HashSet},
    fmt,
    io::{self, BufRead, Write},
    sync::LazyLock,
};

static SCHEMA: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
        "runtime-session.gen.json.zst"
    )))
    .expect("session peer schema")
});
static PACKAGE: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
        "runtime-package.gen.json.zst"
    )))
    .expect("runtime package schema")
});
static RUNTIME: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_slice(&vis_codec::compression::embedded(include_bytes!(
        "runtime.gen.json.zst"
    )))
    .expect("runtime schema")
});

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Codec {
    pub id: String,
    pub version: u64,
}

/// The bytes of a source that the runtime replaced, and the new text.
#[derive(Debug, Deserialize)]
pub struct Repair {
    pub start: usize,
    pub end: usize,
    pub text: String,
}

macro_rules! limits {
    ($($name:ident),+) => {
        #[derive(Clone, Copy, Debug, Deserialize, Serialize)]
        #[serde(deny_unknown_fields)]
        pub struct Limits { $(pub $name: usize),+ }

        impl Default for Limits {
            fn default() -> Self {
                let maximum = |path| {
                    SCHEMA.pointer(path).and_then(Value::as_u64).expect("limit maximum")
                };
                Self { $($name: usize::try_from(maximum(concat!("/$defs/limits/properties/", stringify!($name), "/maximum"))).expect("bounded limit")),+ }
            }
        }

        impl Limits {
            pub fn within(self, offer: Self) -> bool {
                $(self.$name != 0 && self.$name <= offer.$name)&&+
            }
        }
    }
}

limits!(
    frame_bytes,
    depth,
    source_inline_bytes,
    source_bytes,
    args_bytes,
    tool_result_bytes,
    pending_invokes,
    metadata_bytes,
    configure_bytes,
    display_bytes,
    state_bytes,
    output_bytes,
    output_events,
    output_event_bytes,
    pending_output_bytes,
    inbound_work_bytes
);

pub(crate) fn invalid(reason: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, reason)
}

/// Returns the parsed value and conservative heap charge for its retained tree.
pub(crate) fn read(input: &mut impl BufRead, limits: Limits) -> io::Result<(Value, usize)> {
    let mut line = Vec::new();
    let cap = limits.frame_bytes.min(limits.inbound_work_bytes / 2);
    loop {
        let chunk = input.fill_buf()?;
        if chunk.is_empty() {
            return if line.is_empty() {
                Err(io::Error::new(
                    io::ErrorKind::UnexpectedEof,
                    "session peer closed",
                ))
            } else {
                Err(invalid("incomplete session frame"))
            };
        }
        let lf = chunk.iter().position(|byte| *byte == b'\n');
        let take = lf.map_or(chunk.len(), |at| at + 1);
        if line.len() + take > cap {
            return Err(invalid("session frame too large"));
        }
        let part = &chunk[..take];
        if line.is_empty() && lf.is_some() {
            // Mirror the small Vec allocation charge even when borrowing the line.
            let remaining = limits.inbound_work_bytes.saturating_sub(take.max(8) + take);
            let frame = decode(part, limits.depth, remaining);
            input.consume(take);
            return frame;
        }
        line.extend_from_slice(part);
        input.consume(take);
        if lf.is_some() {
            break;
        }
    }
    // Vec may reserve up to twice its length. JSON's scratch buffer can also
    // reach the encoded line size (e.g. one long escaped string).
    let remaining = limits
        .inbound_work_bytes
        .saturating_sub(line.capacity() + line.len());
    decode(&line, limits.depth, remaining)
}

pub(super) fn decode(
    bytes: &[u8],
    depth: usize,
    mut remaining: usize,
) -> io::Result<(Value, usize)> {
    let budget = remaining;
    let mut json = serde_json::Deserializer::from_slice(bytes);
    let frame = Strict {
        depth,
        remaining: &mut remaining,
    }
    .deserialize(&mut json)?;
    json.end()?;
    Ok((frame, budget - remaining))
}

struct Strict<'a> {
    depth: usize,
    remaining: &'a mut usize,
}

impl Strict<'_> {
    fn spend<E: de::Error>(&mut self, n: usize) -> Result<(), E> {
        *self.remaining = self
            .remaining
            .checked_sub(n)
            .ok_or_else(|| E::custom("session decode budget exceeded"))?;
        Ok(())
    }
    fn child(&mut self) -> Strict<'_> {
        Strict {
            depth: self.depth - 1,
            remaining: self.remaining,
        }
    }
}

impl<'de> DeserializeSeed<'de> for Strict<'_> {
    type Value = Value;
    fn deserialize<D: de::Deserializer<'de>>(mut self, deserializer: D) -> Result<Value, D::Error> {
        // BTreeMap nodes, Vec spare capacity and scalar Value storage.
        self.spend(160)?;
        deserializer.deserialize_any(self)
    }
}

// serde_json represents arbitrary-precision numbers as a synthetic map.
// Real JSON keys enter visit_some, even if they spell the number marker.
struct Key(Option<String>);

impl<'de> Deserialize<'de> for Key {
    fn deserialize<D: de::Deserializer<'de>>(decoder: D) -> Result<Self, D::Error> {
        struct Field;
        impl<'de> Visitor<'de> for Field {
            type Value = Key;
            fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
                out.write_str("a JSON key or number marker")
            }
            fn visit_some<D: de::Deserializer<'de>>(self, d: D) -> Result<Key, D::Error> {
                String::deserialize(d).map(|key| Key(Some(key)))
            }
            fn visit_borrowed_str<E: de::Error>(self, _: &'de str) -> Result<Key, E> {
                Ok(Key(None))
            }
        }
        decoder.deserialize_option(Field)
    }
}

impl<'de> Visitor<'de> for Strict<'_> {
    type Value = Value;
    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("bounded JSON without duplicate keys")
    }
    fn visit_unit<E: de::Error>(self) -> Result<Value, E> {
        Ok(Value::Null)
    }
    fn visit_bool<E: de::Error>(self, v: bool) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_u64<E: de::Error>(self, v: u64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_i64<E: de::Error>(self, v: i64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_f64<E: de::Error>(self, v: f64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_str<E: de::Error>(mut self, v: &str) -> Result<Value, E> {
        self.spend(v.len())?;
        Ok(v.into())
    }
    fn visit_seq<A: SeqAccess<'de>>(mut self, mut values: A) -> Result<Value, A::Error> {
        if self.depth == 0 {
            return Err(de::Error::custom("session depth exceeded"));
        }
        let mut items = Vec::new();
        while let Some(value) = values.next_element_seed(self.child())? {
            items.push(value);
        }
        Ok(Value::Array(items))
    }
    fn visit_map<A: MapAccess<'de>>(mut self, mut values: A) -> Result<Value, A::Error> {
        if self.depth == 0 {
            return Err(de::Error::custom("session depth exceeded"));
        }
        let mut items = Map::new();
        while let Some(Key(key)) = values.next_key()? {
            let Some(key) = key else {
                let digits: String = values.next_value()?;
                self.spend(digits.len())?;
                return digits.parse().map(Value::Number).map_err(de::Error::custom);
            };
            self.spend(160 + key.len())?;
            if items.contains_key(&key) {
                return Err(de::Error::custom("duplicate session key"));
            }
            items.insert(key, values.next_value_seed(self.child())?);
        }
        Ok(Value::Object(items))
    }
}

struct Budget {
    left: usize,
    out: Option<Vec<u8>>,
}
impl Write for Budget {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.left = self
            .left
            .checked_sub(bytes.len())
            .ok_or_else(|| invalid("session byte limit exceeded"))?;
        if let Some(out) = &mut self.out {
            out.extend_from_slice(bytes);
        }
        Ok(bytes.len())
    }
    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

pub(super) fn depth_ok(value: &Value, depth: usize) -> bool {
    match value {
        Value::Array(values) => depth > 0 && values.iter().all(|v| depth_ok(v, depth - 1)),
        Value::Object(values) => depth > 0 && values.values().all(|v| depth_ok(v, depth - 1)),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => true,
    }
}

pub(crate) fn fits(value: &Value, cap: usize, depth: usize) -> bool {
    depth_ok(value, depth)
        && serde_json::to_writer(
            Budget {
                left: cap,
                out: None,
            },
            value,
        )
        .is_ok()
}

pub(super) fn encode_payload(value: &Value, cap: usize, depth: usize) -> io::Result<Vec<u8>> {
    if !depth_ok(value, depth) {
        return Err(invalid("session depth exceeded"));
    }
    let mut budget = Budget {
        left: cap,
        out: Some(Vec::new()),
    };
    serde_json::to_writer(&mut budget, value)?;
    Ok(budget.out.expect("encoding buffer"))
}

pub(crate) fn encode(value: &Value, limits: Limits) -> io::Result<Vec<u8>> {
    // Only frame_bytes counts the LF.
    let cap = limits.frame_bytes.saturating_sub(1);
    let mut bytes = encode_payload(value, cap, limits.depth)?;
    bytes.push(b'\n');
    Ok(bytes)
}

/// `configure_bytes` covers the JSON envelope of the request, not the LF.
pub(crate) fn encode_configure(value: &Value, limits: Limits) -> io::Result<Vec<u8>> {
    let frame_bytes = limits
        .frame_bytes
        .min(limits.configure_bytes.saturating_add(1));
    encode(
        value,
        Limits {
            frame_bytes,
            ..limits
        },
    )
}

/// The fields of a frame, to move each one into its type. A derived reader builds each map and
/// list of a payload again. It also turns a map with the private number key of serde_json into a
/// number.
pub(super) fn fields(frame: Value) -> io::Result<Map<String, Value>> {
    match frame {
        Value::Object(fields) => Ok(fields),
        _ => Err(invalid("session frame is not an object")),
    }
}

/// The name of a field, to read it as a key of a known shape.
pub(super) fn key(name: &str) -> StrDeserializer<'_, serde_json::Error> {
    name.into_deserializer()
}

/// Validate only the keywords used by the session wire. The contract, not
/// serde's treatment of unknown fields, owns the accepted frame shapes.
pub(crate) fn validate(def: &str, value: &Value) -> io::Result<()> {
    let rule = SCHEMA.get("$defs").and_then(|defs| defs.get(def));
    if rule.is_some_and(|rule| !rule.is_null() && matches_rule(&SCHEMA, rule, value))
        && match def {
            "configure" => Configure::deserialize(value).is_ok_and(|frame| frame.context.agrees()),
            "session_context" => Context::deserialize(value).is_ok_and(|context| context.agrees()),
            _ => true,
        }
    {
        Ok(())
    } else {
        Err(invalid("session frame violates the wire contract"))
    }
}

#[derive(Deserialize)]
struct Configure<'a> {
    #[serde(borrow)]
    context: Context<'a>,
}

/// The names of a session context that must agree. The schema checks the shape first.
#[derive(Deserialize)]
struct Context<'a> {
    cwd: Option<&'a str>,
    session: Option<Place<'a>>,
    #[serde(borrow)]
    filesystem: Option<HashMap<&'a str, Root<'a>>>,
    access: Option<Access<'a>>,
    shells: Option<Shells<'a>>,
}

#[derive(Deserialize)]
struct Place<'a> {
    root: Option<&'a str>,
}

#[derive(Deserialize)]
struct Root<'a> {
    path: &'a str,
    source: Option<Source>,
}

#[derive(Deserialize, PartialEq)]
#[serde(field_identifier, rename_all = "kebab-case")]
enum Source {
    BuiltIn,
    #[serde(other)]
    Other,
}

#[derive(Deserialize)]
struct Access<'a> {
    #[serde(borrow)]
    filesystem: HashMap<&'a str, IgnoredAny>,
}

#[derive(Deserialize)]
struct Shells<'a> {
    #[serde(borrow, rename = "_more")]
    more: Option<Overflow<'a>>,
    #[serde(borrow, flatten)]
    live: HashMap<&'a str, IgnoredAny>,
}

/// The shells that the context only names.
#[derive(Deserialize)]
struct Overflow<'a> {
    count: usize,
    #[serde(borrow)]
    items: Vec<NamedShell<'a>>,
}

#[derive(Deserialize)]
struct NamedShell<'a> {
    id: &'a str,
}

impl Context<'_> {
    /// Resolve names only within this replacement.
    fn agrees(&self) -> bool {
        if let Some(cwd) = self.cwd {
            return !cwd.contains('\0');
        }
        let (Some(roots), Some(access)) = (&self.filesystem, &self.access) else {
            return false;
        };
        let available = |id: &str| {
            roots
                .get(id)
                .is_some_and(|root| root.source != Some(Source::BuiltIn))
        };
        let mut paths = HashSet::with_capacity(roots.len());
        roots
            .values()
            .all(|root| path_key(root.path).is_some_and(|key| paths.insert(key)))
            && self
                .session
                .as_ref()
                .and_then(|session| session.root)
                .is_none_or(available)
            && access.filesystem.keys().all(|id| available(id))
            && self.shells.as_ref().is_none_or(Shells::agrees)
    }
}

impl Shells<'_> {
    fn agrees(&self) -> bool {
        let Some(more) = &self.more else {
            return true;
        };
        let mut seen = HashSet::with_capacity(more.items.len());
        more.count == more.items.len()
            && more
                .items
                .iter()
                .all(|shell| !self.live.contains_key(shell.id) && seen.insert(shell.id))
    }
}

// Compare paths lexically on every host, including Windows verbatim names.
fn path_key(path: &str) -> Option<String> {
    if path.contains('\0') {
        return None;
    }
    if path.starts_with('/') && !path.starts_with("//") {
        let parts = path.split('/').filter(|part| !matches!(*part, "" | "."));
        let mut key = String::new();
        for part in parts {
            if part == ".." {
                return None;
            }
            key.push('/');
            key.push_str(part);
        }
        return Some(key);
    }
    let normalized = path.replace('\\', "/").to_lowercase();
    let (tail, unc) = [("//?/unc/", true), ("//?/", false), ("//", true)]
        .into_iter()
        .find_map(|(prefix, unc)| normalized.strip_prefix(prefix).map(|tail| (tail, unc)))
        .unwrap_or((normalized.as_str(), false));
    let (mut key, tail) = if unc {
        (String::from("/"), tail)
    } else {
        if !matches!(tail.as_bytes(), [drive, b':', b'/', ..] if drive.is_ascii_alphabetic()) {
            return None;
        }
        (tail.get(..2)?.to_owned(), tail.get(3..)?)
    };
    let mut count = 0;
    for part in tail.split('/') {
        if unc && count < 2 && matches!(part, "" | ".") {
            return None;
        }
        if matches!(part, "" | ".") {
            continue;
        }
        if part.ends_with(['.', ' ']) || part.contains([':', '?', '*', '"', '<', '>', '|']) {
            return None;
        }
        key.push('/');
        key.push_str(part);
        count += 1;
    }
    (!unc || count >= 2).then_some(key)
}

const SHELL_ID: &str = "^p[1-9][0-9]*$";

fn shell_id(name: &str) -> bool {
    matches!(name.as_bytes(), [b'p', b'1'..=b'9', rest @ ..] if rest.iter().all(u8::is_ascii_digit))
}

fn extra_fields(schema: &Value, rule: &Value, value: &Value) -> bool {
    let Some(entries) = value.as_object() else {
        return true;
    };
    let patterns = rule.get("patternProperties").and_then(Value::as_object);
    let extra = rule.get("additionalProperties");
    if patterns.is_none() && extra.is_none() {
        return true;
    }
    entries.iter().all(|(name, item)| {
        let declared = rule
            .get("properties")
            .and_then(|map| map.get(name))
            .is_some();
        let matched = patterns
            .and_then(|rules| rules.get(SHELL_ID))
            .filter(|_| shell_id(name));
        if let Some(sub) = matched {
            return matches_rule(schema, sub, item);
        }
        declared || extra.is_none_or(|sub| matches_rule(schema, sub, item))
    })
}

fn matches_rule(schema: &Value, rule: &Value, value: &Value) -> bool {
    if rule == true {
        return true;
    }
    rule.as_object().is_some_and(|fields| {
        extra_fields(schema, rule, value)
            && fields
                .iter()
                .all(|(key, rule)| constraint(schema, key, rule, value))
    })
}

fn string_bound(key: &str, rule: &Value, v: &Value) -> bool {
    let Some((text, bound)) = v
        .as_str()
        .zip(rule.as_u64().and_then(|n| usize::try_from(n).ok()))
    else {
        return false;
    };
    match key {
        "minLength" => text.chars().count() >= bound,
        "maxLength" => text.chars().count() <= bound,
        _ => text.len() <= bound,
    }
}

fn matches_type(rule: &Value, v: &Value) -> bool {
    match rule.as_str() {
        Some("string") => v.is_string(),
        Some("integer") => v.is_u64(),
        Some("object") => v.is_object(),
        Some("array") => v.is_array(),
        Some("boolean") => v.is_boolean(),
        _ => false,
    }
}

fn constraint(schema: &Value, key: &str, rule: &Value, v: &Value) -> bool {
    match key {
        "$ref" => reference(schema, rule, v),
        "description" => true,
        "type" => matches_type(rule, v),
        "const" => v == rule,
        "enum" => rule.as_array().is_some_and(|xs| xs.contains(v)),
        "oneOf" => rule
            .as_array()
            .is_some_and(|xs| xs.iter().filter(|r| matches_rule(schema, r, v)).count() == 1),
        "minimum" => v.as_u64().zip(rule.as_u64()).is_some_and(|(v, n)| v >= n),
        "maximum" => v.as_u64().zip(rule.as_u64()).is_some_and(|(v, n)| v <= n),
        "properties" => properties(schema, rule, v),
        "required" => rule.as_array().is_some_and(|xs| {
            xs.iter()
                .all(|key| key.as_str().and_then(|k| v.get(k)).is_some())
        }),
        "items" => v
            .as_array()
            .is_some_and(|xs| xs.iter().all(|v| matches_rule(schema, rule, v))),
        "uniqueItems" => {
            rule == true
                && v.as_array()
                    .is_some_and(|xs| xs.iter().enumerate().all(|(i, v)| !xs[..i].contains(v)))
        }
        "minItems" => v
            .as_array()
            .zip(rule.as_u64())
            .is_some_and(|(v, n)| usize::try_from(n).is_ok_and(|n| v.len() >= n)),
        "maxItems" => v
            .as_array()
            .zip(rule.as_u64())
            .is_some_and(|(v, n)| usize::try_from(n).is_ok_and(|n| v.len() <= n)),
        "minLength" | "maxLength" | "x-vis-max-bytes" => string_bound(key, rule, v),
        "pattern" => pattern(rule, v),
        "not" => !matches_rule(schema, rule, v),
        // Checked next to `properties`, with the complete rule in scope.
        "additionalProperties" => rule.is_boolean() || rule.is_object(),
        "patternProperties" => rule
            .as_object()
            .is_some_and(|rules| rules.keys().all(|k| k == SHELL_ID)),
        "propertyNames" => v.as_object().is_some_and(|fields| {
            fields.keys().all(|key| {
                rule.get("pattern").and_then(Value::as_str) == Some(r"\S") && !key.trim().is_empty()
            })
        }),
        "maxProperties" => v
            .as_object()
            .zip(rule.as_u64())
            .is_some_and(|(m, n)| usize::try_from(n).is_ok_and(|n| m.len() <= n)),
        _ => false,
    }
}

fn reference(schema: &Value, rule: &Value, v: &Value) -> bool {
    let Some((file, path)) = rule.as_str().and_then(|s| s.split_once('#')) else {
        return false;
    };
    let schema = match file {
        "" => schema,
        "runtime-package.json" => &PACKAGE,
        "runtime.json" => &RUNTIME,
        _ => return false,
    };
    schema
        .pointer(path)
        .is_some_and(|rule| matches_rule(schema, rule, v))
}

fn properties(schema: &Value, rule: &Value, v: &Value) -> bool {
    v.as_object().is_some_and(|fields| {
        fields.iter().all(|(key, value)| {
            rule.get(key)
                .is_none_or(|rule| matches_rule(schema, rule, value))
        })
    })
}

fn pattern(rule: &Value, v: &Value) -> bool {
    let Some(v) = v.as_str() else {
        return false;
    };
    match rule.as_str() {
        Some(SHELL_ID) => shell_id(v),
        Some(r"\S") => !v.trim().is_empty(),
        Some(r"^(?:/|[A-Za-z]:[\\/]|\\\\)") => {
            v.starts_with('/')
                || v.starts_with(r"\\")
                || matches!(v.as_bytes(), [drive, b':', b'/' | b'\\', ..] if drive.is_ascii_alphabetic())
        }
        Some(r"^[0-9a-f]{64}$(?![\s\S])") => sha256(v),
        Some("^[a-z][a-z0-9-]{0,39}$") => {
            v.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
                && v.bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
        }
        Some(r"[\r\n\u2028\u2029]") => v.contains(['\r', '\n', '\u{2028}', '\u{2029}']),
        _ => false,
    }
}

pub(crate) fn sha256(text: &str) -> bool {
    text.len() == 64
        && text
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

#[test]
fn windows_path_keys_preserve_unicode_after_the_drive() {
    assert_eq!(path_key(r"C:\猫").as_deref(), Some("c:/猫"));
    assert_eq!(path_key(r"\\?\C:\猫"), path_key(r"C:\猫"));
    assert_eq!(path_key(r"\\?\UNC\Host\Share"), path_key(r"\\Host\Share"));
    assert_eq!(path_key(r"猫:\file"), None);
}
