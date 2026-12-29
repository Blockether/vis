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
    io::{self, BufRead},
};

use super::rules;
pub(super) use super::rules::Definition;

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
                Self { $($name: rules::limit(stringify!($name)).expect("limit maximum")),+ }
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

fn depth_ok(value: &Value, depth: usize) -> bool {
    match value {
        Value::Array(values) => depth > 0 && values.iter().all(|v| depth_ok(v, depth - 1)),
        Value::Object(values) => depth > 0 && values.values().all(|v| depth_ok(v, depth - 1)),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => true,
    }
}

pub(crate) fn fits(value: &Value, cap: usize, depth: usize) -> bool {
    depth_ok(value, depth) && vis_codec::wire::json_len(value) <= cap
}

/// The text of a payload, and how deep it nests.
pub(super) fn encode_payload(
    value: &impl Serialize,
    cap: usize,
    depth: usize,
) -> io::Result<(Vec<u8>, usize)> {
    let (bytes, deepest) = vis_codec::json::nested(value)?;
    if deepest > depth {
        return Err(invalid("session depth exceeded"));
    }
    if bytes.len() > cap {
        return Err(invalid("session byte limit exceeded"));
    }
    Ok((bytes, deepest))
}

pub(crate) fn encode(value: &Value, limits: Limits) -> io::Result<Vec<u8>> {
    // Only frame_bytes counts the LF.
    let cap = limits.frame_bytes.saturating_sub(1);
    let (mut bytes, _) = encode_payload(value, cap, limits.depth)?;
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
pub(crate) fn validate(definition: Definition, value: &Value) -> io::Result<()> {
    let agrees = || match definition {
        Definition::Configure => {
            Configure::deserialize(value).is_ok_and(|frame| frame.context.agrees())
        }
        #[cfg(test)]
        Definition::SessionContext => {
            Context::deserialize(value).is_ok_and(|context| context.agrees())
        }
        _ => true,
    };
    if definition.accepts(value) && agrees() {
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
