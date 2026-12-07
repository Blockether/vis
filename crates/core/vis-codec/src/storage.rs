//! The VISJ1 versioned storage codec. Values retain the types implied by their tags.

use crate::{
    compression,
    wire::{canonical_json_str, utf16_cmp},
};
use serde_json::{Map, Value};
use std::{collections::BTreeSet, fmt};

pub const MAGIC: &[u8; 5] = b"VISJ1";
const TAG: &str = "$vis";

macro_rules! text_tags {
    ($($kind:ident => $tag:literal),+ $(,)?) => {
        #[derive(Clone, Copy, Debug, PartialEq, Eq)]
        pub enum TextTag { $($kind),+ }

        impl TextTag {
            fn name(self) -> &'static str { match self { $(Self::$kind => $tag),+ } }
            fn read(tag: &str) -> Option<Self> {
                Some(match tag { $($tag => Self::$kind,)+ _ => return None })
            }
        }
    };
}

text_tags! {
    Uuid => "uuid", BigInt => "bigint", Decimal => "decimal", Instant => "instant",
    LocalDate => "local-date", LocalTime => "local-time", LocalDateTime => "local-date-time",
    OffsetTime => "offset-time", OffsetDateTime => "offset-date-time", ZonedDateTime => "zoned-date-time",
    Zone => "zone", Duration => "duration", Period => "period", Year => "year", YearMonth => "year-month",
}

/// The text in `Tagged` and `Ratio` is the canonical spelling of the source
/// type. Keep timezone, scale and precision; do not convert to a Rust clock
/// or float. Map entries are unique; sorted sets carry their source order.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum StoredValue {
    Null,
    Bool(bool),
    String(String),
    Integer(i64),
    Vector(Vec<Self>),
    Map(Vec<(Self, Self)>),
    Keyword(Option<String>, String),
    Symbol(Option<String>, String),
    Tagged(TextTag, String),
    Bytes(Vec<u8>),
    Char(u16),
    I8(i8),
    I16(i16),
    I32(i32),
    /// IEEE-754 raw bits, including the sign of zero and the NaN payload.
    F32(u32),
    /// IEEE-754 raw bits, including the sign of zero and the NaN payload.
    F64(u64),
    Ratio(String, String),
    DateMillis(i64),
    Metadata(Box<(Self, Self)>),
    Entry(Box<(Self, Self)>),
    Queue(Vec<Self>),
    List(Vec<Self>),
    Set(Vec<Self>),
    SortedSet(Vec<Self>),
    SortedMap(Vec<(Self, Self)>),
}

/// Replace attachment IDs in the saved user input of a copied turn.
/// Keep the types and metadata of the original input.
pub fn remap_attachment_ids<'a>(
    value: &mut StoredValue,
    id_for: impl Fn(&str) -> Option<&'a str>,
) -> bool {
    use StoredValue as S;
    if let S::Metadata(pair) = value {
        return remap_attachment_ids(&mut pair.1, id_for);
    }
    let (S::Vector(items) | S::List(items) | S::Queue(items)) = value else {
        return false;
    };
    let field = |key: &S, name: &str| matches!(key,S::Keyword(None,s)|S::String(s) if s==name);
    let mut changed = false;
    for item in items {
        let (S::Map(entry) | S::SortedMap(entry)) = item else {
            continue;
        };
        for (_, v) in entry.iter_mut().filter(|(k, _)| field(k, "attachments")) {
            let (S::Vector(files) | S::List(files)) = v else {
                continue;
            };
            for file in files {
                let (S::Map(file) | S::SortedMap(file)) = file else {
                    continue;
                };
                for (_, id) in file.iter_mut().filter(|(k, _)| field(k, "id")) {
                    if let S::String(id) | S::Tagged(TextTag::Uuid, id) = id
                        && let Some(new) = id_for(id)
                    {
                        *id = new.to_owned();
                        changed = true;
                    }
                }
            }
        }
    }
    changed
}

#[derive(Debug)]
pub enum Error {
    UnknownFrame,
    InvalidDocument,
    InvalidTag(String),
    DuplicateMapKey,
    Json(serde_json::Error),
    Zstandard(compression::Error),
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnknownFrame => out.write_str("Unknown store codec frame"),
            Self::InvalidDocument => out.write_str("Invalid store codec document"),
            Self::InvalidTag(tag) => write!(out, "Unknown or invalid store value tag: {tag}"),
            Self::DuplicateMapKey => out.write_str("Duplicate store map key"),
            Self::Json(e) => e.fmt(out),
            Self::Zstandard(e) => e.fmt(out),
        }
    }
}
impl std::error::Error for Error {}

impl From<compression::Error> for Error {
    fn from(error: compression::Error) -> Self {
        Self::Zstandard(error)
    }
}

pub fn framed(data: &[u8]) -> bool {
    data.starts_with(MAGIC)
}

/// Frame a packed JSON document. `json_document` writes the JSON for a typed value.
pub fn encode_document(bytes: &[u8]) -> Result<Vec<u8>, Error> {
    let mut frame = compression::compress(bytes)?;
    frame.splice(..0, MAGIC.iter().copied());
    Ok(frame)
}

/// Read the UTF-8 bytes of a packed JSON document, before decoding its tags.
pub fn decode_document(frame: &[u8], max_size: usize) -> Result<Vec<u8>, Error> {
    let frame = frame.strip_prefix(MAGIC).ok_or(Error::UnknownFrame)?;
    Ok(compression::decompress(frame, max_size)?)
}

pub fn pack(value: &StoredValue) -> Result<Vec<u8>, Error> {
    encode_document(json_document(value)?.as_bytes())
}

pub fn unpack(frame: &[u8], max_size: usize) -> Result<StoredValue, Error> {
    parse_document(&decode_document(frame, max_size)?)
}

/// Decode the SQLite `vis_text` argument. Only a stored string or NULL is valid.
pub fn vis_text(frame: Option<&[u8]>, max_size: usize) -> Result<Option<String>, Error> {
    match frame.map(|bytes| unpack(bytes, max_size)).transpose()? {
        None | Some(StoredValue::Null) => Ok(None),
        Some(StoredValue::String(text)) => Ok(Some(text)),
        Some(_) => Err(Error::InvalidDocument),
    }
}

pub fn json_document(value: &StoredValue) -> Result<String, Error> {
    let document = object([("version", 1.into()), ("value", pack_value(value)?)]);
    Ok(canonical_json_str(&document))
}

pub fn parse_document(bytes: &[u8]) -> Result<StoredValue, Error> {
    let value: Value = serde_json::from_slice(bytes).map_err(Error::Json)?;
    if value.get("version").and_then(Value::as_i64) != Some(1) {
        return Err(Error::InvalidDocument);
    }
    unpack_value(value.get("value").ok_or(Error::InvalidDocument)?)
}

fn object<const N: usize>(entries: [(&str, Value); N]) -> Value {
    Value::Object(entries.into_iter().map(|(k, v)| (k.into(), v)).collect())
}

fn tagged(tag: &str, value: Value) -> Value {
    object([(TAG, tag.into()), ("value", value)])
}

fn split_name(spelling: &str) -> (Option<String>, String) {
    spelling
        .split_once('/')
        .filter(|_| spelling != "/")
        .map_or_else(
            || (None, spelling.into()),
            |(ns, name)| (Some(ns.into()), name.into()),
        )
}

fn map_key(key: &StoredValue) -> Option<(String, bool)> {
    match key {
        StoredValue::String(s) => Some((s.clone(), false)),
        StoredValue::Keyword(ns, name) => {
            let spelling = ns
                .as_ref()
                .map_or_else(|| name.clone(), |ns| format!("{ns}/{name}"));
            let (new_ns, new_name) = split_name(&spelling);
            (new_ns == *ns && new_name == *name).then_some((spelling, true))
        }
        _ => None,
    }
}

fn sort_packed(values: Vec<Value>) -> Value {
    let mut keyed: Vec<_> = values
        .into_iter()
        .map(|v| (canonical_json_str(&v), v))
        .collect();
    keyed.sort_by(|(a, _), (b, _)| utf16_cmp(a, b));
    Value::Array(keyed.into_iter().map(|(_, v)| v).collect())
}

fn pack_map(entries: &[(StoredValue, StoredValue)]) -> Result<Value, Error> {
    if let Some(keys) = entries
        .iter()
        .map(|(key, _)| map_key(key))
        .collect::<Option<Vec<_>>>()
    {
        let mut keys: Vec<_> = keys
            .into_iter()
            .zip(entries.iter().map(|(_, v)| v))
            .collect();
        keys.sort_by(|((a, _), _), ((b, _), _)| utf16_cmp(a, b));
        if !keys.windows(2).any(|p| p[0].0.0 == p[1].0.0) {
            let mut keywords = Vec::new();
            let mut map = Map::with_capacity(keys.len());
            for ((key, keyword), value) in keys {
                if keyword {
                    keywords.push(Value::from(key.as_str()));
                }
                map.insert(key, pack_value(value)?);
            }
            if keywords.is_empty() && !map.contains_key(TAG) {
                return Ok(Value::Object(map));
            }
            return Ok(tagged(
                "map",
                object([
                    ("keys", Value::Array(keywords)),
                    ("object", Value::Object(map)),
                ]),
            ));
        }
    }
    let mut keys = BTreeSet::new();
    let mut pairs = Vec::with_capacity(entries.len());
    for (key, value) in entries {
        let key = pack_value(key)?;
        if !keys.insert(canonical_json_str(&key)) {
            return Err(Error::DuplicateMapKey);
        }
        pairs.push(Value::Array(vec![key, pack_value(value)?]));
    }
    Ok(tagged("entries", sort_packed(pairs)))
}

fn pack_value(value: &StoredValue) -> Result<Value, Error> {
    use StoredValue as S;
    let each = |items: &[S]| items.iter().map(pack_value).collect::<Result<Vec<_>, _>>();
    let pair = |pair: &(S, S)| -> Result<_, Error> {
        Ok(Value::Array(vec![
            pack_value(&pair.0)?,
            pack_value(&pair.1)?,
        ]))
    };
    Ok(match value {
        S::Null => Value::Null,
        S::Bool(v) => Value::from(*v),
        S::String(v) => Value::from(v.as_str()),
        S::Integer(v) => Value::from(*v),
        S::Vector(items) => Value::Array(each(items)?),
        S::Map(entries) => pack_map(entries)?,
        S::SortedMap(entries) => tagged("sorted-map", pack_map(entries)?),
        S::Keyword(ns, name) | S::Symbol(ns, name) => tagged(
            if matches!(value, S::Keyword(..)) {
                "keyword"
            } else {
                "symbol"
            },
            Value::Array(vec![
                ns.as_deref().map_or(Value::Null, Value::from),
                name.as_str().into(),
            ]),
        ),
        S::Tagged(tag, text) => tagged(tag.name(), text.as_str().into()),
        S::Bytes(v) => tagged("bytes", base64_encode(v).into()),
        S::Char(v) => tagged("char", (*v).into()),
        S::I8(v) => tagged("i8", (*v).into()),
        S::I16(v) => tagged("i16", (*v).into()),
        S::I32(v) => tagged("i32", (*v).into()),
        S::F32(bits) => tagged("f32", format!("{bits:x}").into()),
        S::F64(bits) => tagged("f64", format!("{bits:x}").into()),
        S::Ratio(num, den) => tagged(
            "ratio",
            Value::Array(vec![num.as_str().into(), den.as_str().into()]),
        ),
        S::DateMillis(v) => tagged("date-millis", (*v).into()),
        S::Metadata(v) => tagged("metadata", pair(v)?),
        S::Entry(v) => tagged("entry", pair(v)?),
        S::Queue(items) => tagged("queue", Value::Array(each(items)?)),
        S::List(items) => tagged("list", Value::Array(each(items)?)),
        S::Set(items) => tagged("set", sort_packed(each(items)?)),
        S::SortedSet(items) => tagged("sorted-set", Value::Array(each(items)?)),
    })
}

fn unpack_map(
    object: &Map<String, Value>,
    keywords: &BTreeSet<&str>,
) -> Result<Vec<(StoredValue, StoredValue)>, Error> {
    object
        .iter()
        .map(|(key, value)| {
            let key = if keywords.contains(key.as_str()) {
                let (ns, name) = split_name(key);
                StoredValue::Keyword(ns, name)
            } else {
                StoredValue::String(key.clone())
            };
            Ok((key, unpack_value(value)?))
        })
        .collect()
}

fn unpack_value(value: &Value) -> Result<StoredValue, Error> {
    use StoredValue as S;
    let items = |seq: &[Value]| seq.iter().map(unpack_value).collect::<Result<Vec<_>, _>>();
    Ok(match value {
        Value::Null => S::Null,
        Value::Bool(v) => S::Bool(*v),
        Value::String(v) => S::String(v.clone()),
        Value::Number(v) => S::Integer(v.as_i64().ok_or(Error::InvalidDocument)?),
        Value::Array(v) => S::Vector(items(v)?),
        Value::Object(obj) => {
            let Some(tag) = obj.get(TAG) else {
                return Ok(S::Map(unpack_map(obj, &BTreeSet::new())?));
            };
            let tag = tag.as_str().ok_or(Error::InvalidDocument)?;
            let fail = || Error::InvalidTag(tag.into());
            let data = obj.get("value").ok_or_else(fail)?;
            let array = || data.as_array().ok_or_else(fail);
            let pair = || -> Result<(&Value, &Value), Error> {
                let [a, b] = array()?.as_slice() else {
                    return Err(fail());
                };
                Ok((a, b))
            };
            let text = || data.as_str().ok_or_else(fail);
            let number = || data.as_i64().ok_or_else(fail);
            let string = |v: &Value| v.as_str().map(str::to_owned).ok_or_else(fail);
            match tag {
                "metadata" | "entry" => {
                    let (a, b) = pair()?;
                    let pair = Box::new((unpack_value(a)?, unpack_value(b)?));
                    if tag == "metadata" {
                        S::Metadata(pair)
                    } else {
                        S::Entry(pair)
                    }
                }
                "keyword" | "symbol" => {
                    let (ns, name) = pair()?;
                    let ns = (!ns.is_null()).then(|| string(ns)).transpose()?;
                    let name = string(name)?;
                    if tag == "keyword" {
                        S::Keyword(ns, name)
                    } else {
                        S::Symbol(ns, name)
                    }
                }
                "map" => {
                    let keywords = data["keys"]
                        .as_array()
                        .ok_or_else(fail)?
                        .iter()
                        .map(|key| key.as_str().ok_or_else(fail))
                        .collect::<Result<_, _>>()?;
                    S::Map(unpack_map(
                        data["object"].as_object().ok_or_else(fail)?,
                        &keywords,
                    )?)
                }
                "entries" => {
                    let mut pairs = Vec::new();
                    for entry in array()? {
                        let [a, b] = entry.as_array().ok_or_else(fail)?.as_slice() else {
                            return Err(fail());
                        };
                        pairs.push((unpack_value(a)?, unpack_value(b)?));
                    }
                    S::Map(pairs)
                }
                "sorted-map" => {
                    let S::Map(entries) = unpack_value(data)? else {
                        return Err(fail());
                    };
                    S::SortedMap(entries)
                }
                "set" => S::Set(items(array()?)?),
                "sorted-set" => S::SortedSet(items(array()?)?),
                "queue" => S::Queue(items(array()?)?),
                "list" => S::List(items(array()?)?),
                "bytes" => S::Bytes(base64_decode(text()?).ok_or_else(fail)?),
                "char" => S::Char(number()?.try_into().map_err(|_| fail())?),
                "i8" => S::I8(number()?.try_into().map_err(|_| fail())?),
                "i16" => S::I16(number()?.try_into().map_err(|_| fail())?),
                "i32" => S::I32(number()?.try_into().map_err(|_| fail())?),
                "f32" => S::F32(u32::from_str_radix(text()?, 16).map_err(|_| fail())?),
                "f64" => S::F64(u64::from_str_radix(text()?, 16).map_err(|_| fail())?),
                "ratio" => {
                    let (n, d) = pair()?;
                    S::Ratio(string(n)?, string(d)?)
                }
                "date-millis" => S::DateMillis(number()?),
                tag => S::Tagged(TextTag::read(tag).ok_or_else(fail)?, text()?.into()),
            }
        }
    })
}

const BASE64: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// Encode bytes as padded standard base64.
pub fn base64_encode(bytes: &[u8]) -> String {
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for part in bytes.chunks(3) {
        let [a, b, c] = [
            part[0],
            *part.get(1).unwrap_or(&0),
            *part.get(2).unwrap_or(&0),
        ];
        out.push(BASE64[(a >> 2) as usize] as char);
        out.push(BASE64[((a & 3) << 4 | b >> 4) as usize] as char);
        out.push(if part.len() >= 2 {
            BASE64[((b & 15) << 2 | c >> 6) as usize] as char
        } else {
            '='
        });
        out.push(if part.len() == 3 {
            BASE64[(c & 63) as usize] as char
        } else {
            '='
        });
    }
    out
}

/// Decode standard base64, with or without padding.
pub fn base64_decode(s: &str) -> Option<Vec<u8>> {
    let digits = |byte: u8| {
        Some(match byte {
            b'A'..=b'Z' => byte - b'A',
            b'a'..=b'z' => byte - b'a' + 26,
            b'0'..=b'9' => byte - b'0' + 52,
            b'+' => 62,
            b'/' => 63,
            _ => return None,
        })
    };
    let raw = s.trim_end_matches('=');
    let remainder = raw.len() % 4;
    if remainder == 1
        || (s.len() != raw.len() && (remainder < 2 || s.len() - raw.len() != 4 - remainder))
    {
        return None;
    }
    let mut out = Vec::with_capacity(raw.len() / 4 * 3 + remainder.saturating_sub(1));
    for part in raw.as_bytes().chunks(4) {
        let a = digits(part[0])?;
        let b = digits(part[1])?;
        out.push(a << 2 | b >> 4);
        if let Some(&c) = part.get(2) {
            let c = digits(c)?;
            out.push(b << 4 | c >> 2);
            if let Some(&d) = part.get(3) {
                out.push(c << 6 | digits(d)?);
            }
        }
    }
    Some(out)
}

fn projected_name(ns: Option<String>, s: String) -> String {
    match ns {
        Some(ns) => format!("{ns}/{s}"),
        None => s,
    }
}

fn project_map(entries: Vec<(StoredValue, StoredValue)>) -> Result<Value, Error> {
    use StoredValue as S;
    let mut object = Map::new();
    for (key, value) in entries {
        let key = match &key {
            S::String(s) => s.clone(),
            S::Keyword(ns, s) => projected_name(ns.clone(), s.clone()),
            _ => return Err(Error::InvalidDocument),
        };
        if object.insert(key, to_json(value)?).is_some() {
            return Err(Error::DuplicateMapKey);
        }
    }
    Ok(Value::Object(object))
}

/// Convert a typed stored value to its JSON projection.
/// Reject maps whose distinct keys have the same JSON spelling.
/// Convert a JSON projection into stored values, with string or keyword keys.
pub fn from_json(value: &Value, keywords: bool) -> StoredValue {
    use StoredValue as S;
    match value {
        Value::Null => S::Null,
        Value::Bool(v) => S::Bool(*v),
        Value::String(v) => S::String(v.clone()),
        Value::Number(v) => {
            if let Some(n) = v.as_i64() {
                S::Integer(n)
            } else if let Some(n) = v.as_u64() {
                S::Tagged(TextTag::BigInt, n.to_string())
            } else {
                // `arbitrary_precision` keeps an out-of-range literal such as `1e400` as
                // text, and `as_f64` refuses it. Store the IEEE value: infinity.
                let n = v
                    .as_f64()
                    .or_else(|| v.as_str().parse().ok())
                    .unwrap_or(f64::NAN);
                S::F64(n.to_bits())
            }
        }
        Value::Array(v) => S::Vector(v.iter().map(|v| from_json(v, keywords)).collect()),
        Value::Object(v) => S::Map(
            v.iter()
                .map(|(k, v)| {
                    let key = if keywords {
                        let (ns, name) = k
                            .split_once('/')
                            .filter(|_| k != "/")
                            .map_or((None, k.as_str()), |(ns, name)| (Some(ns.into()), name));
                        S::Keyword(ns, name.into())
                    } else {
                        S::String(k.clone())
                    };
                    (key, from_json(v, keywords))
                })
                .collect(),
        ),
    }
}

pub fn to_json(value: StoredValue) -> Result<Value, Error> {
    use StoredValue as S;
    Ok(match value {
        S::Null => Value::Null,
        S::Bool(v) => v.into(),
        S::String(v) => v.into(),
        S::Integer(v) | S::DateMillis(v) => v.into(),
        S::F32(v) => float(f32::from_bits(v) as f64, "f32", v as u64),
        S::F64(v) => float(f64::from_bits(v), "f64", v),
        S::I8(v) => v.into(),
        S::I16(v) => v.into(),
        S::I32(v) => v.into(),
        S::Char(v) => v.into(),
        S::Keyword(ns, n) | S::Symbol(ns, n) => projected_name(ns, n).into(),
        S::Map(v) | S::SortedMap(v) => return project_map(v),
        S::Vector(v) | S::Queue(v) | S::List(v) | S::Set(v) | S::SortedSet(v) => {
            Value::Array(v.into_iter().map(to_json).collect::<Result<_, _>>()?)
        }
        S::Metadata(v) => return to_json(v.1),
        S::Entry(v) => Value::Array(vec![to_json(v.0)?, to_json(v.1)?]),
        S::Tagged(TextTag::BigInt, v) => serde_json::json!({"$vis":"bigint","value":v}),
        S::Tagged(TextTag::Decimal, v) => serde_json::json!({"$vis":"decimal","value":v}),
        S::Tagged(_, v) => v.into(),
        S::Ratio(a, b) => serde_json::json!({"$vis":"ratio","value":[a,b]}),
        S::Bytes(v) => serde_json::json!({"$vis":"bytes","value":base64_encode(&v)}),
    })
}

fn float(v: f64, tag: &str, bits: u64) -> Value {
    serde_json::Number::from_f64(v).map_or_else(
        || serde_json::json!({"$vis":tag,"value":format!("{bits:x}")}),
        Value::Number,
    )
}
