//! Vis wire JSON dialects. Plain JSON objects keep their supplied order.

use serde::{Serialize, Serializer};
use serde_json::{Map, Number, Value, ser::Formatter};
use std::{
    borrow::Borrow,
    cmp::Ordering,
    fmt::{self, Write},
    io,
    str::FromStr,
};

/// The spellings a map can provide before conversion to JSON keys.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Key {
    String(String),
    /// A keyword spelling with no leading colon, or a symbol spelling.
    Named(String),
    Null,
    /// The engine's string representation of another type (such as `true`).
    Other(String),
}

/// Values not expressible as plain JSON (for example sets and non-finite floats)
/// can be sent through this adapter. Keywords omit the initial colon.
#[derive(Clone, Debug, PartialEq)]
pub enum EngineValue {
    Json(Value),
    Map(Vec<(Key, EngineValue)>),
    Array(Vec<EngineValue>),
    Set(Vec<EngineValue>),
    Named(String),
    F32(f32),
    F64(f64),
    /// The binary64 conversion of a ratio (ratios are not aggregate values).
    Approximate(f64),
    /// A BigDecimal in the source type's decimal or scientific spelling.
    Decimal(String),
    EpochMillis(i64),
    /// UUIDs, symbols and host values that the engine renders as text.
    Text(String),
}

impl From<Value> for EngineValue {
    fn from(value: Value) -> Self {
        Self::Json(value)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    KeyCollision(String),
    AggregateKeyConflict(String),
    AggregateValue,
    InvalidDecimal,
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::KeyCollision(key) => write!(out, "wire/key-collision: {key}"),
            Self::AggregateKeyConflict(key) => {
                write!(out, "persistance/aggregate-json-key-conflict: {key}")
            }
            Self::AggregateValue => out.write_str("persistance/aggregate-json-value"),
            Self::InvalidDecimal => out.write_str("Invalid decimal value"),
        }
    }
}

impl std::error::Error for Error {}

/// Convert a keyword or symbol spelling (with no initial colon).
pub fn wire_key(named: &str) -> String {
    // Split on the first slash, except that `/` itself is a name.
    let name = named
        .split_once('/')
        .filter(|_| named != "/")
        .map_or(named, |(_, n)| n);
    if let Some(base) = name.strip_suffix('?') {
        if !base.starts_with("is-") {
            return format!("is_{}", base.replace('-', "_"));
        }
        return base.replace('-', "_");
    }
    name.replace('-', "_")
}

/// Normalize typed keys and values. The object and set iteration order is the
/// order supplied by the caller, not a reconstructed hash map order.
pub fn to_wire(value: &EngineValue) -> Result<Value, Error> {
    convert(value, false)
}

/// Normalize and write an engine value as Vis wire JSON.
pub fn json_str(value: &EngineValue) -> Result<String, Error> {
    Ok(canonical_json_str(&to_wire(value)?))
}

/// Counts the bytes of a text that nobody needs.
struct Count(usize);

impl io::Write for Count {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0 = self.0.saturating_add(bytes.len());
        Ok(bytes.len())
    }
    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// The bytes of the JSON text of `value`, without the text itself.
pub fn json_len(value: &(impl Serialize + ?Sized)) -> usize {
    let mut count = Count(0);
    serde_json::to_writer(&mut count, value).map_or(usize::MAX, |()| count.0)
}

/// The bytes of the canonical JSON text of `value`, without the text itself.
pub fn canonical_json_len(value: &(impl Serialize + ?Sized)) -> usize {
    let mut count = Count(0);
    write_canonical(&mut count, value).map_or(usize::MAX, |()| count.0)
}

/// The canonical JSON text of `value`. The keys keep their names and their order.
#[expect(
    clippy::expect_used,
    reason = "as `json!`: only a type that is no JSON fails, and the text is ASCII"
)]
pub fn canonical_json_str(value: &(impl Serialize + ?Sized)) -> String {
    let mut text = Vec::with_capacity(128);
    write_canonical(&mut text, value).expect("the value is JSON");
    String::from_utf8(text).expect("the text is ASCII")
}

fn write_canonical(
    out: &mut impl io::Write,
    value: &(impl Serialize + ?Sized),
) -> serde_json::Result<()> {
    value.serialize(&mut serde_json::Serializer::with_formatter(out, Canonical))
}

/// The wire style: ASCII only, `/` with an escape, and floating values as `wire_double` has them.
struct Canonical;

impl Formatter for Canonical {
    fn write_f32<W: io::Write + ?Sized>(&mut self, out: &mut W, value: f32) -> io::Result<()> {
        // The shortest text of the narrow value, not the digits of its binary64 form.
        let wide = value.to_string().parse().unwrap_or(f64::from(value));
        self.write_f64(out, wide)
    }

    fn write_f64<W: io::Write + ?Sized>(&mut self, out: &mut W, value: f64) -> io::Result<()> {
        out.write_all(wire_double(value).as_bytes())
    }

    fn write_number_str<W: io::Write + ?Sized>(
        &mut self,
        out: &mut W,
        text: &str,
    ) -> io::Result<()> {
        // Preserve arbitrary precision integers. Format binary64 decimals in the wire style;
        // an out-of-range JSON decimal retains its exact text.
        if text.contains(['.', 'e', 'E'])
            && let Some(value) = text.parse().ok().filter(|value: &f64| value.is_finite())
        {
            return self.write_f64(out, value);
        }
        out.write_all(text.as_bytes())
    }

    fn write_string_fragment<W: io::Write + ?Sized>(
        &mut self,
        out: &mut W,
        text: &str,
    ) -> io::Result<()> {
        write_escaped(&mut Text(out), text, false).map_err(io::Error::other)
    }

    fn write_raw_fragment<W: io::Write + ?Sized>(
        &mut self,
        out: &mut W,
        text: &str,
    ) -> io::Result<()> {
        let value: Value = serde_json::from_str(text)?;
        out.write_all(canonical_json_str(&value).as_bytes())
    }
}

/// Takes text for a writer of bytes.
struct Text<'a, W: ?Sized>(&'a mut W);

impl<W: io::Write + ?Sized> Write for Text<'_, W> {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        self.0.write_all(text.as_bytes()).map_err(|_| fmt::Error)
    }
}

/// A plain JSON value that writes the keys of each object in order.
#[derive(Clone, Copy, Debug)]
pub struct Ordered<T>(pub T);

impl<T: Borrow<Value>> Serialize for Ordered<T> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        match self.0.borrow() {
            Value::Array(items) => out.collect_seq(items.iter().map(Ordered)),
            Value::Object(map) => {
                out.collect_map(in_order(map).into_iter().map(|(k, v)| (k, Ordered(v))))
            }
            plain @ (Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_)) => {
                plain.serialize(out)
            }
        }
    }
}

fn in_order(map: &Map<String, Value>) -> Vec<(&String, &Value)> {
    let mut entries: Vec<_> = map.iter().collect();
    entries.sort_by(|(a, _), (b, _)| utf16_cmp(a, b));
    entries
}

/// Sort object keys throughout a plain JSON value. Arrays retain their order;
/// JSON does not tell a set from an array. Use `ordered_engine_json_str` for typed sets.
pub fn ordered_json_str(value: &Value) -> String {
    canonical_json_str(&Ordered(value))
}

/// Sort typed set members by their canonical JSON, as well as object keys.
pub fn ordered_engine_json_str(value: &EngineValue) -> Result<String, Error> {
    Ok(ordered_json_str(&convert(value, true)?))
}

/// Write canonical TEXT for SQLite aggregate identifiers (even string values
/// include JSON quotes). This does not apply the gateway's key rules.
pub fn aggregate_json_str(value: &EngineValue) -> Result<String, Error> {
    let mut out = String::new();
    write_aggregate(&mut out, value)?;
    Ok(out)
}

/// Parse a JSON value, with no key conversion. Blank or malformed text is absent.
pub fn parse_json(text: &str) -> Option<Value> {
    serde_json::from_str(text).ok()
}

fn key_spelling(key: &Key, wire: bool) -> String {
    match key {
        Key::Named(name) if wire => wire_key(name),
        Key::String(s) | Key::Named(s) | Key::Other(s) => s.clone(),
        Key::Null => "null".into(),
    }
}

fn convert(value: &EngineValue, ordered: bool) -> Result<Value, Error> {
    let children = |items: &[EngineValue]| {
        items
            .iter()
            .map(|v| convert(v, ordered))
            .collect::<Result<Vec<_>, _>>()
    };
    Ok(match value {
        EngineValue::Json(v) => v.clone(),
        EngineValue::Map(entries) => {
            let mut out = Map::with_capacity(entries.len());
            for (key, value) in entries {
                let key = key_spelling(key, true);
                if out.contains_key(&key) {
                    return Err(Error::KeyCollision(key));
                }
                out.insert(key, convert(value, ordered)?);
            }
            Value::Object(out)
        }
        EngineValue::Set(items) if ordered => {
            let mut items: Vec<_> = children(items)?
                .into_iter()
                .map(|v| (ordered_json_str(&v), v))
                .collect();
            items.sort_by(|(a, _), (b, _)| utf16_cmp(a, b));
            Value::Array(items.into_iter().map(|(_, v)| v).collect())
        }
        EngineValue::Array(items) | EngineValue::Set(items) => Value::Array(children(items)?),
        EngineValue::Named(s) | EngineValue::Text(s) => Value::String(s.clone()),
        EngineValue::EpochMillis(ms) => Value::from(*ms),
        EngineValue::F64(v) | EngineValue::Approximate(v) => float_value(*v),
        EngineValue::F32(v) if v.is_finite() => {
            wire_single(*v).parse().map_or(Value::Null, float_value)
        }
        EngineValue::F32(_) => Value::Null,
        EngineValue::Decimal(text) => Number::from_str(text)
            .map_err(|_| Error::InvalidDecimal)?
            .as_f64()
            .map_or(Value::Null, float_value),
    })
}

fn float_value(v: f64) -> Value {
    Number::from_f64(v).map_or(Value::Null, Value::Number)
}

fn wire_single(v: f32) -> String {
    wire_float(format!("{v:e}"), || format!("{v:.1e}"))
}

fn write_aggregate(out: &mut String, value: &EngineValue) -> Result<(), Error> {
    match value {
        EngineValue::Json(v) => {
            write_value(out, v).map_err(|_| Error::AggregateValue)?;
        }
        EngineValue::Map(entries) => {
            let mut entries: Vec<_> = entries
                .iter()
                .map(|(key, value)| (key_spelling(key, false), value))
                .collect();
            entries.sort_by(|(a, _), (b, _)| utf16_cmp(a, b));
            if let Some(pair) = entries.windows(2).find(|p| p[0].0 == p[1].0) {
                return Err(Error::AggregateKeyConflict(pair[0].0.clone()));
            }
            out.push('{');
            for (i, (key, value)) in entries.into_iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                write_string(out, &key).map_err(|_| Error::AggregateValue)?;
                out.push(':');
                write_aggregate(out, value)?;
            }
            out.push('}');
        }
        EngineValue::Array(items) => {
            out.push('[');
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                write_aggregate(out, item)?;
            }
            out.push(']');
        }
        EngineValue::Set(items) => {
            let mut items = items
                .iter()
                .map(aggregate_json_str)
                .collect::<Result<Vec<_>, _>>()?;
            items.sort_by(|a, b| utf16_cmp(a, b));
            out.push('[');
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                out.push_str(item);
            }
            out.push(']');
        }
        EngineValue::Named(s) | EngineValue::Text(s) => {
            write_string(out, s).map_err(|_| Error::AggregateValue)?;
        }
        EngineValue::F64(v) if v.is_finite() => out.push_str(&wire_double(*v)),
        EngineValue::F32(v) if v.is_finite() => out.push_str(&wire_single(*v)),
        EngineValue::Decimal(text) if Number::from_str(text).is_ok() => out.push_str(text),
        _ => return Err(Error::AggregateValue),
    }
    Ok(())
}

/// Compare by UTF-16 code units. UTF-8 bytes give the same order, except that a
/// surrogate pair (lead byte F0 or higher) sorts before U+E000 to U+FFFF (EE or EF).
pub fn utf16_cmp(a: &str, b: &str) -> Ordering {
    let (a, b) = (a.as_bytes(), b.as_bytes());
    match a.iter().zip(b).find(|(a, b)| a != b) {
        None => a.len().cmp(&b.len()),
        Some((a, b)) if *a >= 0xee && *b >= 0xee && (*a >= 0xf0) != (*b >= 0xf0) => b.cmp(a),
        Some((a, b)) => a.cmp(b),
    }
}

fn wire_double(v: f64) -> String {
    wire_float(format!("{v:e}"), || format!("{v:.1e}"))
}

// Use plain form for exponents -3..=6 and scientific form elsewhere.
// A floating value always has a decimal point and at least one decimal digit.
fn wire_float(shortest: String, two_digit: impl FnOnce() -> String) -> String {
    // LowerExp always has a decimal exponent.
    let Some((mantissa, exponent)) = shortest
        .split_once('e')
        .and_then(|(mantissa, exponent)| Some((mantissa, exponent.parse::<i32>().ok()?)))
    else {
        return shortest;
    };
    if !(-3..=6).contains(&exponent) {
        let mut text = if mantissa.contains('.') {
            shortest
        } else {
            two_digit()
        };
        text.make_ascii_uppercase();
        return text;
    }
    let (negative, mantissa) = mantissa
        .strip_prefix('-')
        .map_or((false, mantissa), |s| (true, s));
    let digits = mantissa.replace('.', "");
    let mut out = if negative {
        String::from("-")
    } else {
        String::new()
    };
    let point = exponent + 1;
    if point <= 0 {
        out.push_str("0.");
        out.extend(std::iter::repeat_n('0', (-point) as usize));
        out.push_str(&digits);
    } else if point as usize >= digits.len() {
        out.push_str(&digits);
        out.extend(std::iter::repeat_n('0', point as usize - digits.len()));
        out.push_str(".0");
    } else {
        let (left, right) = digits.split_at(point as usize);
        out.push_str(left);
        out.push('.');
        out.push_str(right);
    }
    out
}

/// Write a plain value of an aggregate identifier, with the keys of each object in order.
fn write_value(out: &mut String, value: &Value) -> fmt::Result {
    match value {
        Value::Null => out.write_str("null"),
        Value::Bool(v) => out.write_str(if *v { "true" } else { "false" }),
        Value::Number(v) => {
            let text = v.as_str();
            if text.contains(['.', 'e', 'E'])
                && let Some(n) = v.as_f64()
            {
                return out.write_str(&wire_double(n));
            }
            out.write_str(text)
        }
        Value::String(v) => write_string(out, v),
        Value::Array(items) => {
            out.write_char('[')?;
            for (i, v) in items.iter().enumerate() {
                if i > 0 {
                    out.write_char(',')?;
                }
                write_value(out, v)?;
            }
            out.write_char(']')
        }
        Value::Object(map) => {
            out.write_char('{')?;
            for (i, (k, v)) in in_order(map).into_iter().enumerate() {
                if i > 0 {
                    out.write_char(',')?;
                }
                write_string(out, k)?;
                out.write_char(':')?;
                write_value(out, v)?;
            }
            out.write_char('}')
        }
    }
}

/// Write a text of an aggregate identifier.
fn write_string(out: &mut String, text: &str) -> fmt::Result {
    out.write_char('"')?;
    write_escaped(out, text, true)?;
    out.write_char('"')
}

fn write_escaped(out: &mut impl Write, text: &str, aggregate: bool) -> fmt::Result {
    // `text` up to `start` is written, and up to `next` it needs no escape.
    let (mut start, mut next) = (0, 0);
    while let Some((at, c)) = next_special(text, next) {
        next = at.saturating_add(c.len_utf8());
        let escape = match c {
            '"' => "\\\"",
            '\\' => "\\\\",
            '/' if !aggregate => "\\/",
            '\u{8}' => "\\b",
            '\u{c}' => "\\f",
            '\n' => "\\n",
            '\r' => "\\r",
            '\t' => "\\t",
            c if c < ' '
                || (!aggregate && !c.is_ascii())
                || matches!(c, '\u{2028}' | '\u{2029}') =>
            {
                out.write_str(text.get(start..at).unwrap_or_default())?;
                for unit in c.encode_utf16(&mut [0; 2]) {
                    write_unit(out, *unit)?;
                }
                start = next;
                continue;
            }
            _ => continue,
        };
        out.write_str(text.get(start..at).unwrap_or_default())?;
        out.write_str(escape)?;
        start = next;
    }
    out.write_str(text.get(start..).unwrap_or_default())
}

/// Write `\uXXXX`.
fn write_unit(out: &mut impl Write, unit: u16) -> fmt::Result {
    out.write_str("\\u")?;
    [12, 8, 4, 0].into_iter().try_for_each(|shift| {
        out.write_char(char::from_digit(u32::from(unit >> shift & 0xf), 16).unwrap_or('0'))
    })
}

/// The first character of `text` from `from` that some writer escapes, and its position.
/// Most text has none for a long way, so this reads eight bytes at a time.
fn next_special(text: &str, from: usize) -> Option<(usize, char)> {
    let (words, tail) = text.as_bytes().get(from..)?.as_chunks::<8>();
    let whole = words
        .iter()
        .take_while(|word| !has_special(u64::from_le_bytes(**word)))
        .count();
    let rest = words.get(whole).map_or(tail, |word| word.as_slice());
    let inside = rest
        .iter()
        .position(|byte| matches!(byte, b'"' | b'\\' | b'/' | ..b' ' | 0x80..))?;
    let at = from
        .saturating_add(whole.saturating_mul(8))
        .saturating_add(inside);
    Some((at, text.get(at..)?.chars().next()?))
}

/// True when one of the eight bytes is a quote, a backslash, a slash, a control byte or not ASCII.
const fn has_special(word: u64) -> bool {
    const ONES: u64 = u64::from_le_bytes([1; 8]);
    const HIGH: u64 = u64::from_le_bytes([0x80; 8]);
    // The high bit of a byte is set when the byte is below `limit`, which is at most 0x80.
    const fn below(word: u64, limit: u64) -> u64 {
        word.wrapping_sub(ONES.wrapping_mul(limit)) & !word
    }
    const fn is(word: u64, byte: u64) -> u64 {
        below(word ^ ONES.wrapping_mul(byte), 1)
    }
    (word | below(word, 0x20) | is(word, 0x22) | is(word, 0x5c) | is(word, 0x2f)) & HIGH != 0
}

#[cfg(test)]
mod tests {
    use super::{Ordered, aggregate_json_str, canonical_json_str, utf16_cmp};
    use serde::Serialize;
    use serde_json::{Value, json};
    use std::collections::BTreeMap;

    #[test]
    fn a_typed_value_has_the_text_of_its_json() {
        #[derive(Serialize)]
        struct Row<'a> {
            narrow: f32,
            wide: [f64; 4],
            none: Option<u8>,
            keys: BTreeMap<i64, char>,
            tree: &'a Value,
            sorted: Ordered<&'a Value>,
        }
        let tree = json!({"é/": [1.50, 9_007_199_254_740_993_i64], "a": {"c": null, "b": "\n"}});
        let row = Row {
            narrow: 0.1,
            wide: [1e7, -0.001, 3.0, f64::NAN],
            none: None,
            keys: [(-1, '/')].into(),
            tree: &tree,
            sorted: Ordered(&tree),
        };
        assert_eq!(
            canonical_json_str(&row),
            concat!(
                r#"{"narrow":0.1,"wide":[1.0E7,-0.001,3.0,null],"none":null,"keys":{"-1":"\/"},"#,
                r#""tree":{"\u00e9\/":[1.5,9007199254740993],"a":{"c":null,"b":"\n"}},"#,
                r#""sorted":{"a":{"b":"\n","c":null},"\u00e9\/":[1.5,9007199254740993]}}"#
            )
        );
    }

    #[test]
    fn each_character_is_escaped_at_each_place_of_a_word() {
        let marks = (0..0x100)
            .chain([
                0x7ff, 0x800, 0x2027, 0x2028, 0x2029, 0x202a, 0xffff, 0x1_f600,
            ])
            .filter_map(char::from_u32);
        for mark in marks {
            for before in 0..17 {
                let text = format!("{}{mark}{mark}ab{mark}", "x".repeat(before));
                let wire = canonical_json_str(&Value::from(text.as_str()));
                assert_eq!(serde_json::from_str::<String>(&wire).unwrap(), text);
                assert!(wire.bytes().all(|byte| (b' '..=0x7f).contains(&byte)));
                assert_eq!(wire.matches('/').count(), wire.matches("\\/").count());
                let stored = aggregate_json_str(&Value::from(text.as_str()).into()).unwrap();
                assert_eq!(serde_json::from_str::<String>(&stored).unwrap(), text);
                let is_plain = mark >= ' ' && !['"', '\\', '\u{2028}', '\u{2029}'].contains(&mark);
                assert_eq!(stored == format!("\"{text}\""), is_plain, "{mark:?}");
            }
        }
        assert_eq!(
            canonical_json_str(&Value::from("ł/😀\u{1}")),
            r#""\u0142\/\ud83d\ude00\u0001""#
        );
    }

    #[test]
    fn utf16_order_from_utf8_bytes() {
        let marks = [
            "",
            "\0",
            "a",
            "é",
            "\u{7ff}",
            "\u{800}",
            "中",
            "\u{d7ff}",
            "\u{e000}",
            "\u{efff}",
            "\u{f000}",
            "\u{ffff}",
            "\u{10000}",
            "😀",
            "\u{40000}",
            "\u{10ffff}",
        ];
        let words: Vec<String> = marks
            .iter()
            .flat_map(|a| marks.iter().map(move |b| format!("{a}{b}")))
            .collect();
        for a in &words {
            for b in &words {
                let units = a.encode_utf16().cmp(b.encode_utf16());
                assert_eq!(utf16_cmp(a, b), units, "{a:?} {b:?}");
            }
        }
    }
}
