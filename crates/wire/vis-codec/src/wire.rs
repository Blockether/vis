//! Vis wire JSON dialects. Plain JSON objects keep their supplied order.

use crate::json::{self, Style};
use serde::{Serialize, Serializer};
use serde_json::{Map, Value};
use std::{borrow::Borrow, cmp::Ordering};

/// The bytes of the JSON text of `value`, without the text itself.
pub fn json_len(value: &(impl Serialize + ?Sized)) -> usize {
    json::length(value, Style::Plain)
}

/// The bytes of the canonical JSON text of `value`, without the text itself.
pub fn canonical_json_len(value: &(impl Serialize + ?Sized)) -> usize {
    json::length(value, Style::Canonical)
}

/// The canonical JSON text of `value`: ASCII only, `/` with an escape, and floating values as
/// `wire_double` has them. The keys keep their names and their order.
#[expect(
    clippy::expect_used,
    reason = "as `json!`: only a type that is no JSON fails"
)]
pub fn canonical_json_str(value: &(impl Serialize + ?Sized)) -> String {
    json::canonical(value).expect("the value is JSON")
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

/// The canonical JSON text of `value`, with the keys of each object in order.
pub fn ordered_json_str(value: &Value) -> String {
    canonical_json_str(&Ordered(value))
}

/// Parse a JSON value. Blank or malformed text is absent.
pub fn parse_json(text: &str) -> Option<Value> {
    serde_json::from_str(text).ok()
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

// Use plain form for exponents -3..=6 and scientific form elsewhere.
// A floating value always has a decimal point and at least one decimal digit.
pub(crate) fn wire_double(v: f64) -> String {
    let shortest = format!("{v:e}");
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
            format!("{v:.1e}")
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

#[cfg(test)]
mod tests {
    use super::{Ordered, canonical_json_str, utf16_cmp};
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
                let is_plain = mark.is_ascii() && mark >= ' ' && !['"', '\\', '/'].contains(&mark);
                assert_eq!(wire == format!("\"{text}\""), is_plain, "{mark:?}");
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
