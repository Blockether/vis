//! Validate worker media declarations without reading a file or fetching a URL.

use super::contracts;
use serde_json::{Value, json};
use vis_codec::base64::{base64_decode, base64_encode};

const VIEW: &str = "view";
const PICTURE: &str = "picture";
const MEDIA: &str = "media";

struct Rule<'a> {
    name: &'a str,
    view: &'a Value,
    definition: &'a Value,
    types: Vec<&'a str>,
}

impl<'a> Rule<'a> {
    fn new(name: &'a str) -> Option<Self> {
        let view = contracts::document(VIEW)?;
        let definition = view.pointer("/$defs")?.get(name)?;
        let types = definition
            .pointer("/properties/media_type/enum")?
            .as_array()?
            .iter()
            .filter_map(Value::as_str)
            .collect();
        Some(Self {
            name,
            view,
            definition,
            types,
        })
    }

    fn fault(&self, table: &str, code: &str, fields: &Value) -> String {
        let template = self
            .view
            .get(table)
            .and_then(|v| v.get(code))
            .and_then(Value::as_str);
        match (template, fields.as_object()) {
            (Some(template), Some(fields)) => contracts::render(template, fields),
            _ => "Invalid media declaration.".into(),
        }
    }

    fn error(&self, code: &str, fields: &Value) -> String {
        self.fault("x-vis-media-errors", code, fields)
    }

    fn picture_error(&self, code: &str, fields: &Value) -> String {
        self.fault("x-vis-picture-errors", code, fields)
    }

    fn source(&self, field: &str) -> &str {
        self.definition
            .get("x-vis-source")
            .and_then(|v| v.get(field))
            .and_then(Value::as_str)
            .unwrap_or_default()
    }

    fn char_limit(&self) -> usize {
        self.definition
            .pointer("/properties/data/maxLength")
            .and_then(Value::as_u64)
            .and_then(|n| usize::try_from(n).ok())
            .unwrap_or_default()
    }

    fn magic(&self, bytes: &[u8], media_type: &str) -> bool {
        self.definition
            .get("x-vis-magic")
            .and_then(|v| v.get(media_type))
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .filter_map(Value::as_array)
            .any(|parts| !parts.is_empty() && parts.iter().all(|part| magic_part(part, bytes)))
    }

    fn raw<'b>(&self, request: &'b Value) -> Result<(&'b str, Vec<u8>), String> {
        let wrong = || self.source("input_type").to_owned();
        // The worker has no authorized path reader. Only accept explicitly tagged bytes.
        if request.get("path").is_some() {
            return Err(wrong());
        }
        let data = request
            .get("data")
            .and_then(Value::as_object)
            .filter(|map| map.len() == 1)
            .and_then(|map| map.get("__vis_bytes__"))
            .and_then(Value::as_str)
            .ok_or_else(wrong)?;
        let limit = self.char_limit().saturating_div(4).saturating_mul(3);
        let digits = data.trim_end_matches('=').len();
        let size = digits.saturating_mul(3).saturating_div(4);
        if size > limit {
            return Err(contracts::render(
                self.source("bytes_limit"),
                &serde_json::Map::from_iter([
                    ("size".into(), json!(size)),
                    ("limit".into(), json!(limit)),
                ]),
            ));
        }
        Ok((data, base64_decode(data).ok_or_else(wrong)?))
    }

    fn requested<'b>(&self, request: &'b Value) -> Result<Option<&'b str>, String> {
        let given = request.get("media_type").filter(|v| !v.is_null());
        given
            .map(|given| {
                given
                    .as_str()
                    .filter(|kind| self.types.contains(kind))
                    .ok_or_else(|| self.error("type", &json!({"types": self.types.join(", ")})))
            })
            .transpose()
    }

    fn unknown(&self) -> String {
        self.error(
            "unknown_magic",
            &json!({"rule": self.source("error_name"), "types": self.types.join(", ")}),
        )
    }
}

/// One `{offset, hex}` part of a magic number rule matches the bytes.
fn magic_part(part: &Value, bytes: &[u8]) -> bool {
    let Some(offset) = part
        .get("offset")
        .and_then(Value::as_u64)
        .and_then(|n| usize::try_from(n).ok())
    else {
        return false;
    };
    let Some(hex) = part.get("hex").and_then(Value::as_str) else {
        return false;
    };
    let Some(bytes) = bytes.get(offset..) else {
        return false;
    };
    let (pairs, rest) = hex.as_bytes().as_chunks::<2>();
    let same = |(pair, byte): (&[u8; 2], &u8)| {
        std::str::from_utf8(pair)
            .ok()
            .and_then(|hex| u8::from_str_radix(hex, 16).ok())
            == Some(*byte)
    };
    !pairs.is_empty()
        && rest.is_empty()
        && bytes.len() >= pairs.len()
        && pairs.iter().zip(bytes).all(same)
}

fn integer(data: &[u8], offset: usize, len: usize, big: bool) -> Option<u32> {
    let bytes = data.get(offset..offset.checked_add(len)?)?;
    if big {
        Some(
            bytes
                .iter()
                .fold(0, |acc, byte| (acc << 8) | u32::from(*byte)),
        )
    } else {
        Some(
            bytes
                .iter()
                .rev()
                .fold(0, |acc, byte| (acc << 8) | u32::from(*byte)),
        )
    }
}

fn jpeg(data: &[u8]) -> Option<(u32, u32)> {
    let mut at = 2usize;
    loop {
        let [0xff, marker, _, _, ..] = data.get(at..)? else {
            return None;
        };
        match marker {
            0xff => at = at.checked_add(1)?,
            1 | 0xd0..=0xd9 => at = at.checked_add(2)?,
            0xc0..=0xc3 | 0xc5..=0xc7 | 0xc9..=0xcb | 0xcd..=0xcf => {
                return Some((
                    integer(data, at.checked_add(7)?, 2, true)?,
                    integer(data, at.checked_add(5)?, 2, true)?,
                ));
            }
            _ => {
                let size = integer(data, at.checked_add(2)?, 2, true)?;
                at = at
                    .checked_add(2)?
                    .checked_add(usize::try_from(size).ok()?)?;
            }
        }
    }
}

fn dimensions(data: &[u8], kind: &str) -> Option<(u32, u32)> {
    match kind {
        "image/png" if data.get(12..16)? == b"IHDR" => {
            Some((integer(data, 16, 4, true)?, integer(data, 20, 4, true)?))
        }
        "image/gif" => Some((integer(data, 6, 2, false)?, integer(data, 8, 2, false)?)),
        "image/jpeg" => jpeg(data),
        "image/webp" => match data.get(12..16)? {
            b"VP8 " => Some((
                integer(data, 26, 2, false)? & 0x3fff,
                integer(data, 28, 2, false)? & 0x3fff,
            )),
            b"VP8L" => {
                let bits = integer(data, 21, 4, false)?;
                Some((
                    (bits & 0x3fff).saturating_add(1),
                    ((bits >> 14) & 0x3fff).saturating_add(1),
                ))
            }
            b"VP8X" => Some((
                integer(data, 24, 3, false)?.saturating_add(1),
                integer(data, 27, 3, false)?.saturating_add(1),
            )),
            _ => None,
        },
        _ => None,
    }
}

// The decoder accepts missing padding and ignores unused bits in the last digit.
// Only the final partial group can differ from the canonical encoding.
fn canonical_data(encoded: &str, bytes: &[u8]) -> String {
    let (whole, tail) = bytes.as_chunks::<3>();
    if tail.is_empty() {
        return encoded.to_owned();
    }
    let Some((prefix, _)) = encoded.split_at_checked(whole.len().saturating_mul(4)) else {
        return base64_encode(bytes);
    };
    let mut result = String::with_capacity(prefix.len().saturating_add(4));
    result.push_str(prefix);
    result.push_str(&base64_encode(tail));
    result
}

/// A picture object: check its type, data size and declared dimensions.
fn declared_picture(rule: &Rule<'_>, value: &Value) -> Result<Value, String> {
    let fields = value
        .as_object()
        .ok_or_else(|| "Give a picture object.".to_owned())?;
    let Some(kind) = value
        .get("media_type")
        .and_then(Value::as_str)
        .filter(|kind| rule.types.contains(kind))
    else {
        let mut types = rule.types.clone();
        types.sort_unstable();
        return Err(rule.picture_error(
            "type",
            &json!({"subject":"a picture ", "types":types.join(", ")}),
        ));
    };
    let encoded = value
        .get("data")
        .and_then(Value::as_str)
        .ok_or_else(|| rule.picture_error("base64", &json!({"subject":"picture "})))?;
    let limit = rule.char_limit();
    let count = encoded.encode_utf16().count();
    if count > limit {
        return Err(rule.picture_error(
            "data_limit",
            &json!({"subject":"picture ", "count":count, "limit":limit}),
        ));
    }
    let bytes = base64_decode(encoded)
        .ok_or_else(|| rule.picture_error("base64", &json!({"subject":"picture "})))?;
    let (width, height) = checked_dimensions(rule, &bytes, kind)?;
    let declared = |name| value.get(name).filter(|v| !v.is_null());
    let (given_width, given_height) = (declared("width"), declared("height"));
    if given_width.is_some_and(|v| v.as_f64() != Some(f64::from(width)))
        || given_height.is_some_and(|v| v.as_f64() != Some(f64::from(height)))
    {
        let none = json!("None");
        return Err(rule.picture_error("declared_size", &json!({
            "given_width":given_width.unwrap_or(&none), "given_height":given_height.unwrap_or(&none), "width":width, "height":height,
        })));
    }
    let mut fields = fields.clone();
    fields.insert("width".into(), json!(width));
    fields.insert("height".into(), json!(height));
    Ok(Value::Object(fields))
}

/// Tagged bytes: find the type from the magic number and read the dimensions.
fn raw_picture(rule: &Rule<'_>, request: &Value) -> Result<Value, String> {
    let (encoded, bytes) = rule.raw(request)?;
    let found = rule
        .types
        .iter()
        .copied()
        .find(|kind| rule.magic(&bytes, kind));
    if truthy(request.get("type_only")) {
        return Ok(found.map_or(Value::Null, |kind| json!({"media_type":kind})));
    }
    let requested = rule.requested(request)?;
    let kind = found.ok_or_else(|| rule.unknown())?;
    if let Some(requested) = requested.filter(|requested| *requested != kind) {
        return Err(rule.error(
            "picture_type",
            &json!({"found":kind, "media_type":requested}),
        ));
    }
    let (width, height) = checked_dimensions(rule, &bytes, kind)?;
    Ok(Value::Object(serde_json::Map::from_iter([
        ("media_type".into(), kind.into()),
        ("width".into(), width.into()),
        ("height".into(), height.into()),
        ("data".into(), canonical_data(encoded, &bytes).into()),
    ])))
}

fn picture(rule: &Rule<'_>, request: &Value) -> Result<Value, String> {
    let mut result = match request.get("picture").filter(|v| !v.is_null()) {
        Some(value) => declared_picture(rule, value)?,
        None => raw_picture(rule, request)?,
    };
    let Some(canvas) = request.get("canvas").filter(|v| !v.is_null()) else {
        return Ok(result);
    };
    let fields = result
        .as_object_mut()
        .ok_or_else(|| "Give a canvas picture.".to_owned())?;
    for key in ["alt", "fit"] {
        if let Some(value) = canvas.get(key) {
            fields.insert(key.into(), value.clone());
        }
    }
    let issues = contracts::problems(VIEW, "canvas_picture_declaration", &result)?;
    if !issues.is_empty() {
        return Err(format!(
            "invalid view.canvas_picture_declaration contract: {}",
            issues.join("; ")
        ));
    }
    Ok(result)
}

fn truthy(value: Option<&Value>) -> bool {
    !matches!(value, None | Some(Value::Null | Value::Bool(false)))
}

fn checked_dimensions(rule: &Rule<'_>, bytes: &[u8], kind: &str) -> Result<(u32, u32), String> {
    if !rule.magic(bytes, kind) {
        return Err(rule.picture_error("magic", &json!({"subject":"picture ", "media_type":kind})));
    }
    let (width, height) = dimensions(bytes, kind)
        .filter(|(w, h)| *w != 0 && *h != 0)
        .ok_or_else(|| rule.picture_error("size_missing", &json!({})))?;
    let limit = rule
        .definition
        .get("x-vis-max-pixels")
        .and_then(Value::as_u64)
        .unwrap_or_default();
    if u64::from(width).saturating_mul(u64::from(height)) > limit {
        return Err(rule.picture_error(
            "pixel_limit",
            &json!({"width":width,"height":height,"limit":limit}),
        ));
    }
    Ok((width, height))
}

fn kind_of(media_type: &str) -> &str {
    media_type.split_once('/').map_or("", |(kind, _)| kind)
}

fn media(rule: &Rule<'_>, request: &Value) -> Result<Value, String> {
    let requested = rule.requested(request)?;
    let explicit = request.get("kind").filter(|v| !v.is_null());
    let kind = explicit.and_then(Value::as_str).or_else(|| {
        if explicit.is_none() {
            requested.map(kind_of)
        } else {
            None
        }
    });
    if let Some(url) = request
        .get("url")
        .and_then(Value::as_str)
        .filter(|url| url.starts_with("https://") || url.starts_with("http://"))
    {
        let kind = explicit
            .cloned()
            .or_else(|| kind.map(|kind| json!(kind)))
            .ok_or_else(|| rule.error("url_kind", &json!({})))?;
        let mut value =
            serde_json::Map::from_iter([("kind".into(), kind), ("url".into(), json!(url))]);
        if let Some(requested) = requested {
            value.insert("media_type".into(), json!(requested));
        }
        return Ok(Value::Object(value));
    }
    let (encoded, bytes) = rule.raw(request)?;
    let found = if let Some(requested) = requested {
        if !rule.magic(&bytes, requested) {
            return Err(rule.error("media_magic", &json!({"media_type":requested})));
        }
        requested
    } else {
        let mut matches = Vec::new();
        for group in ["audio", "video"] {
            if (explicit.is_none() || kind == Some(group))
                && let Some(found) = rule
                    .types
                    .iter()
                    .copied()
                    .find(|ty| kind_of(ty) == group && rule.magic(&bytes, ty))
            {
                matches.push(found);
            }
        }
        match matches.as_slice() {
            [found] => *found,
            [] => return Err(rule.unknown()),
            _ => return Err(rule.error("ambiguous", &json!({"matches":matches.join(" or ")}))),
        }
    };
    let found_kind = kind_of(found);
    if kind.is_some_and(|kind| kind != found_kind) || (explicit.is_some() && kind.is_none()) {
        let kind = explicit.cloned().or_else(|| kind.map(|v| json!(v)));
        return Err(rule.error("kind", &json!({"media_type":found,"kind":kind})));
    }
    Ok(Value::Object(serde_json::Map::from_iter([
        ("kind".into(), found_kind.into()),
        ("media_type".into(), found.into()),
        ("data".into(), canonical_data(encoded, &bytes).into()),
    ])))
}

pub(in crate::host) fn reply(rule: &str, request: &Value) -> Result<Value, String> {
    if !matches!(rule, PICTURE | MEDIA) {
        return Err("Give the picture or media rule.".into());
    }
    let rule = Rule::new(rule).ok_or_else(|| "The media contract is not available.".to_owned())?;
    match rule.name {
        PICTURE => picture(&rule, request),
        _ => media(&rule, request),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decoded_data_uses_canonical_padding_and_tail_bits() {
        for input in ["", "YWJj", "YWJjZA", "YWJjZB==", "YWJjZGX", "YWJjZGU="] {
            let bytes = base64_decode(input).unwrap();
            assert_eq!(canonical_data(input, &bytes), base64_encode(&bytes));
        }
    }

    #[test]
    fn pinned_media_requests_match_without_io() {
        let tests: Value = serde_json::from_str(include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../../contract/fixtures/ui-media.json"
        )))
        .unwrap();
        for case in tests["cases"].as_array().unwrap() {
            let name = case["name"].as_str().unwrap();
            let rule = case["rule"].as_str().unwrap();
            let mut request = case["request"].clone();
            let fields = request.as_object_mut().unwrap();
            if let Some(data) = fields.get("data").and_then(Value::as_str) {
                fields.insert("data".into(), json!({"__vis_bytes__":data}));
            }
            if let Some(count) = fields.remove("repeat_bytes").and_then(|n| n.as_u64()) {
                fields.insert("data".into(), json!({"__vis_bytes__":base64_encode(&vec![0; usize::try_from(count).unwrap()])}));
            }
            let result = reply(rule, &request);
            let expected = &case["expect"];
            if let Some(value) = expected.get("value") {
                assert_eq!(result, Ok(value.clone()), "{name}");
                // The pinned service schema describes object replies, not the null probe miss.
                if !value.is_null() {
                    vis_testkit::assert_schema(
                        "extension-host",
                        "ui_media_service",
                        &json!({"payload":[rule,request],"result":value}),
                    );
                }
            } else if let Some(message) = expected.pointer("/error/message").and_then(Value::as_str)
            {
                assert_eq!(result.unwrap_err(), message, "{name}");
            } else {
                let prefix = expected
                    .pointer("/error/message_prefix")
                    .and_then(Value::as_str)
                    .unwrap();
                assert!(result.unwrap_err().starts_with(prefix), "{name}");
            }
        }
        assert_eq!(
            reply("picture", &json!({"path":"/image.gif"})).unwrap_err(),
            "a picture is bytes or a file path"
        );
        assert_eq!(
            reply("media", &json!({"data":"494433"})).unwrap_err(),
            "media is bytes, a file path or a web address"
        );
    }
}
