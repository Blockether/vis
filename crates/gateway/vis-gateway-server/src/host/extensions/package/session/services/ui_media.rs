//! Validate worker media declarations without reading a file or fetching a URL.

use super::contracts::{self, render};
use crate::host::extensions::package::gateway_call::given;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{collections::BTreeMap, sync::LazyLock};
use vis_codec::base64::{base64_decode, base64_encode};
use vis_contract::open::or_default;

/// The parts of `view.json` that describe pictures and media.
#[derive(Deserialize)]
struct Contract {
    #[serde(rename = "$defs")]
    rules: Rules,
    #[serde(rename = "x-vis-media-errors")]
    media_errors: MediaErrors,
    #[serde(rename = "x-vis-picture-errors")]
    picture_errors: PictureErrors,
}

#[derive(Deserialize)]
struct Rules {
    picture: Rule,
    media: Rule,
}

#[derive(Deserialize)]
struct Rule {
    properties: Properties,
    #[serde(rename = "x-vis-source")]
    source: Source,
    /// The first bytes of each media type. The data matches one of the lists.
    #[serde(rename = "x-vis-magic")]
    magic: BTreeMap<String, Vec<Vec<MagicPart>>>,
    #[serde(rename = "x-vis-max-pixels", default)]
    max_pixels: u64,
}

#[derive(Deserialize)]
struct Properties {
    media_type: MediaTypes,
    data: DataBounds,
}

#[derive(Deserialize)]
struct MediaTypes {
    #[serde(rename = "enum")]
    names: Vec<String>,
}

#[derive(Deserialize)]
struct DataBounds {
    #[serde(rename = "maxLength")]
    max_length: usize,
}

#[derive(Deserialize)]
struct Source {
    input_type: String,
    error_name: String,
    bytes_limit: String,
}

#[derive(Deserialize)]
struct MagicPart {
    offset: usize,
    hex: String,
}

#[derive(Deserialize)]
struct MediaErrors {
    r#type: String,
    media_magic: String,
    unknown_magic: String,
    picture_type: String,
    url_kind: String,
    ambiguous: String,
    kind: String,
}

#[derive(Deserialize)]
struct PictureErrors {
    r#type: String,
    data_limit: String,
    base64: String,
    magic: String,
    size_missing: String,
    pixel_limit: String,
    declared_size: String,
}

static CONTRACT: LazyLock<Contract> = LazyLock::new(|| contracts::document("view"));

/// What a worker asks about a picture or a medium.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(in crate::host) struct Request {
    #[serde(deserialize_with = "given")]
    path: Option<Value>,
    #[serde(deserialize_with = "or_default")]
    data: Option<Tagged>,
    #[serde(deserialize_with = "or_default")]
    url: Option<String>,
    kind: Option<Value>,
    media_type: Option<Value>,
    type_only: Option<Value>,
    picture: Option<Value>,
    canvas: Option<Value>,
}

/// Bytes in the JSON of a worker.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Tagged {
    #[serde(rename = "__vis_bytes__")]
    base64: String,
}

/// A picture that a worker declares. The checks tell what is wrong.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Declared {
    #[serde(deserialize_with = "or_default")]
    media_type: Option<String>,
    #[serde(deserialize_with = "or_default")]
    data: Option<String>,
    width: Option<Value>,
    height: Option<Value>,
}

/// The words of a canvas that go to its picture.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Canvas {
    #[serde(deserialize_with = "given")]
    alt: Option<Value>,
    #[serde(deserialize_with = "given")]
    fit: Option<Value>,
}

impl Rule {
    fn types(&self) -> &[String] {
        &self.properties.media_type.names
    }

    /// The media type of this rule with this name.
    fn named(&self, name: &str) -> Option<&str> {
        let mut types = self.types().iter().map(String::as_str);
        types.find(|kind| *kind == name)
    }

    fn matches(&self, bytes: &[u8], media_type: &str) -> bool {
        let mut lists = self.magic.get(media_type).into_iter().flatten();
        lists.any(|parts| !parts.is_empty() && parts.iter().all(|part| part.matches(bytes)))
    }

    fn raw<'a>(&self, request: &'a Request) -> Result<(&'a str, Vec<u8>), String> {
        let wrong = || self.source.input_type.clone();
        // The worker has no authorized path reader. Only accept explicitly tagged bytes.
        if request.path.is_some() {
            return Err(wrong());
        }
        let data = &request.data.as_ref().ok_or_else(wrong)?.base64;
        let limit = (self.properties.data.max_length / 4).saturating_mul(3);
        let digits = data.trim_end_matches('=').len();
        let size = digits.saturating_mul(3).saturating_div(4);
        if size > limit {
            return Err(render(
                &self.source.bytes_limit,
                &[("size", size.to_string()), ("limit", limit.to_string())],
            ));
        }
        Ok((data, base64_decode(data).ok_or_else(wrong)?))
    }

    fn requested(&self, request: &Request) -> Result<Option<&str>, String> {
        let Some(given) = &request.media_type else {
            return Ok(None);
        };
        let found = given.as_str().and_then(|name| self.named(name));
        found.map(Some).ok_or_else(|| {
            render(
                &CONTRACT.media_errors.r#type,
                &[("types", self.types().join(", "))],
            )
        })
    }

    fn unknown(&self) -> String {
        render(
            &CONTRACT.media_errors.unknown_magic,
            &[
                ("rule", self.source.error_name.clone()),
                ("types", self.types().join(", ")),
            ],
        )
    }
}

impl MagicPart {
    fn matches(&self, bytes: &[u8]) -> bool {
        let Some(bytes) = bytes.get(self.offset..) else {
            return false;
        };
        let (pairs, rest) = self.hex.as_bytes().as_chunks::<2>();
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
fn declared_picture(rule: &Rule, mut value: Value) -> Result<Value, String> {
    let errors = &CONTRACT.picture_errors;
    let declared = Declared::deserialize(&value).unwrap_or_default();
    let fields = value
        .as_object_mut()
        .ok_or_else(|| "Give a picture object.".to_owned())?;
    let subject = ("subject", "picture ".to_owned());
    let media_type = declared.media_type.as_deref();
    let kind = media_type
        .and_then(|name| rule.named(name))
        .ok_or_else(|| {
            let mut types = rule.types().to_vec();
            types.sort_unstable();
            let types = ("types", types.join(", "));
            render(&errors.r#type, &[("subject", "a picture ".into()), types])
        })?;
    let wrong_data = || render(&errors.base64, std::slice::from_ref(&subject));
    let encoded = declared.data.as_deref().ok_or_else(wrong_data)?;
    let limit = rule.properties.data.max_length;
    let count = encoded.encode_utf16().count();
    if count > limit {
        let (count, limit) = (("count", count.to_string()), ("limit", limit.to_string()));
        return Err(render(&errors.data_limit, &[subject, count, limit]));
    }
    let bytes = base64_decode(encoded).ok_or_else(wrong_data)?;
    let (width, height) = checked_dimensions(rule, &bytes, kind)?;
    let same = |given: &Option<Value>, size: u32| {
        given
            .as_ref()
            .is_none_or(|given| given.as_f64() == Some(f64::from(size)))
    };
    if !same(&declared.width, width) || !same(&declared.height, height) {
        let shown = |given: &Option<Value>| {
            let given = given.as_ref();
            given.map_or_else(|| "None".into(), |given| contracts::text(given, ""))
        };
        return Err(render(
            &errors.declared_size,
            &[
                ("given_width", shown(&declared.width)),
                ("given_height", shown(&declared.height)),
                ("width", width.to_string()),
                ("height", height.to_string()),
            ],
        ));
    }
    fields.insert("width".into(), json!(width));
    fields.insert("height".into(), json!(height));
    Ok(value)
}

/// The fields of a View node.
#[derive(Serialize)]
#[serde(untagged)]
pub(in crate::host) enum Fields {
    /// A picture as the worker declared it, or one for a canvas.
    Declared(Value),
    Picture(Picture),
    /// The media type of raw bytes, when the caller asks for nothing else.
    Found(Option<Found>),
    Media(Media),
}

#[derive(Serialize)]
pub(in crate::host) struct Found {
    media_type: &'static str,
}

/// The `picture` of `view.json`.
#[derive(Serialize)]
pub(in crate::host) struct Picture {
    media_type: &'static str,
    width: u32,
    height: u32,
    data: String,
}

/// The `media` of `view.json`: a link, or the data. The kind of a link can be any text, and the
/// contract checks it.
#[derive(Serialize)]
pub(in crate::host) struct Media {
    kind: Value,
    #[serde(skip_serializing_if = "Option::is_none")]
    url: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    media_type: Option<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    data: Option<String>,
}

/// Tagged bytes: find the type from the magic number and read the dimensions.
fn raw_picture(rule: &'static Rule, request: &Request) -> Result<Fields, String> {
    let (encoded, bytes) = rule.raw(request)?;
    let mut types = rule.types().iter().map(String::as_str);
    let found = types.find(|kind| rule.matches(&bytes, kind));
    if !matches!(request.type_only, None | Some(Value::Bool(false))) {
        return Ok(Fields::Found(found.map(|media_type| Found { media_type })));
    }
    let requested = rule.requested(request)?;
    let kind = found.ok_or_else(|| rule.unknown())?;
    if let Some(requested) = requested.filter(|requested| *requested != kind) {
        return Err(render(
            &CONTRACT.media_errors.picture_type,
            &[("found", kind.into()), ("media_type", requested.into())],
        ));
    }
    let (width, height) = checked_dimensions(rule, &bytes, kind)?;
    Ok(Fields::Picture(Picture {
        media_type: kind,
        width,
        height,
        data: canonical_data(encoded, &bytes),
    }))
}

fn picture(rule: &'static Rule, mut request: Request) -> Result<Fields, String> {
    let found = match request.picture.take() {
        Some(value) => Fields::Declared(declared_picture(rule, value)?),
        None => raw_picture(rule, &request)?,
    };
    let Some(canvas) = &request.canvas else {
        return Ok(found);
    };
    let mut result = match found {
        Fields::Declared(value) => value,
        found => json!(found),
    };
    let fields = result
        .as_object_mut()
        .ok_or_else(|| "Give a canvas picture.".to_owned())?;
    let Canvas { alt, fit } = Canvas::deserialize(canvas).unwrap_or_default();
    for (key, value) in [("alt", alt), ("fit", fit)] {
        if let Some(value) = value {
            fields.insert(key.into(), value);
        }
    }
    let issues = contracts::problems("view", "canvas_picture_declaration", &result)?;
    if !issues.is_empty() {
        return Err(format!(
            "invalid view.canvas_picture_declaration contract: {}",
            issues.join("; ")
        ));
    }
    Ok(Fields::Declared(result))
}

fn checked_dimensions(rule: &Rule, bytes: &[u8], kind: &str) -> Result<(u32, u32), String> {
    let errors = &CONTRACT.picture_errors;
    if !rule.matches(bytes, kind) {
        let subject = ("subject", "picture ".into());
        return Err(render(
            &errors.magic,
            &[subject, ("media_type", kind.into())],
        ));
    }
    let (width, height) = dimensions(bytes, kind)
        .filter(|(w, h)| *w != 0 && *h != 0)
        .ok_or_else(|| render(&errors.size_missing, &[]))?;
    if u64::from(width).saturating_mul(u64::from(height)) > rule.max_pixels {
        return Err(render(
            &errors.pixel_limit,
            &[
                ("width", width.to_string()),
                ("height", height.to_string()),
                ("limit", rule.max_pixels.to_string()),
            ],
        ));
    }
    Ok((width, height))
}

fn kind_of(media_type: &str) -> &str {
    media_type.split_once('/').map_or("", |(kind, _)| kind)
}

fn media(rule: &'static Rule, request: &Request) -> Result<Fields, String> {
    let errors = &CONTRACT.media_errors;
    let requested = rule.requested(request)?;
    let kind = match &request.kind {
        Some(kind) => Some(kind.clone()),
        None => requested.map(|name| json!(kind_of(name))),
    };
    let url = request.url.as_deref();
    if let Some(url) = url.filter(|url| url.starts_with("https://") || url.starts_with("http://")) {
        let kind = kind.ok_or_else(|| render(&errors.url_kind, &[]))?;
        return Ok(Fields::Media(Media {
            kind,
            url: Some(url.to_owned()),
            media_type: requested,
            data: None,
        }));
    }
    let (encoded, bytes) = rule.raw(request)?;
    let found = if let Some(requested) = requested {
        if !rule.matches(&bytes, requested) {
            let media_type = ("media_type", requested.into());
            return Err(render(&errors.media_magic, &[media_type]));
        }
        requested
    } else {
        media_type(rule, request.kind.as_ref(), &bytes)?
    };
    let found_kind = kind_of(found);
    if let Some(kind) = kind.filter(|kind| kind != found_kind) {
        let kind = ("kind", contracts::text(&kind, ""));
        return Err(render(&errors.kind, &[("media_type", found.into()), kind]));
    }
    Ok(Fields::Media(Media {
        kind: found_kind.into(),
        url: None,
        media_type: Some(found),
        data: Some(canonical_data(encoded, &bytes)),
    }))
}

/// The media type of the bytes. Sound and video can start with the same bytes.
fn media_type<'a>(rule: &'a Rule, kind: Option<&Value>, bytes: &[u8]) -> Result<&'a str, String> {
    let groups = ["audio", "video"].into_iter();
    let matches: Vec<_> = groups
        .filter(|group| kind.is_none_or(|kind| kind == group))
        .filter_map(|group| {
            let mut types = rule.types().iter().map(String::as_str);
            types.find(|name| kind_of(name) == group && rule.matches(bytes, name))
        })
        .collect();
    match matches.as_slice() {
        [found] => Ok(found),
        [] => Err(rule.unknown()),
        _ => Err(render(
            &CONTRACT.media_errors.ambiguous,
            &[("matches", matches.join(" or "))],
        )),
    }
}

impl Request {
    pub(in crate::host) fn read(request: &Value) -> Self {
        Self::deserialize(request).unwrap_or_default()
    }

    /// The same request about these bytes, as base64 text.
    pub(in crate::host) fn with_data(self, base64: Option<String>) -> Self {
        Self {
            data: base64.map(|base64| Tagged { base64 }),
            ..self
        }
    }
}

/// The fields of the View node with this picture or medium.
pub(in crate::host) fn fields(rule: &str, request: Request) -> Result<Fields, String> {
    match rule {
        "picture" => picture(&CONTRACT.rules.picture, request),
        "media" => media(&CONTRACT.rules.media, &request),
        _ => Err("Give the picture or media rule.".into()),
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
            let row = request.as_object_mut().unwrap();
            if let Some(data) = row.get("data").and_then(Value::as_str) {
                row.insert("data".into(), json!({"__vis_bytes__":data}));
            }
            if let Some(count) = row.remove("repeat_bytes").and_then(|n| n.as_u64()) {
                row.insert("data".into(), json!({"__vis_bytes__":base64_encode(&vec![0; usize::try_from(count).unwrap()])}));
            }
            let result = fields(rule, Request::read(&request)).map(|fields| json!(fields));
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
            fields("picture", Request::read(&json!({"path":"/image.gif"})))
                .err()
                .unwrap(),
            "a picture is bytes or a file path"
        );
        assert_eq!(
            fields("media", Request::read(&json!({"data":"494433"})))
                .err()
                .unwrap(),
            "media is bytes, a file path or a web address"
        );
    }
}
