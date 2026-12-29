//! Data URLs accepted by local inference routes.
use serde_json::Value;

pub(super) const MAX_BODY: usize = 8 * 1024 * 1024;

pub(super) fn images(value: Option<&Value>) -> Option<Vec<Vec<u8>>> {
    let Some(value) = value else {
        return Some(Vec::new());
    };
    value
        .as_array()
        .filter(|items| items.len() <= 4)?
        .iter()
        .map(|item| {
            let (mime, bytes) = decode(item)?;
            let valid = match mime {
                "image/jpeg" => bytes.starts_with(b"\xff\xd8\xff"),
                "image/png" => bytes.starts_with(b"\x89PNG\r\n\x1a\n"),
                _ => false,
            };
            valid.then_some(bytes)
        })
        .collect()
}

pub(super) fn wav(item: &Value) -> Option<Vec<u8>> {
    let (mime, bytes) = decode(item)?;
    (mime == "audio/wav" && bytes.starts_with(b"RIFF") && bytes.get(8..12) == Some(b"WAVE"))
        .then_some(bytes)
}

fn decode(item: &Value) -> Option<(&str, Vec<u8>)> {
    let (header, payload) = item.as_str()?.split_once(',')?;
    let mime = header.strip_prefix("data:")?.strip_suffix(";base64")?;
    if !payload.len().is_multiple_of(4) {
        return None;
    }
    Some((mime, vis_contract::base64::base64_decode(payload)?))
}
