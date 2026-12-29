//! Inline output of this exact terminal provider response, never a locator.
use super::{File, Invalid, validate_files};
use vis_contract::base64::{base64_decode, base64_encode};
use vis_llm_providers::canonical::{Content, FinalResponse};

fn decode(data: &str, remaining: &mut usize) -> Result<Vec<u8>, Invalid> {
    if data.is_empty() || data.len() > remaining.div_ceil(3) * 4 {
        return Err(Invalid);
    }
    let bytes = base64_decode(data).ok_or(Invalid)?;
    if base64_encode(&bytes) != data {
        return Err(Invalid);
    }
    *remaining = remaining.checked_sub(bytes.len()).ok_or(Invalid)?;
    Ok(bytes)
}
fn image(
    media_type: &str,
    data: &str,
    index: usize,
    remaining: &mut usize,
) -> Result<File, Invalid> {
    if !crate::turns::image_bytes(media_type, data) {
        return Err(Invalid);
    }
    let ext = media_type.strip_prefix("image/").ok_or(Invalid)?;
    Ok(File {
        name: format!("image-{index}.{ext}"),
        media_type: media_type.into(),
        bytes: decode(data, remaining)?,
    })
}
fn media(
    kind: &str,
    mime: &str,
    data: &str,
    index: usize,
    remaining: &mut usize,
) -> Result<File, Invalid> {
    let (prefix, ext) = mime.split_once('/').ok_or(Invalid)?;
    if prefix != kind
        || ext.is_empty()
        || ext.len() > 40
        || !ext
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || b"-+_".contains(&c))
    {
        return Err(Invalid);
    }
    Ok(File {
        name: format!("{kind}-{index}.bin"),
        media_type: mime.into(),
        bytes: decode(data, remaining)?,
    })
}
pub(in super::super) fn split(
    reply: FinalResponse,
    space: bool,
) -> Result<(String, Vec<File>), Invalid> {
    let mut remaining = 1024 * 1024;
    let mut files = Vec::new();
    let mut text = String::new();
    let mut images = 0;
    for part in reply.parts {
        let content = part.content;
        if let Content::Text { text: chunk } = content {
            if text.len().saturating_add(chunk.len()) > 256 * 1024 {
                return Err(Invalid);
            }
            text.push_str(&chunk);
            continue;
        }
        if !space || files.len() >= 8 {
            return Err(Invalid);
        }
        let file = match content {
            Content::Document {
                name,
                media_type,
                data,
            } => {
                let bytes = decode(&data, &mut remaining)?;
                if media_type != "application/pdf"
                    || !bytes.starts_with(b"%PDF-")
                    || !name.ends_with(".pdf")
                    || !name.is_ascii()
                {
                    return Err(Invalid);
                }
                File {
                    name,
                    media_type,
                    bytes,
                }
            }
            Content::Audio { media_type, data } => {
                media("audio", &media_type, &data, files.len() + 1, &mut remaining)?
            }
            Content::Video { media_type, data } => {
                media("video", &media_type, &data, files.len() + 1, &mut remaining)?
            }
            Content::Image { url, .. } => {
                let (mime, data) = url
                    .strip_prefix("data:")
                    .and_then(|s| s.split_once(";base64,"))
                    .ok_or(Invalid)?;
                images += 1;
                image(mime, data, images, &mut remaining)?
            }
            _ => return Err(Invalid),
        };
        files.push(file);
    }
    // Display streams can drop or deduplicate images. Their indices are unsafe.
    if !reply.generated_images.is_empty() {
        return Err(Invalid);
    }
    validate_files(&files).map_err(|_| Invalid)?;
    Ok((text, files))
}
#[cfg(test)]
mod tests {
    use super::*;
    fn response(content: Content) -> FinalResponse {
        FinalResponse {
            parts: vec![content.into()].into(),
            ..Default::default()
        }
    }
    #[test]
    fn only_inline_space_outputs_are_eligible() {
        for url in [
            "https://example.invalid/x",
            "file:///x",
            "data:image/png;base64,AAAA",
            "data:image/png;base64,!",
        ] {
            assert!(
                split(
                    response(Content::Image {
                        url: url.into(),
                        detail: None
                    }),
                    true
                )
                .is_err()
            );
        }
        let document = |name: &str| {
            response(Content::Document {
                name: name.into(),
                media_type: "application/pdf".into(),
                data: base64_encode(b"%PDF-1.7").into(),
            })
        };
        assert!(split(document("../result.pdf"), true).is_err());
        assert!(split(document("result.pdf"), false).is_err());
        assert!(split(document("result.pdf"), true).is_ok());
        assert!(decode("AA==", &mut 0).is_err());
        assert!(decode("AA$=", &mut 8).is_err());
    }
    #[test]
    fn generated_indices_never_fall_back_to_host_files() {
        let file = File {
            name: "report.pdf".into(),
            media_type: "application/pdf".into(),
            bytes: vec![1],
        };
        let raw = r#"{"action":"publish","text":"ok","attachments":[],"generated":[0]}"#;
        let files = &[file];
        assert!(super::super::choose(raw, files, &[]).is_err());
        assert!(super::super::choose(&raw.replace("[0]", "[0,0]"), &[], files).is_err());
        assert!(super::super::choose(&raw.replace("[0]", "[1]"), &[], files).is_err());
    }
}
