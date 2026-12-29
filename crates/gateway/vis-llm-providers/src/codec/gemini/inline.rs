//! Strict terminal generateContent responses for position-sensitive inline output.
//! Unlike the streaming display reducer, never merge, skip or deduplicate parts.
use crate::canonical::{Content, FinalResponse, FinishReason};
use serde::Deserialize;
#[derive(Deserialize)]
struct Response {
    candidates: [Candidate; 1],
}
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Candidate {
    content: Message,
    finish_reason: String,
}
#[derive(Deserialize)]
struct Message {
    role: String,
    parts: Vec<Part>,
}
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
enum Part {
    Text(String),
    InlineData(Blob),
}
#[derive(Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct Blob {
    mime_type: String,
    data: String,
}

/// Decode one complete, non-streaming response. Reject partial candidates,
/// remote locators, tool calls and unknown parts instead of shifting indices.
pub fn inline_response(bytes: &[u8]) -> Option<FinalResponse> {
    if bytes.len() > 2 * 1024 * 1024 {
        return None;
    }
    let Response {
        candidates: [candidate],
    } = serde_json::from_slice(bytes).ok()?;
    if candidate.finish_reason != "STOP"
        || candidate.content.role != "model"
        || candidate.content.parts.is_empty()
    {
        return None;
    }
    let mut parts = Vec::new();
    let mut documents = 0usize;
    for part in candidate.content.parts {
        let content = match part {
            Part::Text(text) => Content::Text { text },
            Part::InlineData(Blob {
                mime_type: media_type,
                data,
            }) => {
                if data.is_empty() || super::super::base64_decode(&data).is_none() {
                    return None;
                }
                match media_type.split_once('/')?.0 {
                    "image" => Content::Image {
                        url: format!("data:{media_type};base64,{data}").into(),
                        detail: None,
                    },
                    "audio" => Content::Audio {
                        media_type,
                        data: data.into(),
                    },
                    "video" => Content::Video {
                        media_type,
                        data: data.into(),
                    },
                    "application" if media_type == "application/pdf" => {
                        documents = documents.checked_add(1)?;
                        Content::Document {
                            name: format!("document-{documents}.pdf"),
                            media_type,
                            data: data.into(),
                        }
                    }
                    _ => return None,
                }
            }
        };
        parts.push(content.into());
    }
    Some(FinalResponse {
        parts: parts.into(),
        finish: Some(FinishReason::Stop),
        ..Default::default()
    })
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn inline_positions_are_never_compacted() {
        let frame = |middle: &str| {
            format!(
                r#"{{"candidates":[{{"content":{{"role":"model","parts":[{{"inlineData":{{"mimeType":"image/png","data":"AQID"}}}},{middle},{{"inlineData":{{"mimeType":"image/png","data":"BAUG"}}}}]}},"finishReason":"STOP"}}]}}"#
            )
        };
        let data = frame(r#"{"inlineData":{"mimeType":"image/png","data":"AQID"}}"#);
        let parts = inline_response(data.as_bytes())
            .unwrap()
            .parts
            .into_iter()
            .collect::<Vec<_>>();
        assert_eq!(parts.len(), 3);
        assert_eq!(parts[0], parts[1]);
        assert_ne!(parts[1], parts[2]);
        for bad in [
            r#"{"fileData":{"fileUri":"remote"}}"#,
            r#"{"inlineData":{"mimeType":"image/png","data":"!"}}"#,
            r#"{"text":"a","thought":true}"#,
        ] {
            assert!(inline_response(frame(bad).as_bytes()).is_none());
        }
        assert!(inline_response(data.replace("STOP", "MAX_TOKENS").as_bytes()).is_none());
    }
}
