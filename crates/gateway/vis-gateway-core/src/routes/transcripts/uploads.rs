use super::*;
use crate::contract_data::{MAX_AUDIO_BYTES, MAX_FILE_BYTES, MAX_FILES, MAX_VIDEO_BYTES};
use serde::Serialize;
use std::collections::VecDeque;
use vis_codec::base64::base64_encode;
use vis_codec::lock::Lock;
use vis_contract::gateway::AttachmentOrigin;

const TTL_MS: u64 = 10 * 60 * 1000;
const COUNT: usize = 64;
// Audio is the largest allowed file. Keep a full turn until its final POST.
const BUDGET: usize = (MAX_FILES * MAX_AUDIO_BYTES) as usize;

struct Upload {
    sid: String,
    id: String,
    filename: String,
    media: String,
    at: u64,
    bytes: Vec<u8>,
}

/// A file of a turn request that names a staged upload.
#[derive(Deserialize)]
struct StagedFile {
    upload_id: String,
    #[serde(default, deserialize_with = "or_default")]
    native_input: bool,
    #[serde(default, deserialize_with = "or_default")]
    reference: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    origin: Option<AttachmentOrigin>,
}

/// The same file with the bytes of its upload.
#[derive(Serialize)]
struct UploadedFile<'a> {
    filename: &'a str,
    media_type: &'a str,
    kind: &'static str,
    size: usize,
    base64: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    native_input: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    reference: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    origin: Option<AttachmentOrigin>,
}

impl StagedFile {
    fn uploaded(self, upload: &Upload) -> UploadedFile<'_> {
        let media = upload.media.as_str();
        let kind = if media.starts_with("image/") {
            "image"
        } else if matches!(
            media,
            "text/html" | "application/xhtml+xml" | "application/pdf"
        ) {
            "doc"
        } else {
            "file"
        };
        UploadedFile {
            filename: &upload.filename,
            media_type: media,
            kind,
            size: upload.bytes.len(),
            base64: base64_encode(&upload.bytes),
            native_input: self.native_input.then_some(true),
            reference: self.reference,
            origin: self.origin.filter(is_label),
        }
    }
}

/// True for a well-formed label of a copied Council file.
fn is_label(origin: &AttachmentOrigin) -> bool {
    let is_text = |text: &str| !text.trim().is_empty() && text.len() <= 256;
    is_text(&origin.author) && is_text(&origin.delivery) && origin.version > 0
}

#[derive(Default)]
pub(crate) struct Uploads(Lock<VecDeque<Upload>>);

impl std::fmt::Debug for Uploads {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Uploads(..)")
    }
}

impl Uploads {
    fn store(&self, upload: Upload) {
        let mut rows = self.0.lock();
        rows.retain(|row| upload.at.saturating_sub(row.at) <= TTL_MS);
        let mut bytes = rows.iter().map(|row| row.bytes.len()).sum::<usize>() + upload.bytes.len();
        while rows.len() >= COUNT || bytes > BUDGET {
            let Some(oldest) = rows.pop_front() else {
                break;
            };
            bytes -= oldest.bytes.len();
        }
        rows.push_back(upload);
    }

    pub(crate) fn resolve(&self, sid: &str, now: u64, body: &mut Value) -> Result<(), ApiError> {
        let Some(input) = body.get_mut("attachments").and_then(Value::as_array_mut) else {
            return Ok(());
        };
        if input.len() > MAX_FILES as usize {
            return Err(invalid("too many attachments"));
        }
        let rows = self.0.lock();
        let upload = |file: &StagedFile| {
            rows.iter().find(|row| {
                row.id == file.upload_id && row.sid == sid && now.saturating_sub(row.at) <= TTL_MS
            })
        };
        let files: Vec<Option<StagedFile>> = input.iter().map(object).collect();
        let named = files.iter().flatten();
        let missing: Vec<_> = named
            .filter(|file| upload(file).is_none())
            .map(|file| &file.upload_id)
            .collect();
        if !missing.is_empty() || input.iter().any(Value::is_null) {
            return Err(ApiError::new(
                400,
                "invalid-upload",
                "attachment upload is missing or expired",
            )
            .extra("upload_ids", json!(missing)));
        }
        for (entry, file) in input.iter_mut().zip(files) {
            if let Some(file) = file
                && let Some(row) = upload(&file)
            {
                *entry = json!(file.uploaded(row));
            }
        }
        Ok(())
    }
}

pub(super) fn stage<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, "sid");
        answer(201, g.stage_session_upload(&sid, req).await?)
    })
}

impl Gateway {
    /// Stage bytes for one session. The caller must authorize the session first.
    /// Only the query and body are used. This does not dispatch a new route.
    pub async fn stage_session_upload(&self, sid: &str, req: &Request) -> Result<Value, ApiError> {
        let session = sessions::lookup(self, sid)
            .await?
            .ok_or_else(|| not_found("session", sid))?;
        let (Some(filename), Some(media)) =
            (req.query_str("filename"), req.query_str("media_type"))
        else {
            return Err(invalid("filename and media_type are required"));
        };
        let limit = if media.starts_with("audio/") {
            MAX_AUDIO_BYTES
        } else if media.starts_with("video/") {
            MAX_VIDEO_BYTES
        } else {
            MAX_FILE_BYTES
        };
        let too_large = || {
            ApiError::new(
                413,
                "attachment-too-large",
                "attachment exceeds the upload limit",
            )
            .closing()
        };
        if req
            .headers
            .get("content-length")
            .and_then(|s| s.parse::<u64>().ok())
            .is_some_and(|size| size > limit)
        {
            return Err(too_large());
        }
        let bytes = req.body_prefix(limit as usize + 1).await?;
        if bytes.len() as u64 > limit {
            return Err(too_large());
        }
        let size = bytes.len();
        let id =
            self.ports().random.uuid().ok_or_else(|| {
                ApiError::new(500, "internal-error", "Cannot generate an upload ID.")
            })?;
        self.uploads.store(Upload {
            sid: session.session.id,
            id: id.clone(),
            filename,
            media,
            at: self.ports().clock.monotonic_ms(),
            bytes,
        });
        Ok(json!({"upload_id":id,"size":size}))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn staging_fits_one_full_batch_without_evicting_its_first_file() {
        let largest = MAX_AUDIO_BYTES.max(MAX_VIDEO_BYTES).max(MAX_FILE_BYTES);
        assert!(BUDGET >= (MAX_FILES * largest) as usize);
    }

    #[test]
    fn upload_id_is_reusable_in_its_session_until_expiry() {
        let uploads = Uploads::default();
        uploads.store(Upload {
            sid: "one".into(),
            id: "known".into(),
            filename: "clip.wav".into(),
            media: "audio/wav".into(),
            at: 5,
            bytes: vec![1, 2, 3],
        });
        let request = json!({"attachments":[{"upload_id":"known","reference":"clip"}]});
        for (sid, now) in [("two", 5), ("one", TTL_MS + 6)] {
            let err = uploads.resolve(sid, now, &mut request.clone()).unwrap_err();
            assert_eq!(err.envelope()["error"]["upload_ids"], json!(["known"]));
        }
        let mut native = request.clone();
        native["attachments"][0]["native_input"] = true.into();
        uploads.resolve("one", 5, &mut native).unwrap();
        assert_eq!(native["attachments"][0]["native_input"], true);
        let origin = json!({"author":"Bob","delivery":"d1","version":1});
        for (sent, kept) in [
            (origin.clone(), Some(&origin)),
            (
                json!({"author":"Bob","delivery":"d1","version":1,"extra":true}),
                Some(&origin),
            ),
            (json!({"author":" ","delivery":"d1","version":1}), None),
            (
                json!({"author":"x".repeat(257),"delivery":"d1","version":1}),
                None,
            ),
            (json!({"author":"Bob","delivery":"d1","version":0}), None),
        ] {
            let mut input = request.clone();
            input["attachments"][0]["origin"] = sent;
            uploads.resolve("one", 5, &mut input).unwrap();
            assert_eq!(input["attachments"][0].get("origin"), kept);
        }
        for now in [5, TTL_MS + 5] {
            let mut input = request.clone();
            uploads.resolve("one", now, &mut input).unwrap();
            assert_eq!(
                input["attachments"][0],
                json!({"filename":"clip.wav","media_type":"audio/wav","kind":"file","reference":"clip","size":3,"base64":"AQID"})
            );
        }
    }
}
