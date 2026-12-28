use super::*;
use crate::contract_data::{MAX_AUDIO_BYTES, MAX_FILE_BYTES, MAX_FILES, MAX_VIDEO_BYTES};
use std::collections::VecDeque;
use vis_codec::base64::base64_encode;
use vis_codec::lock::Lock;
use vis_contract::{
    event::TurnFile,
    turns::{AttachmentOrigin, RequestFile},
};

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

/// The same file with the bytes of its upload.
fn uploaded(staged: &TurnFile, upload: &Upload) -> RequestFile {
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
    RequestFile {
        file: TurnFile {
            filename: Some(upload.filename.clone()),
            media_type: Some(media.to_owned()),
            kind: Some(kind.to_owned()),
            size: u64::try_from(upload.bytes.len()).ok(),
            native_input: staged.native_input.filter(|native| *native),
            reference: staged.reference.clone(),
            origin: staged.origin.clone().filter(is_label),
        },
        base64: Some(base64_encode(&upload.bytes)),
        audience: None,
        upload_id: None,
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

    /// Put the uploaded bytes into each file that names an upload of the session.
    pub(crate) fn resolve(
        &self,
        sid: &str,
        now: u64,
        files: &mut [RequestFile],
    ) -> Result<(), ApiError> {
        if files.len() > MAX_FILES as usize {
            return Err(invalid("too many attachments"));
        }
        let rows = self.0.lock();
        let upload = |id: &str| {
            rows.iter()
                .find(|row| row.id == id && row.sid == sid && now.saturating_sub(row.at) <= TTL_MS)
        };
        let named = files.iter().filter_map(|file| file.upload_id.as_deref());
        let missing: Vec<_> = named.filter(|id| upload(id).is_none()).collect();
        if !missing.is_empty() {
            return Err(ApiError::new(
                400,
                "invalid-upload",
                "attachment upload is missing or expired",
            )
            .extra("upload_ids", missing));
        }
        for file in files {
            if let Some(row) = file.upload_id.as_deref().and_then(upload) {
                *file = uploaded(&file.file, row);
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
    pub async fn stage_session_upload(
        &self,
        sid: &str,
        req: &Request,
    ) -> Result<vis_contract::turns::Upload, ApiError> {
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
        Ok(vis_contract::turns::Upload {
            upload_id: id,
            size: i64::try_from(size).unwrap_or(i64::MAX),
        })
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
        let staged = |more: Value| {
            let mut row = json!({"upload_id":"known","reference":"clip"});
            row.as_object_mut()
                .unwrap()
                .extend(more.as_object().unwrap().clone());
            [serde_json::from_value::<RequestFile>(row).unwrap()]
        };
        for (sid, now) in [("two", 5), ("one", TTL_MS + 6)] {
            let err = uploads
                .resolve(sid, now, &mut staged(json!({})))
                .unwrap_err();
            assert_eq!(err.envelope()["error"]["upload_ids"], json!(["known"]));
        }
        let mut native = staged(json!({"native_input":true}));
        uploads.resolve("one", 5, &mut native).unwrap();
        assert_eq!(native[0].file.native_input, Some(true));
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
            let mut input = staged(json!({"origin":sent}));
            uploads.resolve("one", 5, &mut input).unwrap();
            assert_eq!(json!(input[0]).get("origin"), kept);
        }
        for now in [5, TTL_MS + 5] {
            let mut input = staged(json!({}));
            uploads.resolve("one", now, &mut input).unwrap();
            assert_eq!(
                json!(input[0]),
                json!({"filename":"clip.wav","media_type":"audio/wav","kind":"file","reference":"clip","size":3,"base64":"AQID"})
            );
        }
    }
}
