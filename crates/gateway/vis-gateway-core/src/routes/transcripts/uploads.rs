use super::*;
use crate::contract_data::{MAX_AUDIO_BYTES, MAX_FILE_BYTES, MAX_FILES, MAX_VIDEO_BYTES};
use crate::{Header, QueryKey};
use std::collections::VecDeque;
use vis_codec::lock::Lock;
use vis_contract::{
    base64::base64_encode,
    turns::{AttachmentOrigin, RequestFile},
};

const TTL_MS: u64 = 10 * 60 * 1000;
const COUNT: usize = 64;
// Audio is the largest allowed file. Keep a full turn until its final POST.
const BUDGET: usize = (MAX_FILES * MAX_AUDIO_BYTES) as usize;

struct Upload {
    owner: Option<String>,
    sid: String,
    id: String,
    filename: String,
    media: String,
    at: u64,
    bytes: Vec<u8>,
}

/// The same file with the bytes of its upload.
fn uploaded(staged: &RequestFile, upload: &Upload) -> RequestFile {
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
        filename: Some(upload.filename.clone()),
        media_type: Some(media.to_owned()),
        kind: Some(kind.to_owned()),
        size: u64::try_from(upload.bytes.len()).ok(),
        native_input: staged.native_input.filter(|native| *native),
        reference: staged.reference.clone(),
        origin: staged.origin.clone().filter(is_label),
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
pub(crate) struct Uploads(Lock<VecDeque<Upload>>, bool);

impl std::fmt::Debug for Uploads {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Uploads(..)")
    }
}

impl Uploads {
    fn store(&self, upload: Upload) -> Result<(), ApiError> {
        let mut rows = self.0.lock();
        rows.retain(|row| upload.at.saturating_sub(row.at) <= TTL_MS);
        let own = |row: &Upload| row.owner == upload.owner;
        let limit = if self.1 {
            MAX_FILE_BYTES as usize
        } else {
            BUDGET
        };
        let mut count = 1_usize;
        let mut bytes = upload.bytes.len();
        let mut total = bytes;
        for row in rows.iter() {
            total = total.saturating_add(row.bytes.len());
            if own(row) {
                count = count.saturating_add(1);
                bytes = bytes.saturating_add(row.bytes.len());
            }
        }
        // Plan eviction before making any change. Never evict another person's data.
        let mut evict = 0_usize;
        for row in rows.iter().filter(|row| own(row)) {
            if count <= COUNT && bytes <= limit {
                break;
            }
            count = count.saturating_sub(1);
            bytes = bytes.saturating_sub(row.bytes.len());
            total = total.saturating_sub(row.bytes.len());
            evict = evict.saturating_add(1);
        }
        if total > BUDGET || rows.len().saturating_sub(evict) >= COUNT * 8 || bytes > limit {
            return Err(ApiError::new(
                429,
                "upload-capacity",
                "Try the upload again later.",
            ));
        }
        rows.retain(|row| {
            if evict > 0 && own(row) {
                evict = evict.saturating_sub(1);
                false
            } else {
                true
            }
        });
        rows.push_back(upload);
        Ok(())
    }

    /// Return the staged bytes without a base64 round trip. The host checks the PNG.
    fn screenshot(&self, sid: &str, id: &str, now: u64) -> Result<Vec<u8>, ApiError> {
        self.0
            .lock()
            .iter()
            .find(|row| {
                row.sid == sid
                    && row.id == id
                    && row.owner.is_none()
                    && now.saturating_sub(row.at) <= TTL_MS
                    && row.media == "image/png"
                    && row.bytes.len() <= 2 * 1024 * 1024
            })
            .map(|row| row.bytes.clone())
            .ok_or_else(|| {
                ApiError::new(
                    400,
                    "invalid-upload",
                    "A screenshot needs a PNG upload from this session, up to 2 MiB.",
                )
            })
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
        let missing = named.filter(|id| upload(id).is_none());
        let missing: Vec<_> = missing.map(str::to_owned).collect();
        if !missing.is_empty() {
            return Err(ApiError::new(
                400,
                "invalid-upload",
                "attachment upload is missing or expired",
            )
            .detail(|error| error.upload_ids = Some(missing)));
        }
        if self.1
            && files
                .iter()
                .filter_map(|file| file.upload_id.as_deref().and_then(upload))
                .map(|row| row.bytes.len())
                .sum::<usize>()
                > MAX_FILE_BYTES as usize
        {
            return Err(ApiError::new(
                413,
                "attachment-too-large",
                "Attachments exceed 25 MiB.",
            ));
        }
        for file in files {
            if let Some(row) = file.upload_id.as_deref().and_then(upload) {
                *file = uploaded(file, row);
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
        let sid = path_id(p, Param::Sid);
        answer(201, g.stage_session_upload(&sid, req).await?)
    })
}

/// Whether a member may give a file this name: a short name without a folder.
fn is_plain_name(name: &str) -> bool {
    !matches!(name.trim(), "" | "." | "..")
        && name.len() <= 255
        && !name.contains(['/', '\\', ':'])
        && !name.chars().any(char::is_control)
}

/// Whether the text is one media type without parameters.
fn is_media_type(media: &str) -> bool {
    let is_token = |text: &str| {
        !text.is_empty()
            && text
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b"!#$&^_.+-".contains(&b))
    };
    media.len() <= 255
        && media
            .split_once('/')
            .is_some_and(|(kind, subtype)| is_token(kind) && is_token(subtype))
}

impl Uploads {
    pub(crate) fn for_members() -> Self {
        Self(Default::default(), true)
    }
}
impl Gateway {
    pub(crate) fn staging(&self, req: &Request) -> &Uploads {
        if req.member().is_some() {
            &self.member_uploads
        } else {
            &self.uploads
        }
    }

    /// Read one screenshot for an active owner callback in the caller's session.
    pub fn browser_screenshot(&self, sid: &str, upload: &str) -> Result<Vec<u8>, ApiError> {
        self.uploads
            .screenshot(sid, upload, self.ports().clock.monotonic_ms())
    }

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
        let (Some(filename), Some(media)) = (
            req.query_owned(QueryKey::Filename),
            req.query_owned(QueryKey::MediaType),
        ) else {
            return Err(invalid("filename and media_type are required"));
        };
        let limit = if req.member().is_some() {
            if !is_plain_name(&filename) || !is_media_type(&media) {
                return Err(invalid("Supply a file name and media type"));
            }
            MAX_FILE_BYTES
        } else if media.starts_with("audio/") {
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
            .get(Header::ContentLength)
            .and_then(|s| s.parse::<u64>().ok())
            .is_some_and(|size| size > limit)
        {
            return Err(too_large());
        }
        let bytes = req.upload_prefix(limit as usize + 1).await?;
        if bytes.len() as u64 > limit {
            return Err(too_large());
        }
        let size = bytes.len();
        let id =
            self.ports().random.uuid().ok_or_else(|| {
                ApiError::new(500, "internal-error", "Cannot generate an upload ID.")
            })?;
        self.staging(req).store(Upload {
            owner: req.member().map(str::to_owned),
            sid: session.session.id,
            id: id.clone(),
            filename,
            media,
            at: self.ports().clock.monotonic_ms(),
            bytes,
        })?;
        Ok(vis_contract::turns::Upload {
            upload_id: id,
            size: i64::try_from(size).unwrap_or(i64::MAX),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    #[test]
    fn screenshot_upload_is_scoped_to_type_size_owner_session_and_lifetime() {
        let uploads = Uploads::default();
        for (id, media, owner, bytes) in [
            ("valid", "image/png", None, vec![1]),
            ("member", "image/png", Some("other".to_owned()), vec![1]),
            ("wrong", "text/plain", None, vec![1]),
            ("large", "image/png", None, vec![0; 2 * 1024 * 1024 + 1]),
        ] {
            uploads
                .store(Upload {
                    owner,
                    sid: "one".into(),
                    id: id.into(),
                    filename: "photo.png".into(),
                    media: media.into(),
                    at: 5,
                    bytes,
                })
                .unwrap();
        }
        for (sid, id, now) in [
            ("two", "valid", 5),
            ("one", "valid", TTL_MS + 6),
            ("one", "member", 5),
            ("one", "wrong", 5),
            ("one", "large", 5),
        ] {
            assert_eq!(uploads.screenshot(sid, id, now).unwrap_err().status, 400);
        }
        assert_eq!(uploads.screenshot("one", "valid", 5).unwrap(), vec![1]);
    }

    #[test]
    fn member_upload_gzip_takes_the_file_limit() {
        let plain = vec![b'a'; 3 * 1024 * 1024];
        let mut req = Request::new("POST", "/")
            .with_member("bob")
            .with_body(crate::coding::gzip(&plain));
        req.use_gzip();
        let bytes = crate::testing::ready(req.upload_prefix(MAX_FILE_BYTES as usize + 1)).unwrap();
        assert_eq!(bytes.len(), plain.len());
    }

    #[test]
    fn a_member_file_has_a_plain_name_and_a_media_type() {
        for name in ["a.txt", "Zażółć gęślą.pdf", " x ", &"n".repeat(255)] {
            assert!(is_plain_name(name), "{name}");
        }
        for name in [
            "",
            " ",
            ".",
            "..",
            "a/b",
            "a\\b",
            "c:x",
            "a\nb",
            &"n".repeat(256),
        ] {
            assert!(!is_plain_name(name), "{name}");
        }
        for media in ["text/plain", "image/svg+xml", "application/vnd.ms-excel"] {
            assert!(is_media_type(media), "{media}");
        }
        for media in [
            "",
            "text",
            "text/",
            "/plain",
            "a/b/c",
            "text/plain; charset=utf-8",
        ] {
            assert!(!is_media_type(media), "{media}");
        }
        assert!(!is_media_type(&format!("text/{}", "x".repeat(251))));
    }

    #[test]
    fn member_uploads_do_not_evict_another_person() {
        let uploads = Uploads::for_members();
        for sid in std::iter::once("bob").chain(std::iter::repeat_n("eve", COUNT)) {
            uploads
                .store(Upload {
                    owner: Some(sid.into()),
                    sid: sid.into(),
                    id: "known".into(),
                    filename: "file".into(),
                    media: "text/plain".into(),
                    at: 1,
                    bytes: vec![1],
                })
                .unwrap();
        }
        assert!(uploads.0.lock().iter().any(|row| row.sid == "bob"));
    }

    #[test]
    fn staging_fits_one_full_batch_without_evicting_its_first_file() {
        let largest = MAX_AUDIO_BYTES.max(MAX_VIDEO_BYTES).max(MAX_FILE_BYTES);
        assert!(BUDGET >= (MAX_FILES * largest) as usize);
    }

    #[test]
    fn upload_id_is_reusable_in_its_session_until_expiry() {
        let uploads = Uploads::default();
        uploads
            .store(Upload {
                owner: None,
                sid: "one".into(),
                id: "known".into(),
                filename: "clip.wav".into(),
                media: "audio/wav".into(),
                at: 5,
                bytes: vec![1, 2, 3],
            })
            .unwrap();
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
        assert_eq!(native[0].native_input, Some(true));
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
