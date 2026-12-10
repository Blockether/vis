use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

use crate::{CallContext, Result};

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AttachmentAudience {
    Both,
    User,
    Model,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AttachmentSource<'a> {
    Path(&'a Path),
    Base64(&'a str),
}

#[derive(Debug, Default, Serialize)]
pub struct AttachmentOptions<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub filename: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub media_type: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub media_type_hint: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub kind: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub audience: Option<AttachmentAudience>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub label: Option<&'a str>,
}

#[derive(Serialize)]
struct Attach<'a> {
    #[serde(flatten)]
    source: AttachmentSource<'a>,
    #[serde(flatten)]
    options: AttachmentOptions<'a>,
}

#[derive(Debug, Deserialize)]
#[non_exhaustive]
pub struct Attachment {
    pub id: String,
    pub filename: Option<String>,
    pub media_type: String,
    pub version: Option<i64>,
    pub kind: String,
    pub size: u64,
    pub audience: AttachmentAudience,
    #[serde(flatten)]
    pub extra: Map<String, Value>,
}

#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum AttachmentTarget<'a> {
    Name(&'a str),
    Number(i64),
}

#[derive(Debug, Deserialize)]
pub struct ShownAttachment(pub String, pub PathBuf, pub String, pub i64);

#[derive(Debug, Deserialize)]
#[non_exhaustive]
pub struct UploadReceipt {
    pub upload_id: String,
    pub size: u64,
}

#[derive(Serialize)]
struct Upload<'a> {
    filename: &'a str,
    media_type: &'a str,
    base64: &'a str,
}

impl CallContext {
    pub async fn attach(
        &self,
        source: AttachmentSource<'_>,
        options: AttachmentOptions<'_>,
    ) -> Result<Attachment> {
        self.host_call("attach", Attach { source, options }).await
    }

    pub async fn attachment_list(&self, filename: Option<&str>) -> Result<Vec<Attachment>> {
        self.host_call("attachment-list", filename).await
    }

    pub async fn attachment_get(
        &self,
        target: AttachmentTarget<'_>,
        version: Option<i64>,
    ) -> Result<Attachment> {
        self.host_call("attachment-get", (target, version)).await
    }

    pub async fn attachment_read(
        &self,
        target: AttachmentTarget<'_>,
        version: Option<i64>,
    ) -> Result<String> {
        self.host_call("attachment-read", (target, version)).await
    }

    pub async fn attachment_show(
        &self,
        target: AttachmentTarget<'_>,
        version: Option<i64>,
    ) -> Result<ShownAttachment> {
        self.host_call("attachment-show", (target, version)).await
    }

    pub async fn attachment_upload(
        &self,
        filename: &str,
        media_type: &str,
        base64: &str,
    ) -> Result<UploadReceipt> {
        self.host_call(
            "attachment-upload",
            Upload {
                filename,
                media_type,
                base64,
            },
        )
        .await
    }
}
