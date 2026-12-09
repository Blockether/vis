//! Download paths for session attachment bytes.
use super::{Client, Error, READ_WAIT, encoded};
use reqwest::Method;
use serde_json::Value;
use tokio::io::{AsyncWrite, AsyncWriteExt};

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Attachment {
    Iteration {
        session: String,
        iteration: String,
        index: u64,
    },
    Turn {
        session: String,
        turn: String,
        id: String,
    },
}

impl Attachment {
    fn route(&self) -> String {
        match self {
            Self::Iteration {
                session,
                iteration,
                index,
            } => format!(
                "/v1/sessions/{}/iterations/{}/attachments/{index}",
                encoded(session),
                encoded(iteration)
            ),
            Self::Turn { session, turn, id } => format!(
                "/v1/sessions/{}/turns/{}/attachments/{}",
                encoded(session),
                encoded(turn),
                encoded(id)
            ),
        }
    }
}

impl Client {
    pub async fn session_file(
        &self,
        session: &str,
        path: &str,
        line: Option<u64>,
    ) -> Result<Value, Error> {
        let route = format!("/v1/sessions/{}/fs/file", encoded(session));
        let mut request = self.request(Method::GET, &route).query(&[("path", path)]);
        if let Some(line) = line {
            request = request.query(&[("line", line)]);
        }
        self.json(request, READ_WAIT).await
    }

    pub async fn session_artifacts(&self, session: &str) -> Result<Vec<Value>, Error> {
        let path = format!("/v1/sessions/{}/artifacts", encoded(session));
        let body: Value = self
            .json(self.request(Method::GET, &path), READ_WAIT)
            .await?;
        Ok(body["artifacts"].as_array().cloned().unwrap_or_default())
    }

    /// Write to a caller-owned sink. A failure can leave a partial output.
    /// A bounded caller also checks actual bytes, not just Content-Length.
    pub async fn download_attachment<W: AsyncWrite + Unpin>(
        &self,
        attachment: &Attachment,
        out: &mut W,
        max_bytes: Option<u64>,
    ) -> Result<u64, Error> {
        let req = self.request(Method::GET, &attachment.route());
        let timeout_error = || Error::Http("Attachment download timed out".into());
        let mut response = tokio::time::timeout(READ_WAIT, self.send(req))
            .await
            .map_err(|_| timeout_error())??;
        let limit = max_bytes.unwrap_or(u64::MAX);
        let too_large = || Error::Http("Attachment exceeds the download limit".into());
        if response.content_length().is_some_and(|len| len > limit) {
            return Err(too_large());
        }
        let mut total = 0u64;
        while let Some(chunk) = tokio::time::timeout(READ_WAIT, response.chunk())
            .await
            .map_err(|_| timeout_error())?
            .map_err(|e| self.transport(e))?
        {
            total = total
                .checked_add(chunk.len() as u64)
                .filter(|&n| n <= limit)
                .ok_or_else(too_large)?;
            out.write_all(&chunk)
                .await
                .map_err(|_| Error::Http("Cannot write attachment".into()))?;
        }
        out.flush()
            .await
            .map_err(|_| Error::Http("Cannot write attachment".into()))?;
        Ok(total)
    }

    pub async fn attachment_bytes(
        &self,
        attachment: &Attachment,
        max_bytes: u64,
    ) -> Result<Vec<u8>, Error> {
        let mut bytes = Vec::new();
        self.download_attachment(attachment, &mut bytes, Some(max_bytes))
            .await?;
        Ok(bytes)
    }
}
