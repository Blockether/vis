//! Gateway-owned file search for the composer and attachment picker.

use std::time::Duration;

use reqwest::Method;
use serde::Deserialize;

use crate::{
    Client, Error,
    client::{READ_WAIT, encoded},
};

#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub struct FileSuggestion {
    pub name: String,
    pub size: Option<String>,
    pub age: Option<String>,
    pub status: Option<String>,
}

impl Client {
    pub async fn capabilities(&self) -> Result<serde_json::Value, Error> {
        self.json(self.request(Method::GET, "/v1/capabilities"), READ_WAIT)
            .await
    }

    pub async fn suggest_files(
        &self,
        session: &str,
        query: &str,
        limit: usize,
    ) -> Result<Vec<FileSuggestion>, Error> {
        let path = format!("/v1/sessions/{}/suggest", encoded(session));
        let req = self
            .request(Method::GET, &path)
            .header("Accept", "application/json")
            .query(&[("kind", "file"), ("q", query)])
            .query(&[("limit", limit)])
            .timeout(Duration::from_secs(10));
        self.send(req)
            .await?
            .json()
            .await
            .map_err(|_| Error::Decode)
    }
}
