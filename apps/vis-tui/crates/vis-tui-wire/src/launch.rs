//! Browser launch links.

use crate::{
    Client, Error,
    client::{READ_WAIT, encoded},
};
use reqwest::Method;
use serde_json::Value;

impl Client {
    /// The launch code is one-use and stays in the URL fragment. Never display it.
    pub async fn mcp_app_url(
        &self,
        sid: &str,
        iteration: &str,
        index: u64,
    ) -> Result<String, Error> {
        let receipt: Value = self
            .json(self.request(Method::POST, "/v1/web/launches"), READ_WAIT)
            .await?;
        let field = |key| {
            receipt
                .get(key)
                .and_then(Value::as_str)
                .filter(|s| !s.is_empty())
        };
        let missing = || Error::Http("the gateway gave no web launch code".into());
        let code = field("code").ok_or_else(missing)?;
        let gateway = field("gateway_id").ok_or_else(missing)?;
        let to_open = format!(
            "#/s/{}?app={}",
            encoded(sid),
            encoded(&format!("{iteration}/{index}"))
        );
        Ok(format!(
            "{}/#launch={}&gw={}&open={}",
            self.target().base_url(),
            encoded(code),
            encoded(gateway),
            encoded(&to_open)
        ))
    }
}
