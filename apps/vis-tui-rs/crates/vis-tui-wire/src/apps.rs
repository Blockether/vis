//! Global and attached app requests.

use crate::{
    Client, Error,
    client::{READ_WAIT, encoded},
    session_state::path,
};
use reqwest::{Method, StatusCode};
use serde_json::{Value, json};

impl Client {
    pub async fn global_apps(&self) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, "/v1/apps")
            .query(&[("summary", true)]);
        let data: Value = self.json(req, READ_WAIT).await?;
        Ok(data["views"].clone())
    }

    pub async fn session_apps(&self, sid: &str) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, &path(sid, "/views/live"))
            .query(&[("placement", "attachment"), ("summary", "true")]);
        let data: Value = self.json(req, READ_WAIT).await?;
        Ok(data["views"].clone())
    }

    pub async fn app_read(
        &self,
        sid: Option<&str>,
        id: &str,
        since: Option<i64>,
    ) -> Result<Value, Error> {
        let id = encoded(id);
        let path = match sid {
            Some(sid) => path(sid, &format!("/views/live/{id}")),
            None => format!("/v1/apps/{id}"),
        };
        let mut req = self.request(Method::GET, &path);
        if let Some(since) = since {
            req = req.query(&[("since", since)]);
        }
        self.json(req, READ_WAIT).await
    }

    /// Keep a refusal body for app editors. An HTTP success alone does not save a draft.
    pub async fn app_action(&self, sid: Option<&str>, id: &str, action: &Value) -> Value {
        let id = encoded(id);
        let path = match sid {
            Some(sid) => path(sid, &format!("/views/{id}/actions")),
            None => format!("/v1/apps/{id}/actions"),
        };
        let req = self
            .request(Method::POST, &path)
            .json(action)
            .timeout(READ_WAIT);
        match self.raw(req).await {
            Ok(response) => {
                let status = response.status();
                let mut value: Value = response.json().await.unwrap_or_default();
                if !value.is_object() {
                    value = json!({});
                }
                value["is_accepted"] =
                    json!(status == StatusCode::OK && value["is_accepted"] == true);
                value["http_status"] = json!(status.as_u16());
                value
            }
            Err(error) => {
                json!({"is_accepted": false, "reason": "offline", "message": error.to_string()})
            }
        }
    }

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
