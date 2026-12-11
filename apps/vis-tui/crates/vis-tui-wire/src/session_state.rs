//! Requests for session state, queue and turn repair.

use crate::{
    Client, Error,
    client::{READ_WAIT, encoded},
    model::{ACTIVITY_PAGE_ROWS, Session, SessionList},
};
use reqwest::{Method, RequestBuilder, StatusCode};
use serde_json::{Value, json};
use std::time::Duration;

/// Number of retained log matches per search page.
pub const VIEW_LOG_SEARCH_PAGE_SIZE: usize = 200;

pub(crate) fn session_snapshot_query(req: RequestBuilder) -> RequestBuilder {
    req.query(&[
        (
            "include",
            "resume,queued,transcript,live_views,input_views,model,slashes,keybindings",
        ),
        ("channel", "tui"),
        ("limit", "10"),
        ("attachments", "descriptors"),
        ("summary", "true"),
    ])
}

pub(crate) fn path(session: &str, suffix: &str) -> String {
    format!("/v1/sessions/{}{suffix}", encoded(session))
}
fn turn_path(session: &str, turn: &str) -> String {
    path(session, &format!("/turns/{}", encoded(turn)))
}

#[derive(Debug, PartialEq, Eq)]
pub enum ActivityExport {
    Complete(String),
    Changed,
}

const INCOMPLETE_EXPORT: &str = "\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n";

impl Client {
    pub async fn save_artifact_text(
        &self,
        sid: &str,
        iteration: &str,
        filename: &str,
        media_type: &str,
        text: &str,
    ) -> Result<Value, Error> {
        use base64::{Engine as _, engine::general_purpose::STANDARD};
        let req = self
            .request(
                Method::POST,
                &path(
                    sid,
                    &format!("/iterations/{}/attachments", encoded(iteration)),
                ),
            )
            .json(&json!({"filename": filename, "media_type": media_type,
                       "base64": STANDARD.encode(text.as_bytes())}));
        let response = self.raw(req.timeout(Duration::from_secs(30))).await?;
        let response = if response.status().as_u16() >= 400 {
            self.checked(response).await?
        } else {
            response
        };
        let value: Value = response.json().await.unwrap_or_default();
        if !value["version"].as_u64().is_some_and(|version| version > 0) {
            return Err(Error::Http(
                "The artifact revision could not be saved".into(),
            ));
        }
        Ok(value)
    }

    /// The cached version-control state. The gateway answers at once.
    pub async fn session_vc(&self, sid: &str) -> Result<Value, Error> {
        self.json(self.request(Method::GET, &path(sid, "/vc")), READ_WAIT)
            .await
    }

    pub async fn session_keybindings(&self, sid: &str) -> Result<Vec<Value>, Error> {
        let result: Result<Value, Error> = self
            .json(
                self.request(Method::GET, &path(sid, ""))
                    .query(&[("include", "keybindings")]),
                READ_WAIT,
            )
            .await;
        match result {
            Ok(data) => data["keybindings"]["keybindings"]
                .as_array()
                .cloned()
                .ok_or(Error::Decode),
            Err(Error::Status {
                status: StatusCode::NOT_FOUND,
                ..
            }) => Ok(Vec::new()),
            Err(error) => Err(error),
        }
    }

    pub async fn run_session_keybinding(
        &self,
        sid: &str,
        extension: &str,
        key: &str,
        group: Option<&str>,
    ) -> Result<Value, Error> {
        let mut body = json!({"extension": extension, "key": key});
        if let Some(group) = group {
            body["group"] = json!(group);
        }
        self.json(
            self.request(Method::POST, &path(sid, "/keybindings/run"))
                .json(&body),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_task(&self, sid: &str, id: &str) -> Result<Option<Value>, Error> {
        let result: Result<Value, Error> = self
            .json(
                self.request(Method::GET, &path(sid, &format!("/tasks/{}", encoded(id)))),
                READ_WAIT,
            )
            .await;
        match result {
            Ok(data) => Ok(data.get("task").cloned()),
            Err(Error::Status {
                code: Some(code), ..
            }) if code == "task-not-found" => Ok(None),
            Err(error) => Err(error),
        }
    }

    pub async fn state_turns(&self, sid: &str) -> Result<Value, Error> {
        self.json(self.request(Method::GET, &path(sid, "/turns")), READ_WAIT)
            .await
    }

    pub async fn state_drain_idle(&self, sid: &str) -> Result<Value, Error> {
        self.json(
            self.request(Method::POST, &path(sid, "/drain-queue")),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_cancel_current(&self, sid: &str, owner_key: &str) -> Result<Value, Error> {
        if owner_key.is_empty() {
            return Err(Error::Http("The turn has no owner key.".into()));
        }
        self.json(
            self.request(Method::POST, &path(sid, "/cancel-current"))
                .json(&json!({"idempotency_key": owner_key})),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_activity_export(
        &self,
        sid: &str,
        activity: &str,
        revision: Option<u64>,
    ) -> Result<ActivityExport, Error> {
        let mut req = self.request(
            Method::GET,
            &path(sid, &format!("/activity/{}/export", encoded(activity))),
        );
        if let Some(revision) = revision {
            req = req.query(&[("revision", revision)]);
        }
        let response = self.raw(req.timeout(crate::client::COLD_WAIT)).await?;
        if response.status() == StatusCode::CONFLICT {
            return Ok(ActivityExport::Changed);
        }
        let response = self.checked(response).await?;
        if response.status() != StatusCode::OK {
            return Err(Error::Decode);
        }
        let body = response.text().await.map_err(|e| self.transport(e))?;
        Ok(if body.ends_with(INCOMPLETE_EXPORT) {
            ActivityExport::Changed
        } else {
            ActivityExport::Complete(body)
        })
    }

    pub async fn state_activity_page(
        &self,
        sid: &str,
        activity: &str,
        after: u64,
        revision: Option<u64>,
        query: Option<&str>,
    ) -> Result<Value, Error> {
        let mut req = self
            .request(
                Method::GET,
                &path(sid, &format!("/activity/{}", encoded(activity))),
            )
            .query(&[("after", after)])
            .query(&[("limit", ACTIVITY_PAGE_ROWS)]);
        if let Some(revision) = revision {
            req = req.query(&[("revision", revision)]);
        }
        if let Some(query) = query {
            req = req.query(&[("q", query)]);
        }
        self.json(req, READ_WAIT).await
    }

    pub async fn state_cancel_task(&self, sid: &str, id: &str) -> Result<Value, Error> {
        self.json(
            self.request(
                Method::POST,
                &path(sid, &format!("/tasks/{}/cancel", encoded(id))),
            ),
            READ_WAIT,
        )
        .await
    }

    /// Reconcile a refused cancel with the current Task row. A failed read does
    /// not clear the held row; a successful read of a missing task does.
    pub async fn cancel_background_task(&self, sid: &str, id: &str) -> Result<Value, Error> {
        match self.state_cancel_task(sid, id).await {
            Ok(value) if value["requested"] == true => Ok(serde_json::json!({"accepted": true})),
            Ok(_) => match self.state_task(sid, id).await {
                Ok(task) => Ok(serde_json::json!({"row": task})),
                Err(_) => Ok(Value::Null),
            },
            Err(Error::Status {
                code: Some(code), ..
            }) if code == "task-not-found" => Ok(serde_json::json!({"row": null})),
            Err(error) => Err(error),
        }
    }

    pub async fn state_task_log(&self, sid: &str, id: &str) -> Result<Value, Error> {
        let response = self
            .raw(
                self.request(
                    Method::GET,
                    &path(sid, &format!("/tasks/{}/log", encoded(id))),
                )
                .timeout(READ_WAIT),
            )
            .await?;
        let status = response.status();
        let page: Value = response.json().await.map_err(|_| Error::Decode)?;
        if status.is_success() {
            Ok(page)
        } else {
            Err(Error::Status {
                status,
                code: page["error"]["type"].as_str().map(str::to_owned),
                message: page["error"]["message"]
                    .as_str()
                    .map(str::to_owned)
                    .unwrap_or_else(|| format!("gateway HTTP {}", status.as_u16())),
            })
        }
    }

    pub async fn state_view_action(
        &self,
        sid: &str,
        id: &str,
        body: &Value,
    ) -> Result<Value, Error> {
        self.json(
            self.request(
                Method::POST,
                &path(sid, &format!("/views/{}/actions", encoded(id))),
            )
            .json(body),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_view_log(
        &self,
        sid: &str,
        id: &str,
        node: &str,
        query: &str,
        from: usize,
    ) -> Result<Value, Error> {
        self.json(
            self.request(
                Method::GET,
                &path(sid, &format!("/views/live/{}/log", encoded(id))),
            )
            .query(&[("node", node), ("query", query)])
            .query(&[("from", from), ("limit", VIEW_LOG_SEARCH_PAGE_SIZE)]),
            READ_WAIT,
        )
        .await
    }

    pub async fn session_detail(&self, id: &str) -> Result<(Session, Value), Error> {
        let data = self.session_snapshot(id).await?;
        let summary = serde_json::from_value(data.clone()).map_err(|_| Error::Decode)?;
        Ok((summary, data))
    }

    pub async fn session_snapshot(&self, id: &str) -> Result<Value, Error> {
        let req = session_snapshot_query(self.request(Method::GET, &path(id, "")));
        self.json(req, READ_WAIT).await
    }

    pub async fn resolve_saved_session_id(&self, id: &str) -> Result<Option<String>, Error> {
        let id = id.trim();
        match id.chars().count() {
            0 => Ok(None),
            36 => Ok(Some(id.into())),
            _ => {
                let request = self
                    .request(Method::GET, "/v1/sessions")
                    .query(&[("limit", "2"), ("id_prefix", id)]);
                let page: SessionList = self.json(request, READ_WAIT).await?;
                Ok((page.sessions.len() == 1).then(|| page.sessions[0].id.clone()))
            }
        }
    }

    pub async fn set_saved_session_tools(&self, id: &str, tools: &[String]) -> Result<(), Error> {
        let req = self
            .request(Method::PATCH, &path(id, ""))
            .json(&serde_json::json!({"tools": tools}));
        self.json::<Value>(req, READ_WAIT).await.map(|_| ())
    }

    pub async fn state_recent_sessions(&self) -> Result<SessionList, Error> {
        let req = self
            .request(Method::GET, "/v1/sessions/actions/search")
            .query(&[("q", ""), ("limit", "50")]);
        self.json(req, READ_WAIT).await
    }

    pub async fn state_transcript(
        &self,
        id: &str,
        offset: Option<u64>,
        limit: u64,
    ) -> Result<Value, Error> {
        let mut req = self
            .request(Method::GET, &path(id, "/transcript"))
            .query(&[("limit", limit)])
            .query(&[("attachments", "descriptors")]);
        if let Some(offset) = offset {
            req = req.query(&[("offset", offset)]);
        }
        self.json(req, READ_WAIT).await
    }

    pub async fn state_queued_turns(&self, id: &str) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, &path(id, "/turns"))
            .query(&[("status", "queued")]);
        self.json(req, READ_WAIT).await
    }

    pub async fn state_view(&self, id: &str, view: &str) -> Result<Value, Error> {
        self.json(
            self.request(
                Method::GET,
                &path(id, &format!("/views/live/{}", encoded(view))),
            ),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_turn(&self, id: &str, turn: &str) -> Result<Value, Error> {
        self.json(self.request(Method::GET, &turn_path(id, turn)), READ_WAIT)
            .await
    }

    pub async fn state_turn_with_trace(&self, id: &str, turn: &str) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, &turn_path(id, turn))
            .query(&[("include", "trace")]);
        self.json(req, READ_WAIT).await
    }

    pub async fn state_trace(&self, id: &str, turn: &str) -> Result<Value, Error> {
        let mut row = self.state_turn_with_trace(id, turn).await?;
        Ok(row["trace"].take())
    }

    pub async fn state_submit(&self, id: &str, body: &Value) -> Result<Value, Error> {
        self.json(
            self.request(Method::POST, &path(id, "/turns")).json(body),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_cancel(&self, id: &str, turn: &str) -> Result<Value, Error> {
        self.json(
            self.request(Method::POST, &format!("{}/cancel", turn_path(id, turn))),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_queue_delete(&self, id: &str, turn: &str) -> Result<Value, Error> {
        self.json(
            self.request(Method::DELETE, &turn_path(id, turn)),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_queue_edit(
        &self,
        id: &str,
        turn: &str,
        body: &Value,
    ) -> Result<Value, Error> {
        self.json(
            self.request(Method::PATCH, &turn_path(id, turn)).json(body),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_queue_send_now(&self, id: &str) -> Result<Value, Error> {
        self.json(
            self.request(Method::POST, &path(id, "/queue/send-now")),
            READ_WAIT,
        )
        .await
    }

    /// Clear a paused queue and start its head (Companion "Continue queue").
    pub async fn state_queue_resume(&self, id: &str) -> Result<Value, Error> {
        self.json(
            self.request(Method::POST, &path(id, "/resume-queue")),
            READ_WAIT,
        )
        .await
    }

    /// The stored attachments of a turn, with their bytes.
    pub async fn state_turn_attachments(&self, id: &str, turn: &str) -> Result<Value, Error> {
        let req = self.request(Method::GET, &format!("{}/attachments", turn_path(id, turn)));
        self.json(req, READ_WAIT).await
    }

    pub async fn state_attachment_words(&self, id: &str, turn: &str) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, &format!("{}/attachments", turn_path(id, turn)))
            .query(&[("transcription_only", true)]);
        self.json(req, READ_WAIT).await
    }

    pub async fn state_provider_limits(&self, id: &str, provider: &str) -> Result<Value, Error> {
        let req = self
            .request(
                Method::GET,
                &format!("/v1/providers/{}/limits", encoded(provider)),
            )
            .query(&[("context_session_id", id)]);
        let answer: Value = self.json(req, READ_WAIT).await?;
        Ok(answer["report"].clone())
    }

    pub async fn state_session_model(&self, id: &str) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, &path(id, ""))
            .query(&[("include", "model")]);
        let mut row: Value = self.json(req, READ_WAIT).await?;
        Ok(row["model_settings"].take())
    }

    pub async fn state_slashes(&self, id: &str) -> Result<Value, Error> {
        let req = self
            .request(Method::GET, &path(id, ""))
            .query(&[("include", "slashes"), ("channel", "tui")]);
        let mut row: Value = self.json(req, READ_WAIT).await?;
        Ok(row["slashes"].take())
    }

    /// The secrets of the session, without their values: no route answers a value.
    pub async fn state_secrets(&self, id: &str) -> Result<Value, Error> {
        self.json(self.request(Method::GET, &path(id, "/secrets")), READ_WAIT)
            .await
    }

    /// Delete one stored secret. A secret from configuration is refused with 409.
    pub async fn state_secret_delete(&self, id: &str, name: &str) -> Result<Value, Error> {
        self.json(
            self.request(
                Method::DELETE,
                &path(id, &format!("/secrets/{}", encoded(name))),
            ),
            READ_WAIT,
        )
        .await
    }

    pub async fn state_mark_session_read(&self, id: &str) -> Result<(), Error> {
        self.send(
            self.request(Method::PUT, &path(id, "/read"))
                .json(&serde_json::json!({}))
                .timeout(READ_WAIT),
        )
        .await?;
        Ok(())
    }

    pub async fn state_release_session(&self, id: &str) -> Result<(), Error> {
        self.send(
            self.request(Method::POST, &path(id, "/release"))
                .timeout(READ_WAIT),
        )
        .await?;
        Ok(())
    }
}
