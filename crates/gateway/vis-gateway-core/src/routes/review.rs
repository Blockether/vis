//! Native session review. Only the interactive client may request workspace actions.
use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::ApiFuture,
    turns::{Call, Operation, Query},
};
use serde_json::{Value, json};

pub(super) const ROUTES: super::Area = &[(Method::Post, "/v1/sessions/:sid/review", review)];

fn review<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if req.headers.get("x-vis-caller-session").is_some() {
            return Err(ApiError::new(
                403,
                "forbidden-session",
                "Review requires an interactive client.",
            ));
        }
        let sid = path_id(p, "sid");
        let facts = sessions::lookup(g, &sid)
            .await?
            .ok_or_else(|| not_found("session", &sid))?;
        let input = req.body_json().await?;
        let action = input
            .get("action")
            .and_then(Value::as_str)
            .ok_or_else(|| invalid("Missing Review action."))?;
        if !matches!(
            action,
            "read"
                | "refresh"
                | "undo_file"
                | "undo_checkpoint"
                | "restore"
                | "commit"
                | "commit_push"
                | "push"
                | "push_branch"
                | "pull"
                | "checks"
                | "tests"
                | "ai"
                | "send"
        ) {
            return Err(invalid("Unknown Review action."));
        }
        let host = g
            .services()
            .review
            .as_ref()
            .ok_or_else(|| ApiError::new(503, "unavailable", "Review is unavailable."))?;
        let mut view = host.review(g, facts.clone(), input.clone()).await?;
        if action == "send" {
            let request = comments(&input, &view)?;
            g.services()
                .turns
                .call(Call {
                    op: Operation::Submit,
                    session: facts,
                    turn_id: String::new(),
                    body: json!({"request":request}),
                    query: Query::default(),
                })
                .await?;
            if let Some(view) = view.as_object_mut() {
                view.insert("message".into(), json!("Review sent to session."));
            }
        }
        answer(200, view)
    })
}

fn comments(input: &Value, view: &Value) -> Result<String, ApiError> {
    if input["revision"].as_str().is_none() || input["revision"] != view["revision"] {
        return Err(invalid("Refresh Review before sending comments."));
    }
    let rows = input["threads"]
        .as_array()
        .filter(|rows| !rows.is_empty() && rows.len() <= 256)
        .ok_or_else(|| invalid("Choose 1 to 256 comments."))?;
    let mut message = String::from("Please address these review comments:\n");
    for row in rows {
        let path = row["path"]
            .as_str()
            .filter(|p| !p.is_empty() && !p.contains(['\n', '\r']))
            .ok_or_else(|| invalid("Missing file path."))?;
        let line = row["line"]
            .as_u64()
            .ok_or_else(|| invalid("Missing line number."))?;
        let body = row["body"]
            .as_str()
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .ok_or_else(|| invalid("Empty comment."))?;
        message.push_str(&format!("\n{path}:{line}: {body}\n"));
        if message.len() > 65536 {
            return Err(invalid("Review comments exceed 64 KiB."));
        }
    }
    Ok(message)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn send_requires_current_revision_and_nonempty_comments() {
        let view = json!({"revision":"now"});
        let mut input = json!({"revision":"old","threads":[{"path":"src/main.rs","line":8,"body":"Explain this"}]});
        assert!(comments(&input, &view).is_err());
        input["revision"] = json!("now");
        assert!(
            comments(&input, &view)
                .unwrap()
                .contains("src/main.rs:8: Explain this")
        );
        input["threads"][0]["body"] = json!(" ");
        assert!(comments(&input, &view).is_err());
    }
}
