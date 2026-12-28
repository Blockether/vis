//! Native session review. Only the interactive client may request workspace actions.
use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::ApiFuture,
    turns::{Call, Operation, Query, Submission},
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::borrow::Cow;
use vis_contract::{foreign, sessions::ReviewAction};

pub(super) const ROUTES: super::Area = &[(Method::Post, "/v1/sessions/:sid/review", review)];

fn review<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if req.agent_session().is_some() {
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
        let action = action(&input)?;
        let host = g
            .services()
            .review
            .as_ref()
            .ok_or_else(|| ApiError::new(503, "unavailable", "Review is unavailable."))?;
        let mut view = host.review(g, facts.clone(), input.clone()).await?;
        if action == ReviewAction::Send {
            let request = comments(&input, &view)?;
            g.services()
                .turns
                .call(Call {
                    op: Operation::Submit(Box::new(Submission {
                        request,
                        ..Default::default()
                    })),
                    session: facts,
                    turn_id: String::new(),
                    query: Query::for_request(req),
                })
                .await?;
            if let Some(view) = view.as_object_mut() {
                view.insert("message".into(), json!("Review sent to session."));
            }
        }
        answer(200, view)
    })
}

/// What a review request asks for.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Asked<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    action: Option<Cow<'a, str>>,
}

fn action(input: &Value) -> Result<ReviewAction, ApiError> {
    let Asked { action } = foreign::view(input);
    let action = action.ok_or_else(|| invalid("Missing Review action."))?;
    ReviewAction::from_wire(&action).ok_or_else(|| invalid("Unknown Review action."))
}

/// The comments of a person on the diff that they saw.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Comments<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    revision: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::rows")]
    threads: Vec<Thread<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Thread<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    path: Cow<'a, str>,
    #[serde(deserialize_with = "foreign::count")]
    line: Option<u64>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    body: Cow<'a, str>,
}

/// The part of a review that names its diff.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Shown<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    revision: Option<Cow<'a, str>>,
}

fn comments(input: &Value, view: &Value) -> Result<String, ApiError> {
    let input: Comments<'_> = foreign::view(input);
    let shown: Shown<'_> = foreign::view(view);
    if input.revision.is_none() || input.revision != shown.revision {
        return Err(invalid("Refresh Review before sending comments."));
    }
    if input.threads.is_empty() || input.threads.len() > 256 {
        return Err(invalid("Choose 1 to 256 comments."));
    }
    let mut message = String::from("Please address these review comments:\n");
    for Thread { path, line, body } in &input.threads {
        if path.is_empty() || path.contains(['\n', '\r']) {
            return Err(invalid("Missing file path."));
        }
        let line = line.ok_or_else(|| invalid("Missing line number."))?;
        let body = body.trim();
        if body.is_empty() {
            return Err(invalid("Empty comment."));
        }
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
    fn an_action_is_one_of_the_contract() {
        for name in [
            "read",
            "undo_checkpoint",
            "commit_push",
            "push_branch",
            "send",
        ] {
            assert!(action(&json!({"action": name})).is_ok(), "{name}");
        }
        assert!(
            action(&json!({"action": "send"})).is_ok_and(|action| action == ReviewAction::Send)
        );
        for (input, message) in [
            (json!({"action": "Send"}), "Unknown Review action."),
            (json!({"action": ""}), "Unknown Review action."),
            (json!({"action": {"send": null}}), "Missing Review action."),
            (json!({"action": null}), "Missing Review action."),
            (json!(["send"]), "Missing Review action."),
        ] {
            let error = action(&input).err().unwrap();
            assert_eq!(error.message(), message, "{input}");
        }
    }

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
