//! What a person or a client sends into a session: a message, and an edit of a queued one.
use crate::{ApiError, prompt::blank, routes::settings::ResponseSettings};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use vis_contract::{
    open::or_default,
    turns::{
        AttachmentPreview, RequestFile, TurnComment, TurnDelivery, TurnEditAction, TurnFeatures,
        TurnQueueEdit, TurnRequest,
    },
};

fn invalid(message: &'static str) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

/// A message that starts a turn. The queue saves it like this.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct Submission {
    /// Verified Space origin, never read from a turn request.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sharing: Option<super::Sharing>,
    /// Private queue metadata. The host sets it from the login, never from a body.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub author_person_id: Option<String>,
    /// Set by the scheduler, including when it targets an existing web session.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub automation: bool,
    #[serde(deserialize_with = "or_default")]
    pub request: String,
    pub idempotency_key: Option<String>,
    pub provider: Option<String>,
    pub model: Option<String>,
    pub reasoning_default: Option<String>,
    pub extra_body: Option<Map<String, Value>>,
    pub turn_features: Option<TurnFeatures>,
    pub attachments: Vec<RequestFile>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<TurnComment>,
    pub display_request: Option<String>,
    /// The root of this turn when it is not the session root. Only the gateway
    /// sets it: a `/skill:` turn of a skill of a nested project runs in that
    /// project. It is not a wire key.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub turn_root: Option<String>,
}

impl Submission {
    /// Add the text of saved comments, also to what a client shows of the message.
    pub fn add_comments(&mut self, comments: &str) {
        let texts = [Some(&mut self.request), self.display_request.as_mut()];
        for text in texts.into_iter().flatten() {
            if blank(text) {
                text.clear();
            } else {
                text.push_str("\n\n");
            }
            text.push_str(comments);
        }
    }

    /// A message that a person said in a live voice session.
    pub fn spoken(request: String, idempotency_key: String) -> Self {
        Self {
            request,
            idempotency_key: Some(idempotency_key),
            turn_features: Some(TurnFeatures {
                voice_projection: Some(true),
                voice_segments: Some(true),
                ..TurnFeatures::default()
            }),
            ..Self::default()
        }
    }

    /// Take what the message does not name from the settings of its session.
    pub fn take_settings(&mut self, settings: ResponseSettings) {
        let ResponseSettings {
            reasoning_level,
            features: saved,
        } = settings;
        let extra = self.extra_body.as_ref();
        let names = |keys: &[&str]| {
            extra.is_some_and(|extra| keys.iter().any(|key| extra.contains_key(*key)))
        };
        let has_tier = names(&["service_tier"]);
        let has_thinking = self.reasoning_default.is_some()
            || names(&[
                "output_config",
                "reasoning",
                "reasoning_effort",
                "thinking",
                "thinkingConfig",
            ]);
        let features = self.turn_features.get_or_insert_default();
        // One thinking level replaces the other, so a message that names one gets neither.
        if !has_thinking && features.reasoning_effort.is_none() {
            self.reasoning_default = reasoning_level;
            features.reasoning_effort = saved.reasoning_effort;
        }
        if !has_tier && features.codex_fast_mode.is_none() {
            features.codex_fast_mode = saved.codex_fast_mode;
        }
        for (value, saved) in [
            (&mut features.refusal_fallback, saved.refusal_fallback),
            (&mut features.provider_fallback, saved.provider_fallback),
            (
                &mut features.vision_fallback_describe,
                saved.vision_fallback_describe,
            ),
        ] {
            *value = value.or(saved);
        }
    }

    pub fn live_voice(&self) -> bool {
        let features = self.turn_features.as_ref();
        features.is_some_and(|features| {
            features.voice_projection == Some(true) && features.voice_segments == Some(true)
        })
    }
}

/// The message of a request.
impl TryFrom<TurnRequest> for Submission {
    type Error = ApiError;

    fn try_from(body: TurnRequest) -> Result<Self, ApiError> {
        let request = body.request.into_value().unwrap_or_default();
        let comments = body.comments.unwrap_or_default();
        // The saved comments of an app can be all that a message has.
        if blank(&request) && comments.is_empty() {
            return Err(invalid("request must be a non-blank string"));
        }
        Ok(Self {
            request,
            idempotency_key: body.idempotency_key,
            provider: body.provider,
            model: body.model,
            reasoning_default: body.reasoning_default.into_value(),
            extra_body: body.extra_body,
            turn_features: body.turn_features,
            attachments: body.attachments.unwrap_or_default(),
            comments,
            display_request: body.display_request.into_value(),
            ..Self::default()
        })
    }
}

/// How a client shows a message: its short text and its files.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Previews {
    pub request: Option<String>,
    pub attachments: Vec<AttachmentPreview>,
}

/// A change of a queued message.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueEdit {
    pub author_person_id: Option<String>,
    pub request: Option<String>,
    pub display_request: Option<String>,
    pub attachments: Option<Vec<RequestFile>>,
    /// Previews of the new request and attachments, resolved by the host.
    pub previews: Previews,
    pub deliver: Option<TurnDelivery>,
    pub queue_position: Option<usize>,
    pub action: Option<TurnEditAction>,
    /// The random UUID of the client that holds the row.
    pub token: Option<String>,
}

/// The edit of a request. A field that is there must have text or a place.
impl TryFrom<TurnQueueEdit> for QueueEdit {
    type Error = ApiError;

    fn try_from(body: TurnQueueEdit) -> Result<Self, ApiError> {
        let request = body.request.into_value();
        let display_request = body.display_request.into_value();
        let has_change = request.is_some()
            || display_request.is_some()
            || body.attachments.is_some()
            || body.deliver.is_some()
            || body.queue_position.is_some()
            || body.edit_action.is_some();
        if !has_change {
            return Err(invalid(
                "request, display_request, attachments, deliver, queue_position or edit_action is required",
            ));
        }
        if request.as_deref().is_some_and(blank) {
            return Err(invalid("request must be a non-blank string"));
        }
        if body.edit_token.as_deref().is_some_and(blank) {
            return Err(invalid("edit_token must be a non-blank string"));
        }
        let needs_token = matches!(
            body.edit_action,
            Some(TurnEditAction::Hold | TurnEditAction::Cancel)
        );
        if needs_token && body.edit_token.is_none() {
            return Err(invalid(
                "edit_token is required to hold or drop a queued turn",
            ));
        }
        if body.queue_position == Some(0) {
            return Err(invalid("queue_position must be a positive integer"));
        }
        let place = |place| usize::try_from(place).unwrap_or(usize::MAX);
        Ok(Self {
            author_person_id: None,
            request,
            display_request,
            attachments: body.attachments,
            previews: Previews::default(),
            deliver: body.deliver,
            queue_position: body.queue_position.map(place),
            action: body.edit_action,
            token: body.edit_token,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::{sessions::ModelPref, turns::ThinkingDisplay};

    fn refusal<T: std::fmt::Debug>(read: Result<T, ApiError>) -> String {
        let error = read.unwrap_err();
        assert_eq!((error.status, error.kind()), (400, "invalid-request"));
        error.message().to_owned()
    }

    fn submit(body: Value) -> Result<Submission, ApiError> {
        Submission::try_from(serde_json::from_value::<TurnRequest>(body).unwrap())
    }

    fn change(body: Value) -> Result<QueueEdit, ApiError> {
        QueueEdit::try_from(serde_json::from_value::<TurnQueueEdit>(body).unwrap())
    }

    #[test]
    fn a_body_cannot_set_what_the_gateway_sets() {
        for (key, value) in [
            ("automation", json!(true)),
            ("turn_root", json!("/")),
            ("author_person_id", json!("other")),
            ("author_kind", json!("user")),
        ] {
            let mut body = json!({"request":"run"});
            body[key] = value;
            assert!(
                serde_json::from_value::<TurnRequest>(body).is_err(),
                "{key}"
            );
        }
        for body in [
            json!({}),
            json!({"request":null}),
            json!({"request":" \n"}),
            json!({"request":"","comments":[]}),
        ] {
            let message = "request must be a non-blank string";
            assert_eq!(refusal(submit(body)), message);
        }
    }

    #[test]
    fn a_saved_message_keeps_what_the_gateway_set() {
        let mut message = submit(json!({"request":"run"})).unwrap();
        for key in ["automation", "author_person_id", "turn_root", "comments"] {
            assert_eq!(json!(message).get(key), None, "{key}");
        }
        message.automation = true;
        message.author_person_id = Some("member".into());
        message.turn_root = Some("/repo/web".into());
        let saved = json!(message);
        assert_eq!(
            serde_json::from_value::<Submission>(saved).unwrap(),
            message
        );
    }

    /// The queue and the checkpoints keep a message as text.
    #[test]
    fn the_features_of_a_message_have_their_shape() {
        let read = |features: &str| {
            let body = format!(r#"{{"request":"run","turn_features":{features}}}"#);
            serde_json::from_str::<TurnRequest>(&body)
                .map(|body| Submission::try_from(body).unwrap())
        };
        let stored = r#"{"thinking_display":"omitted","is_model_chosen":true,"retry":false,
            "pin_account":"b","model_priority":[{"provider":"p","model":"m","account":"b"}]}"#;
        let stored = read(stored).unwrap();
        let pin = ModelPref {
            account: Some("b".into()),
            ..ModelPref::new("p".into(), "m".into())
        };
        let features = TurnFeatures {
            thinking_display: Some(ThinkingDisplay::Omitted),
            is_model_chosen: Some(true),
            retry: Some(false),
            pin_account: Some("b".into()),
            model_priority: Some(vec![pin]),
            ..TurnFeatures::default()
        };
        assert_eq!(stored.turn_features.as_ref(), Some(&features));
        let row = json!(stored).to_string();
        assert_eq!(serde_json::from_str::<Submission>(&row).unwrap(), stored);

        assert_eq!(read("null").unwrap().turn_features, None);
        assert_eq!(
            read("{}").unwrap().turn_features,
            Some(TurnFeatures::default())
        );
        for body in ["1", "true", r#""retry""#, r#"{"retry":"no"}"#] {
            assert!(read(body).is_err(), "{body}");
        }
    }

    #[test]
    fn only_a_spoken_message_is_live_voice() {
        assert!(Submission::spoken("run".into(), "key".into()).live_voice());
        let half = json!({"request":"run","turn_features":{"voice_projection":true}});
        assert!(!submit(half).unwrap().live_voice());
    }

    #[test]
    fn comments_come_after_the_text_of_a_message() {
        let comment = json!({"view_id":"v","node_id":"n","thread_id":"t"});
        let body = json!({"request":"  ","display_request":"shown","comments":[comment]});
        let mut message = submit(body).unwrap();
        message.add_comments("draft");
        assert_eq!(message.request, "draft");
        assert_eq!(message.display_request.as_deref(), Some("shown\n\ndraft"));
    }

    #[test]
    fn a_message_keeps_its_comments() {
        let comment = json!({"view_id":"v","node_id":"n","thread_id":"t"});
        let body = json!({"request":"run","comments":[comment]});
        let message = submit(body).unwrap();
        assert_eq!(json!(message.comments), json!([comment]));
        assert_eq!(
            serde_json::from_value::<Submission>(json!(message)).unwrap(),
            message
        );
    }

    #[test]
    fn each_wrong_field_of_an_edit_has_its_own_message() {
        let token = "edit_token must be a non-blank string";
        for (body, message) in [
            (
                json!({}),
                "request, display_request, attachments, deliver, queue_position or edit_action is required",
            ),
            (
                json!({"request":null}),
                "request, display_request, attachments, deliver, queue_position or edit_action is required",
            ),
            (json!({"request":" "}), "request must be a non-blank string"),
            (json!({"edit_action":"save","edit_token":" "}), token),
            (
                json!({"queue_position":0}),
                "queue_position must be a positive integer",
            ),
            (
                json!({"edit_action":"hold"}),
                "edit_token is required to hold or drop a queued turn",
            ),
            (json!({"edit_action":"hold","edit_token":""}), token),
        ] {
            assert_eq!(refusal(change(body.clone())), message, "{body}");
        }
        let edit = change(json!({"queue_position":2,"deliver":"turn_end"})).unwrap();
        assert_eq!(
            (edit.queue_position, edit.deliver),
            (Some(2), Some(TurnDelivery::TurnEnd))
        );
    }
}
