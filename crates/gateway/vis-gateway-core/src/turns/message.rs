//! What a person or a client sends into a session: a message, and an edit of a queued one.
use crate::{ApiError, prompt::blank, routes::settings::ResponseSettings};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use serde_json::{Map, Value};
use vis_contract::{
    foreign,
    open::{fitting_rows, or_default},
    turns::{
        AttachmentPreview, RequestFile, TurnComment, TurnDelivery, TurnEditAction, TurnFeatures,
        features,
    },
};

fn invalid(message: &'static str) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

/// A message that starts a turn. The queue saves it like this.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct Submission {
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
    pub reasoning_default: Value,
    pub extra_body: Option<Map<String, Value>>,
    #[serde(deserialize_with = "features")]
    pub turn_features: Option<TurnFeatures>,
    pub attachments: Vec<RequestFile>,
    #[serde(
        deserialize_with = "fitting_rows",
        skip_serializing_if = "Vec::is_empty"
    )]
    pub comments: Vec<TurnComment>,
    pub display_request: Option<String>,
    /// The root of this turn when it is not the session root. Only the gateway
    /// sets it: a `/skill:` turn of a skill of a nested project runs in that
    /// project. It is not a wire key.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub turn_root: Option<String>,
}

impl Submission {
    /// The message in the body of a request.
    pub fn read(body: Value) -> Result<Self, ApiError> {
        refuse_author(&body)?;
        if !body.is_object() {
            return Err(invalid("invalid request"));
        }
        let message: Self = serde_json::from_value(body).map_err(|_| invalid("invalid request"))?;
        // The saved comments of an app can be all that a message has.
        if blank(&message.request) && message.comments.is_empty() {
            return Err(invalid("request must be a non-blank string"));
        }
        Ok(Self {
            automation: false,
            turn_root: None,
            ..message
        })
    }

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
        let has_thinking = !self.reasoning_default.is_null()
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
            self.reasoning_default = reasoning_level.map_or(Value::Null, Value::from);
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

/// The gateway sets the author of a message. A body that names one is refused.
fn refuse_author(body: &Value) -> Result<(), ApiError> {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Named {
        #[serde(deserialize_with = "foreign::given")]
        author: Option<Value>,
        #[serde(deserialize_with = "foreign::given")]
        author_kind: Option<Value>,
        #[serde(deserialize_with = "foreign::given")]
        author_person_id: Option<Value>,
        #[serde(deserialize_with = "foreign::given")]
        author_session_id: Option<Value>,
    }
    let named: Named = foreign::view(body);
    let author = named.author.or(named.author_kind);
    let author = author
        .or(named.author_person_id)
        .or(named.author_session_id);
    if author.is_some() {
        return Err(invalid("The gateway sets the message author."));
    }
    Ok(())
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

impl QueueEdit {
    /// The edit in the body of a request. A key that is there must fit, also with a null.
    pub fn read(body: Value) -> Result<Self, ApiError> {
        #[derive(Default, Deserialize)]
        #[serde(default)]
        struct Body {
            #[serde(deserialize_with = "foreign::given")]
            request: Option<Value>,
            #[serde(deserialize_with = "foreign::given")]
            display_request: Option<Value>,
            #[serde(deserialize_with = "foreign::given")]
            attachments: Option<Value>,
            #[serde(deserialize_with = "foreign::given")]
            deliver: Option<Value>,
            #[serde(deserialize_with = "foreign::given")]
            queue_position: Option<Value>,
            #[serde(deserialize_with = "foreign::given")]
            edit_action: Option<Value>,
            #[serde(deserialize_with = "foreign::given")]
            edit_token: Option<Value>,
        }
        refuse_author(&body)?;
        let body: Body = foreign::view(body);
        let has_change = body.request.is_some()
            || body.display_request.is_some()
            || body.attachments.is_some()
            || body.deliver.is_some()
            || body.queue_position.is_some()
            || body.edit_action.is_some();
        if !has_change {
            return Err(invalid(
                "request, display_request, attachments, deliver, queue_position or edit_action is required",
            ));
        }
        let action = field(body.edit_action, "edit_action must be hold, cancel or save")?;
        let token = text(body.edit_token, "edit_token must be a non-blank string")?;
        if matches!(action, Some(TurnEditAction::Hold | TurnEditAction::Cancel)) && token.is_none()
        {
            return Err(invalid(
                "edit_token is required to hold or drop a queued turn",
            ));
        }
        let place: Option<std::num::NonZeroU64> = field(
            body.queue_position,
            "queue_position must be a positive integer",
        )?;
        let files: Option<Vec<Value>> = field(body.attachments, "attachments must be an array")?;
        let files = files.map(|rows| {
            let rows = rows.into_iter().map(RequestFile::deserialize);
            rows.collect::<Result<_, _>>()
                .map_err(|_| invalid("each attachment must be an object"))
        });
        Ok(Self {
            author_person_id: None,
            request: text(body.request, "request must be a non-blank string")?,
            display_request: field(body.display_request, "display_request must be a string")?,
            attachments: files.transpose()?,
            previews: Previews::default(),
            deliver: field(body.deliver, "deliver must be turn_end or next_iteration")?,
            queue_position: place.map(|place| usize::try_from(place.get()).unwrap_or(usize::MAX)),
            action,
            token,
        })
    }
}

fn field<T: DeserializeOwned>(
    value: Option<Value>,
    message: &'static str,
) -> Result<Option<T>, ApiError> {
    let value = value.map(serde_json::from_value).transpose();
    value.map_err(|_| invalid(message))
}

/// A text that is more than spaces.
fn text(value: Option<Value>, message: &'static str) -> Result<Option<String>, ApiError> {
    let text: Option<String> = field(value, message)?;
    if text.as_deref().is_some_and(blank) {
        return Err(invalid(message));
    }
    Ok(text)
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

    #[test]
    fn a_body_cannot_name_an_author() {
        for key in [
            "author",
            "author_kind",
            "author_person_id",
            "author_session_id",
        ] {
            let body = json!({"request":"run",(key):null});
            let named = "The gateway sets the message author.";
            assert_eq!(refusal(Submission::read(body.clone())), named);
            assert_eq!(refusal(QueueEdit::read(body)), named);
        }
    }

    #[test]
    fn a_body_cannot_set_what_the_gateway_sets() {
        let body = json!({"request":"run","automation":true,"turn_root":"/","other":1});
        let message = Submission::read(body).unwrap();
        let plain = Submission {
            request: "run".into(),
            ..Default::default()
        };
        assert_eq!(message, plain);
        for body in [json!([]), json!("run"), json!({"request":"run","model":1})] {
            assert_eq!(refusal(Submission::read(body)), "invalid request");
        }
        for body in [json!({}), json!({"request":42}), json!({"request":" \n"})] {
            let message = "request must be a non-blank string";
            assert_eq!(refusal(Submission::read(body)), message);
        }
    }

    #[test]
    fn a_saved_message_keeps_what_the_gateway_set() {
        let mut message = Submission::read(json!({"request":"run"})).unwrap();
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

    /// A client can send any feature. The queue and the checkpoints keep the old ones as text.
    #[test]
    fn a_feature_that_does_not_fit_counts_as_absent() {
        let read = |features: &str| {
            let body = format!(r#"{{"request":"run","turn_features":{features}}}"#);
            Submission::read(serde_json::from_str(&body).unwrap())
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

        let odd = r#"{"n":18446744073709551615,"a":{"b":[null]},"retry":"no",
            "thinking_display":7,"prefer_providers":["p"]}"#;
        let features = TurnFeatures {
            prefer_providers: Some(vec!["p".into()]),
            ..TurnFeatures::default()
        };
        assert_eq!(read(odd).unwrap().turn_features, Some(features));
        assert_eq!(read("null").unwrap().turn_features, None);
        assert_eq!(
            read("{}").unwrap().turn_features,
            Some(TurnFeatures::default())
        );
        for body in ["[]", "1", "true", r#""retry""#] {
            assert_eq!(refusal(read(body)), "invalid request");
        }
    }

    #[test]
    fn only_a_spoken_message_is_live_voice() {
        assert!(Submission::spoken("run".into(), "key".into()).live_voice());
        let half = json!({"request":"run","turn_features":{"voice_projection":true}});
        assert!(!Submission::read(half).unwrap().live_voice());
    }

    #[test]
    fn comments_come_after_the_text_of_a_message() {
        let comment = json!({"view_id":"v","node_id":"n","thread_id":"t"});
        let body = json!({"request":"  ","display_request":"shown","comments":[comment]});
        let mut message = Submission::read(body).unwrap();
        message.add_comments("draft");
        assert_eq!(message.request, "draft");
        assert_eq!(message.display_request.as_deref(), Some("shown\n\ndraft"));
    }

    #[test]
    fn a_comment_of_another_shape_does_not_stop_a_message() {
        let comment = json!({"view_id":"v","node_id":"n","thread_id":"t"});
        let body = json!({"request":"run","comments":[1, comment, {"view_id":"v"}]});
        let message = Submission::read(body).unwrap();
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
                json!([]),
                "request, display_request, attachments, deliver, queue_position or edit_action is required",
            ),
            (json!({"request":" "}), "request must be a non-blank string"),
            (
                json!({"request":null}),
                "request must be a non-blank string",
            ),
            (
                json!({"display_request":1}),
                "display_request must be a string",
            ),
            (json!({"attachments":{}}), "attachments must be an array"),
            (
                json!({"attachments":[1]}),
                "each attachment must be an object",
            ),
            (
                json!({"deliver":"now"}),
                "deliver must be turn_end or next_iteration",
            ),
            (
                json!({"queue_position":0}),
                "queue_position must be a positive integer",
            ),
            (
                json!({"queue_position":1.5}),
                "queue_position must be a positive integer",
            ),
            (
                json!({"edit_action":"drop"}),
                "edit_action must be hold, cancel or save",
            ),
            (
                json!({"edit_action":"hold"}),
                "edit_token is required to hold or drop a queued turn",
            ),
            (json!({"edit_action":"hold","edit_token":""}), token),
            (json!({"edit_action":"save","edit_token":null}), token),
        ] {
            assert_eq!(refusal(QueueEdit::read(body.clone())), message, "{body}");
        }
        let edit = QueueEdit::read(json!({"queue_position":2,"deliver":"turn_end"})).unwrap();
        assert_eq!(
            (edit.queue_position, edit.deliver),
            (Some(2), Some(TurnDelivery::TurnEnd))
        );
    }
}
