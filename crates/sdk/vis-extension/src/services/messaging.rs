use serde::{Deserialize, Serialize};
use serde_json::Value;
pub use vis_contract::activity::{Content, Section, TextFormat, Verdict};
use vis_contract::extensions::EventReceipt;

use super::HostService;
use crate::{CallContext, Result};

#[derive(Debug, Default, Serialize)]
pub struct Activity<'a> {
    pub headline: &'a str,
    pub summary: &'a str,
    pub content: &'a [Content],
    #[serde(skip_serializing_if = "Option::is_none")]
    pub summary_format: Option<TextFormat>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub trail: Option<&'a [&'a str]>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub outcome: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub aside: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sections: Option<&'a [Section]>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub handle_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub verdict: Option<Verdict>,
}

#[derive(Debug, Clone, Copy, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum LogLevel {
    Trace,
    Debug,
    Info,
    Warn,
    Error,
}

#[derive(Debug, Clone, Copy, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum NoticeLevel {
    Info,
    Success,
    Warn,
    Error,
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Scope {
    Global,
    Session,
}

#[derive(Debug, Default, Serialize)]
pub struct Notice<'a> {
    pub text: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub title: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub level: Option<NoticeLevel>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub notice_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub scope: Option<Scope>,
}

#[derive(Debug, Deserialize)]
#[non_exhaustive]
pub struct Signal {
    pub topic: String,
    pub data: Value,
    pub scope: Scope,
    pub published_at: u64,
}

#[derive(Debug, Deserialize)]
pub struct Subscription {
    id: String,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case", tag = "op")]
enum Subscribe<'a> {
    Open {
        pattern: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        scope: Option<Scope>,
    },
    Poll {
        id: &'a str,
        wait_ms: u16,
    },
    Close {
        id: &'a str,
    },
}

#[derive(Serialize)]
struct Publish<'a, T> {
    topic: &'a str,
    data: T,
    scope: Scope,
}

#[derive(Deserialize)]
struct Polled {
    signal: Option<Signal>,
}
#[derive(Deserialize)]
struct Closed {
    is_closed: bool,
}

impl CallContext {
    pub async fn activity_publish(&self, presentation: Activity<'_>) -> Result<bool> {
        self.host_call(HostService::ActivityPublish, presentation)
            .await
    }

    pub async fn log(&self, level: LogLevel, message: &str) -> Result<()> {
        self.host_call(HostService::Log, (level, message)).await
    }

    pub async fn notify(&self, notice: Notice<'_>) -> Result<()> {
        self.host_call(HostService::Notify, notice).await
    }

    pub async fn bus_publish(
        &self,
        topic: &str,
        data: impl Serialize,
        scope: Scope,
    ) -> Result<u64> {
        let reply: EventReceipt = self
            .host_call(HostService::BusPublish, Publish { topic, data, scope })
            .await?;
        Ok(reply.delivered)
    }

    pub async fn bus_subscribe(&self, pattern: &str, scope: Option<Scope>) -> Result<Subscription> {
        self.host_call(
            HostService::BusSubscribe,
            Subscribe::Open { pattern, scope },
        )
        .await
    }

    /// Wait up to `timeout` for a signal. The wire carries at most 65.535 seconds.
    pub async fn bus_poll(
        &self,
        subscription: &Subscription,
        timeout: std::time::Duration,
    ) -> Result<Option<Signal>> {
        let reply: Polled = self
            .host_call(
                HostService::BusSubscribe,
                Subscribe::Poll {
                    id: &subscription.id,
                    wait_ms: u16::try_from(timeout.as_millis()).unwrap_or(u16::MAX),
                },
            )
            .await?;
        Ok(reply.signal)
    }

    pub async fn bus_close(&self, subscription: Subscription) -> Result<bool> {
        let reply: Closed = self
            .host_call(
                HostService::BusSubscribe,
                Subscribe::Close {
                    id: &subscription.id,
                },
            )
            .await?;
        Ok(reply.is_closed)
    }
}

#[cfg(test)]
mod tests {
    use super::{NoticeLevel, Scope};
    use crate::{HomeMode, services::files::AttachmentAudience, services::input::AskStatus};
    use serde_json::json;
    use vis_contract::{event, extension, extension_host::QuestionStatus, sessions, turns};

    /// The words that authors use are their own types, so a change of the wire does not
    /// change the public API. A new word on the wire needs a decision here.
    #[test]
    fn the_words_of_authors_are_the_words_of_the_wire() {
        use NoticeLevel::{Error, Info, Success, Warn};
        assert_eq!(
            json!([Info, Success, Warn, Error]),
            json!(event::NoticeLevel::ALL)
        );
        assert_eq!(
            json!([Scope::Session, Scope::Global]),
            json!(sessions::Reach::ALL)
        );
        use AttachmentAudience::{Both, Model, User};
        assert_eq!(
            json!([Both, User, Model]),
            json!(turns::AttachmentAudience::ALL)
        );
        assert_eq!(
            json!([HomeMode::Private, HomeMode::User]),
            json!(extension::HomeMode::ALL)
        );
        for word in QuestionStatus::ALL {
            let status = serde_json::from_value(json!(word)).unwrap();
            assert!(matches!(
                (word, status),
                (QuestionStatus::Answered, AskStatus::Answered)
                    | (QuestionStatus::Cancelled, AskStatus::Cancelled)
            ));
        }
    }
}
