//! The answers of the relay. A grant is a bearer credential, so no type here prints itself.
use super::{Config, Response, payload, providers::Provider};
use serde::Serialize;
use vis_contract::push::{ApnsEnvironment, DevicePlatform};

redacted!(Body, Refused, Granted, Delivery, Health);

#[derive(Serialize)]
#[serde(untagged)]
pub enum Body {
    Nothing,
    Health(Box<Health>),
    Granted(Box<Granted>),
    Delivery(Delivery),
    Refused(Refused),
}

#[derive(Serialize)]
pub struct Refused {
    error: Refusal,
}

#[derive(Serialize)]
struct Refusal {
    code: &'static str,
    message: String,
}

#[derive(Serialize)]
pub struct Granted {
    pub(super) grant: String,
    pub(super) relay_url: String,
    pub(super) platform: DevicePlatform,
    pub(super) environment: ApnsEnvironment,
    /// Unix milliseconds.
    pub(super) expires_at: u64,
}

/// What the phone company did with a push.
#[derive(Serialize)]
pub struct Delivery {
    pub(super) is_delivered: bool,
    /// The status that the phone company gave, or 0 without an answer.
    pub(super) status: u16,
    pub(super) reason: String,
    /// Only a delivered push: whether its text was too long for the phone company.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) is_truncated: Option<bool>,
    /// Only a delivered push: the Apple server that took it.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) environment: Option<ApnsEnvironment>,
    /// The device does not take pushes any more. Absent while it may take them.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub(super) is_dead: bool,
}

#[derive(Serialize)]
pub struct Health {
    is_ok: bool,
    service: &'static str,
    is_accepting_grants: bool,
    apns: Apple,
    fcm: Google,
    limits: Limits,
}

#[derive(Default, Serialize)]
struct Apple {
    is_available: bool,
    topic: Option<String>,
    environment: Option<ApnsEnvironment>,
}

#[derive(Default, Serialize)]
struct Google {
    is_available: bool,
    project_id: Option<String>,
}

#[derive(Serialize)]
#[expect(clippy::struct_field_names, reason = "the names are on the wire")]
struct Limits {
    max_request_bytes: u32,
    max_apns_payload_bytes: usize,
    max_fcm_payload_bytes: usize,
}

impl Health {
    pub(super) fn new(env: &Config, is_accepting_grants: bool, max_request_bytes: u32) -> Self {
        let mut health = Self {
            is_ok: true,
            service: "vis-companion-relay",
            is_accepting_grants,
            apns: Apple::default(),
            fcm: Google::default(),
            limits: Limits {
                max_request_bytes,
                max_apns_payload_bytes: payload::MAX_BYTES,
                max_fcm_payload_bytes: payload::MAX_BYTES,
            },
        };
        for provider in [true, false]
            .into_iter()
            .filter_map(|apple| Provider::load(env, apple))
        {
            match provider {
                Provider::Apple { topic, .. } => {
                    let named = super::var(env, super::Var::RelayApnsDefaultEnv);
                    health.apns = Apple {
                        is_available: true,
                        topic: Some(topic),
                        environment: Some(ApnsEnvironment::read(named)),
                    };
                }
                Provider::Google { project, .. } => {
                    health.fcm = Google {
                        is_available: true,
                        project_id: Some(project),
                    };
                }
            }
        }
        health
    }
}

impl Response {
    pub fn refused(status: u16, code: &'static str, message: impl Into<String>) -> Self {
        let message = message.into();
        Self {
            status,
            body: Body::Refused(Refused {
                error: Refusal { code, message },
            }),
        }
    }
}
