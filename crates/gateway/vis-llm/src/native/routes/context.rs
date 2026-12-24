//! Keep a project authorization flow bound to the registration that started it.
use super::input::Step;
use super::*;
use serde::Deserializer;
use serde_json::Map;
use std::{
    pin::Pin,
    sync::Mutex,
    task::{Context, Poll, Waker},
};
use vis_contract::{
    foreign::{count, fields, flag, integer, object, text, trimmed, words},
    provider::{LimitRow, SignInAnswer, SignInFlow, SignInKind, SignInStatus},
};
use vis_gateway_core::extensions::{ProviderBindings, ProviderCallback};

#[derive(Clone)]
pub(super) struct Flow {
    adapter: Arc<dyn ProviderRoutes>,
    owner: String,
    upstream_id: String,
    expires: i64,
}

impl Routes {
    pub(super) async fn project_operation(
        &self,
        op: ProviderOp,
        id: &str,
        context: Option<&str>,
        input: &Value,
    ) -> Result<Option<Value>, ApiError> {
        match op {
            ProviderOp::AuthCancel | ProviderOp::AuthComplete | ProviderOp::AuthPoll => {
                let step: Step = foreign::view(input);
                let Some(key) = &step.flow_id else {
                    return Ok(None);
                };
                let flow = {
                    let mut flows = self.project_flows.lock();
                    flows.retain(|_, flow| flow.expires > self.time.wall_ms());
                    // A follow-up uses the worker of the flow, not the query context.
                    if flows.get(key).is_some_and(|flow| flow.owner == id) {
                        if op == ProviderOp::AuthCancel {
                            flows.remove(key)
                        } else {
                            flows.get(key).cloned()
                        }
                    } else {
                        None
                    }
                };
                let Some(flow) = flow else {
                    return Ok(None);
                };
                let mut input = input.clone();
                set_flow(&mut input, flow.upstream_id);
                flow.adapter
                    .provider(op, Some(flow.owner), None, input)
                    .await
                    .map(Some)
            }
            ProviderOp::Status
            | ProviderOp::Limits
            | ProviderOp::Models
            | ProviderOp::Logout
            | ProviderOp::AuthStart => {
                let Some(context) = context else {
                    return Ok(None);
                };
                let Some(adapter) = self.hooks.project_provider(context, id).await? else {
                    return Ok(None);
                };
                if op != ProviderOp::AuthStart {
                    return adapter
                        .provider(op, Some(id.into()), None, input.clone())
                        .await
                        .map(Some);
                }
                let _guard = self.mutation.lock().await;
                {
                    let mut flows = self.project_flows.lock();
                    flows.retain(|_, flow| flow.expires > self.time.wall_ms());
                    if flows.len() >= 128 {
                        return Err(ApiError::new(
                            409,
                            "auth-busy",
                            "There are too many active sign-in flows.",
                        ));
                    }
                }
                let unavailable = || {
                    upstream(
                        "auth-failed",
                        "Could not authorize the provider. Try signing in again.",
                    )
                };
                let key = random_tag().map_err(|_| unavailable())?;
                let mut result = adapter
                    .provider(op, Some(id.into()), None, Value::Null)
                    .await?;
                let started: Started = foreign::view(&result);
                let upstream_id = started.flow_id.ok_or_else(unavailable)?;
                let now = self.time.wall_ms();
                let expires = started.expires_at.filter(|at| *at > now);
                let expires = expires.ok_or_else(unavailable)?;
                self.project_flows.lock().insert(
                    key.clone(),
                    Flow {
                        adapter,
                        owner: id.into(),
                        upstream_id,
                        expires,
                    },
                );
                set_flow(&mut result, key);
                Ok(Some(result))
            }
            _ => Ok(None),
        }
    }
}

/// Name the flow in the input or the answer of an adapter. Its other keys are open.
fn set_flow(body: &mut Value, id: String) {
    if let Some(fields) = body.as_object_mut() {
        fields.insert("flow_id".into(), Value::String(id));
    }
}

/// The flow that the adapter of a project provider starts.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Started {
    #[serde(deserialize_with = "trimmed")]
    flow_id: Option<String>,
    #[serde(deserialize_with = "integer")]
    expires_at: Option<i64>,
}

/// The registration of an installed provider.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Declaration {
    #[serde(deserialize_with = "fields")]
    callbacks: Option<Map<String, Value>>,
    #[serde(deserialize_with = "object")]
    preset: DeclaredPreset,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct DeclaredPreset {
    #[serde(deserialize_with = "words")]
    default_models: Vec<String>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Named {
    #[serde(deserialize_with = "trimmed")]
    name: Option<String>,
}

/// What an installed provider says of its limits.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Reported<'a> {
    #[serde(borrow, deserialize_with = "text")]
    status: Cow<'a, str>,
    #[serde(rename = "static", deserialize_with = "object")]
    fixed: Rates,
    #[serde(deserialize_with = "count")]
    rpm: Option<u64>,
    #[serde(deserialize_with = "count")]
    tpm: Option<u64>,
    #[serde(deserialize_with = "object")]
    dynamic: ReportedQuota,
    #[serde(deserialize_with = "limit_rows")]
    limits: Option<Vec<LimitRow>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Rates {
    #[serde(deserialize_with = "count")]
    rpm: Option<u64>,
    #[serde(deserialize_with = "count")]
    tpm: Option<u64>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct ReportedQuota {
    #[serde(deserialize_with = "limit_rows")]
    limits: Option<Vec<LimitRow>>,
}

/// The rows of a list that are limits.
fn limit_rows<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Vec<LimitRow>>, D::Error> {
    let Value::Array(rows) = Value::deserialize(from)? else {
        return Ok(None);
    };
    let rows = rows.into_iter();
    let limits = rows.filter_map(|row| serde_json::from_value(row).ok());
    Ok(Some(limits.take(32).collect()))
}

struct BoundProvider {
    id: String,
    bindings: Arc<dyn ProviderBindings>,
    auth: Lock<SignIn>,
    auth_lines: Arc<Mutex<Vec<String>>>,
}

/// The last sign-in of an installed provider.
#[derive(Default)]
enum SignIn {
    #[default]
    None,
    Runs(tokio::task::JoinHandle<bool>),
    Ended(bool),
}

impl SignIn {
    fn cancel(&mut self) {
        if let Self::Runs(task) = self {
            task.abort();
            *self = Self::None;
        }
    }

    /// Whether the sign-in was allowed. `None` while it runs.
    fn allowed(&mut self) -> Option<bool> {
        if let Self::Runs(task) = self {
            let mut cx = Context::from_waker(Waker::noop());
            let Poll::Ready(allowed) = Pin::new(task).poll(&mut cx) else {
                return None;
            };
            *self = Self::Ended(allowed.unwrap_or(false));
        }
        Some(matches!(self, Self::Ended(true)))
    }
}

impl Drop for BoundProvider {
    fn drop(&mut self) {
        self.auth.get_mut().cancel();
    }
}

pub(crate) fn bound_provider(
    bindings: Arc<dyn ProviderBindings>,
    id: &str,
) -> Option<Arc<dyn ProviderRoutes>> {
    bindings.provider(id)?;
    Some(Arc::new(BoundProvider {
        id: id.into(),
        bindings,
        auth: Lock::default(),
        auth_lines: Default::default(),
    }))
}

pub fn bound_status(result: Option<&Value>) -> AuthStatus {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Answer {
        #[serde(deserialize_with = "flag")]
        is_authenticated: Option<bool>,
    }
    let answer: Answer = result.map(foreign::view).unwrap_or_default();
    AuthStatus::new(AuthState::Unverified, answer.is_authenticated == Some(true))
}

pub fn bound_limits(id: &str, result: Option<&Value>, now: i64) -> LimitsReport {
    let mut report = empty_report(id, ReportStatus::Unsupported, now);
    let Some(result) = result.filter(|value| value.is_object()) else {
        return report;
    };
    let given: Reported<'_> = foreign::view(result);
    report.status = match ReportStatus::from_wire(&given.status) {
        Some(
            status @ (ReportStatus::Ok | ReportStatus::Unauthenticated | ReportStatus::Unsupported),
        ) => status,
        Some(ReportStatus::Error | ReportStatus::UnknownProvider) | None => ReportStatus::Error,
    };
    report.r#static.rpm = given.fixed.rpm.or(given.rpm);
    report.r#static.tpm = given.fixed.tpm.or(given.tpm);
    let limits = given.dynamic.limits.or(given.limits);
    report.dynamic.limits = limits.unwrap_or_default();
    report
}

fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .ok()
        .and_then(|d| d.as_millis().try_into().ok())
        .unwrap_or_default()
}

/// The lines of a sign-in prompt: one text or a list of them.
fn instructions(prompt: Value) -> Vec<String> {
    let mut lines = if let Value::String(line) = prompt {
        vec![line]
    } else {
        words(prompt).unwrap_or_default()
    };
    lines.retain(|line| !line.is_empty() && line.len() <= 2048);
    lines.truncate(16);
    lines
}

impl BoundProvider {
    fn with_auth_lines(&self, answer: SignInAnswer) -> SignInAnswer {
        let lines = self
            .auth_lines
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        SignInAnswer {
            instructions: Nullable::Value(lines.clone()),
            ..answer
        }
    }
}

impl ProviderRoutes for BoundProvider {
    fn provider(
        &self,
        op: ProviderOp,
        _: Option<String>,
        _: Option<String>,
        _: Value,
    ) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let unsupported = || {
                ApiError::new(
                    400,
                    "auth-unsupported",
                    "This operation is not available for the installed provider.",
                )
            };
            let id = &self.id;
            if op == ProviderOp::AuthCancel {
                self.auth.lock().cancel();
                return Ok(json!(SignInAnswer::new(SignInStatus::Cancelled)));
            }
            let declaration = self.bindings.provider(id).ok_or_else(|| {
                ApiError::new(
                    404,
                    "unknown-provider",
                    "The provider is no longer available.",
                )
            })?;
            let declaration: Declaration = foreign::view(declaration);
            let callbacks = declaration.callbacks.unwrap_or_default();
            let bound = |callback: ProviderCallback| callbacks.contains_key(callback.slot());
            Ok(match op {
                ProviderOp::Status => {
                    let result = if bound(ProviderCallback::Status) {
                        self.bindings.call(id, ProviderCallback::Status).await.ok()
                    } else {
                        None
                    };
                    json!({"status":bound_status(result.as_ref())})
                }
                ProviderOp::Models => {
                    let mut models = declaration.preset.default_models;
                    if bound(ProviderCallback::EnrichModels)
                        && let Ok(rows) =
                            self.bindings.call(id, ProviderCallback::EnrichModels).await
                    {
                        let rows = rows.as_array().into_iter().flatten();
                        let names = rows.filter_map(|row| foreign::view::<Named>(row).name);
                        for name in names.take(256) {
                            if !models.contains(&name) {
                                models.push(name);
                            }
                        }
                    }
                    json!(ProviderModels {
                        hidden_count: Some(0),
                        ..ProviderModels::new(models)
                    })
                }
                ProviderOp::Limits => {
                    let result = if bound(ProviderCallback::Limits) {
                        self.bindings.call(id, ProviderCallback::Limits).await.ok()
                    } else {
                        None
                    };
                    json!({"report":bound_limits(id, result.as_ref(), now_ms())})
                }
                ProviderOp::AuthStart if bound(ProviderCallback::Auth) => {
                    let prompt = if bound(ProviderCallback::AuthPrompt) {
                        self.bindings
                            .call(id, ProviderCallback::AuthPrompt)
                            .await
                            .unwrap_or_default()
                    } else {
                        Value::Null
                    };
                    let bindings = self.bindings.clone();
                    let provider = id.clone();
                    let flow_id = random_tag().map_err(|_| {
                        upstream("auth-failed", "Could not authorize the provider.")
                    })?;
                    let lines = self.auth_lines.clone();
                    let print = Arc::new(move |line: &str| {
                        let line = line.trim();
                        let mut lines = lines
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner);
                        if !line.is_empty() && line.len() <= 2048 && lines.len() < 16 {
                            lines.push(line.to_owned());
                        }
                    });
                    let task = async move {
                        let result = bindings.authorize(&provider, print).await;
                        result.is_ok_and(|result| is_signed_in(&result))
                    };
                    self.auth.replace(SignIn::Runs(tokio::spawn(task)));
                    let ends = now_ms().saturating_add(120_000);
                    json!(SignInFlow {
                        interval_ms: Some(1000),
                        instructions: Nullable::Value(instructions(prompt)),
                        ..SignInFlow::new(flow_id, id.clone(), SignInKind::Device, ends)
                    })
                }
                ProviderOp::AuthPoll => {
                    let allowed = self.auth.lock().allowed();
                    json!(self.with_auth_lines(sign_in_status(allowed)))
                }
                ProviderOp::Logout if bound(ProviderCallback::Logout) => {
                    self.bindings
                        .call(id, ProviderCallback::Logout)
                        .await
                        .map_err(|_| {
                            upstream("logout-failed", "Could not sign out the provider.")
                        })?;
                    json!(SignInAnswer::new(SignInStatus::LoggedOut))
                }
                _ => return Err(unsupported()),
            })
        })
    }
}

fn is_signed_in(result: &Value) -> bool {
    let word = result.as_str();
    result == true || matches!(word, Some("ok" | "already-authenticated" | "authenticated"))
}

fn sign_in_status(allowed: Option<bool>) -> SignInAnswer {
    match allowed {
        None => SignInAnswer::new(SignInStatus::Pending),
        Some(true) => SignInAnswer::new(SignInStatus::Ok),
        Some(false) => SignInAnswer {
            message: Nullable::Value("Could not authorize the provider.".into()),
            ..SignInAnswer::new(SignInStatus::Error)
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_gateway_core::testing::{race, ready};

    struct Bindings(Value);
    impl ProviderBindings for Bindings {
        fn provider(&self, _: &str) -> Option<&Value> {
            Some(&self.0)
        }
        fn call<'a>(&'a self, _: &'a str, _: ProviderCallback) -> ApiFuture<'a, Value> {
            Box::pin(async { Ok(Value::Null) })
        }
    }

    #[test]
    fn two_polls_at_once_both_see_the_sign_in() {
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let poll = |provider: &BoundProvider| {
            let result = ready(provider.provider(ProviderOp::AuthPoll, None, None, Value::Null));
            assert_eq!(result.unwrap()["status"], "ok");
        };
        race(
            || {
                let task = runtime.spawn(async { true });
                while !task.is_finished() {
                    runtime.block_on(tokio::task::yield_now());
                }
                BoundProvider {
                    id: "fixture".into(),
                    bindings: Arc::new(Bindings(json!({}))),
                    auth: Lock::new(SignIn::Runs(task)),
                    auth_lines: Default::default(),
                }
            },
            poll,
            poll,
            |provider| assert_eq!(provider.auth.lock().allowed(), Some(true)),
        );
    }
}
