//! Keep a project authorization flow bound to the registration that started it.
use super::*;
use serde::Deserializer;
use serde_json::Value;
use std::{
    pin::Pin,
    sync::Mutex,
    task::{Context, Poll, Waker},
};
use vis_contract::{
    foreign::{count, flag, object, text, words},
    provider::{LimitRow, SignInAnswer, SignInFlow, SignInKind, SignInStatus},
};
use vis_gateway_core::{
    extensions::{ProviderBindings, ProviderCallback, ProviderDeclaration},
    services::SignInStep,
};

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
        op: &ProviderOp,
        id: &str,
        context: Option<&str>,
    ) -> Result<Option<ProviderAnswer>, ApiError> {
        match op {
            ProviderOp::AuthStep { flow_id, step } => {
                let Some(key) = flow_id else {
                    return Ok(None);
                };
                let flow = {
                    let mut flows = self.project_flows.lock();
                    flows.retain(|_, flow| flow.expires > self.time.wall_ms());
                    // A follow-up uses the worker of the flow, not the query context.
                    if flows.get(key).is_some_and(|flow| flow.owner == id) {
                        if *step == SignInStep::Cancel {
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
                let op = ProviderOp::AuthStep {
                    flow_id: Some(flow.upstream_id),
                    step: step.clone(),
                };
                let target = ProviderTarget::primary(flow.owner);
                flow.adapter.provider(op, target).await.map(Some)
            }
            ProviderOp::Status
            | ProviderOp::Limits
            | ProviderOp::Logout(_)
            | ProviderOp::AuthStart(_) => {
                let Some(context) = context else {
                    return Ok(None);
                };
                let Some(adapter) = self.hooks.project_provider(context, id).await? else {
                    return Ok(None);
                };
                let target = ProviderTarget::primary(id);
                if !matches!(op, ProviderOp::AuthStart(_)) {
                    return adapter.provider(op.clone(), target).await.map(Some);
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
                let start = ProviderOp::AuthStart(None);
                let ProviderAnswer::Flow(mut flow) = adapter.provider(start, target).await? else {
                    return Err(unavailable());
                };
                if flow.expires_at <= self.time.wall_ms() {
                    return Err(unavailable());
                }
                let upstream_id = std::mem::replace(&mut flow.flow_id, key.clone());
                self.project_flows.lock().insert(
                    key,
                    Flow {
                        adapter,
                        owner: id.into(),
                        upstream_id,
                        expires: flow.expires_at,
                    },
                );
                Ok(Some(flow.into()))
            }
            _ => Ok(None),
        }
    }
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
    fn provider(&self, op: ProviderOp, _: ProviderTarget) -> ApiFuture<'_, ProviderAnswer> {
        Box::pin(async move {
            let unsupported = || {
                ApiError::new(
                    400,
                    "auth-unsupported",
                    "This operation is not available for the installed provider.",
                )
            };
            let id = &self.id;
            if let ProviderOp::AuthStep {
                step: SignInStep::Cancel,
                ..
            } = op
            {
                self.auth.lock().cancel();
                return Ok(SignInAnswer::new(SignInStatus::Cancelled).into());
            }
            let declaration = self.bindings.provider(id).ok_or_else(|| {
                ApiError::new(
                    404,
                    "unknown-provider",
                    "The provider is no longer available.",
                )
            })?;
            let declaration = ProviderDeclaration::read(declaration);
            let bound = |callback: ProviderCallback| declaration.has(callback.slot());
            Ok(match op {
                ProviderOp::Status => {
                    let result = if bound(ProviderCallback::Status) {
                        self.bindings.call(id, ProviderCallback::Status).await.ok()
                    } else {
                        None
                    };
                    let status = bound_status(result.as_ref());
                    ProviderStatus { status }.into()
                }
                ProviderOp::Limits => {
                    let result = if bound(ProviderCallback::Limits) {
                        self.bindings.call(id, ProviderCallback::Limits).await.ok()
                    } else {
                        None
                    };
                    let report = bound_limits(id, result.as_ref(), now_ms());
                    ProviderLimits { report }.into()
                }
                ProviderOp::AuthStart(_) if bound(ProviderCallback::Auth) => {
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
                    let flow = SignInFlow {
                        interval_ms: Some(1000),
                        instructions: Nullable::Value(instructions(prompt)),
                        ..SignInFlow::new(flow_id, id.clone(), SignInKind::Device, ends)
                    };
                    flow.into()
                }
                ProviderOp::AuthStep {
                    step: SignInStep::Poll,
                    ..
                } => {
                    let allowed = self.auth.lock().allowed();
                    self.with_auth_lines(sign_in_status(allowed)).into()
                }
                ProviderOp::Logout(_) if bound(ProviderCallback::Logout) => {
                    self.bindings
                        .call(id, ProviderCallback::Logout)
                        .await
                        .map_err(|_| {
                            upstream("logout-failed", "Could not sign out the provider.")
                        })?;
                    SignInAnswer::new(SignInStatus::LoggedOut).into()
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
    use serde_json::json;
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
            let op = ProviderOp::AuthStep {
                flow_id: None,
                step: SignInStep::Poll,
            };
            let result = ready(provider.provider(op, ProviderTarget::default()));
            let ProviderAnswer::SignIn(answer) = result.unwrap() else {
                panic!("A poll answers a status.");
            };
            assert_eq!(answer.status, SignInStatus::Ok);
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
