//! Keep a project authorization flow bound to the registration that started it.
use super::*;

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
                let Some(key) = text(&input["flow_id"]) else {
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
                input["flow_id"] = json!(flow.upstream_id);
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
                let upstream_id = text(&result["flow_id"]).ok_or_else(unavailable)?.to_owned();
                let now = self.time.wall_ms();
                let expires = result["expires_at"]
                    .as_i64()
                    .filter(|at| *at > now)
                    .ok_or_else(unavailable)?;
                self.project_flows.lock().insert(
                    key.clone(),
                    Flow {
                        adapter,
                        owner: id.into(),
                        upstream_id,
                        expires,
                    },
                );
                result["flow_id"] = json!(key);
                Ok(Some(result))
            }
            _ => Ok(None),
        }
    }
}

use std::{
    pin::Pin,
    sync::{Arc, Mutex},
    task::{Context, Poll, Waker},
};
use vis_gateway_core::extensions::{ProviderBindings, ProviderCallback};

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

pub fn bound_status(result: Option<&Value>) -> Value {
    match result.and_then(|value| value["is_authenticated"].as_bool()) {
        Some(true) => json!({"auth_state":"unverified","is_authenticated":true}),
        Some(false) => json!({"auth_state":"unverified","is_authenticated":false}),
        None => unknown_status(),
    }
}

pub fn bound_limits(id: &str, result: Option<&Value>, now: i64) -> Value {
    let mut report = empty_report(id, "unsupported", now);
    if let Some(result) = result.filter(|value| value.is_object()) {
        report["status"] = json!(match result["status"].as_str() {
            Some("ok") => "ok",
            Some("unauthenticated") => "unauthenticated",
            Some("unsupported") => "unsupported",
            _ => "error",
        });
        for field in ["rpm", "tpm"] {
            if let Some(count) = result["static"]
                .get(field)
                .and_then(Value::as_u64)
                .or_else(|| result.get(field).and_then(Value::as_u64))
            {
                let slot = &mut report["static"];
                if !slot.is_object() {
                    *slot = json!({});
                }
                if let Some(slot) = slot.as_object_mut() {
                    slot.insert(field.into(), json!(count));
                }
            }
        }
        if let Some(limits) = result["dynamic"]["limits"]
            .as_array()
            .or_else(|| result["limits"].as_array())
        {
            report["dynamic"]["limits"] = json!(
                limits
                    .iter()
                    .filter(|row| row["id"].is_string() && row["label"].is_string())
                    .take(32)
                    .collect::<Vec<_>>()
            );
        }
    }
    report
}

fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .ok()
        .and_then(|d| d.as_millis().try_into().ok())
        .unwrap_or_default()
}

fn instructions(result: &Value) -> Vec<&str> {
    let bound = |v: &Value| {
        v.as_str()
            .is_some_and(|line| !line.is_empty() && line.len() <= 2048)
    };
    if bound(result) {
        vec![result.as_str().unwrap_or_default()]
    } else {
        result
            .as_array()
            .into_iter()
            .flatten()
            .filter(|value| bound(value))
            .filter_map(Value::as_str)
            .take(16)
            .collect()
    }
}

impl BoundProvider {
    fn with_auth_lines(&self, mut result: Value) -> Value {
        result["instructions"] = json!(
            *self
                .auth_lines
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        );
        result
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
                return Ok(json!({"status":"cancelled"}));
            }
            let declaration = self.bindings.provider(id).ok_or_else(|| {
                ApiError::new(
                    404,
                    "unknown-provider",
                    "The provider is no longer available.",
                )
            })?;
            let bound = |callback: ProviderCallback| {
                declaration["callbacks"].get(callback.slot()).is_some()
            };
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
                    let mut models = declaration["preset"]["default_models"]
                        .as_array()
                        .into_iter()
                        .flatten()
                        .filter_map(Value::as_str)
                        .map(str::to_owned)
                        .collect::<Vec<_>>();
                    if bound(ProviderCallback::EnrichModels)
                        && let Ok(rows) =
                            self.bindings.call(id, ProviderCallback::EnrichModels).await
                    {
                        for name in rows
                            .as_array()
                            .into_iter()
                            .flatten()
                            .filter_map(|row| text(&row["name"]))
                            .take(256)
                        {
                            if !models.iter().any(|old| old == name) {
                                models.push(name.into());
                            }
                        }
                    }
                    json!({"models":models,"hidden_count":0})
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
                    let task = tokio::task::spawn_local(async move {
                        bindings
                            .authorize(&provider, print)
                            .await
                            .is_ok_and(|result| {
                                result == true
                                    || matches!(
                                        result.as_str(),
                                        Some("ok" | "already-authenticated" | "authenticated")
                                    )
                            })
                    });
                    self.auth.replace(SignIn::Runs(task));
                    json!({"flow_id":flow_id,"provider_id":id,"kind":"device","interval_ms":1000,"expires_at":now_ms().saturating_add(120_000),"instructions":instructions(&prompt)})
                }
                ProviderOp::AuthPoll => {
                    let allowed = self.auth.lock().allowed();
                    self.with_auth_lines(match allowed {
                        None => json!({"status":"pending"}),
                        Some(true) => json!({"status":"ok"}),
                        Some(false) => {
                            json!({"status":"error","message":"Could not authorize the provider."})
                        }
                    })
                }
                ProviderOp::Logout if bound(ProviderCallback::Logout) => {
                    self.bindings
                        .call(id, ProviderCallback::Logout)
                        .await
                        .map_err(|_| {
                            upstream("logout-failed", "Could not sign out the provider.")
                        })?;
                    json!({"status":"logged-out"})
                }
                _ => return Err(unsupported()),
            })
        })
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
