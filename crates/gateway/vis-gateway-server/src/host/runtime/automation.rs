//! Start a durable turn for one model-free extension callback.

use super::*;
use crate::host::extensions::{
    AutomationCall, InstalledContext, package::manifest::Declaration, run_automation,
};
use serde::Deserialize;
use vis_contract::{automations::AutomationOwner, open::or_default};
use vis_gateway_core::{
    automation::{AutomationActivation, AutomationRunner, declared},
    services::ApiFuture,
    store::{SettingOwner, StoreError},
};
use vis_guest::CallId;

type Owned = BTreeMap<(String, String), String>;
pub(super) type RuntimeCatalog = BTreeMap<String, Owned>;

impl AutomationRunner for Installed {
    fn runtime<'a>(&'a self, owner: &'a AutomationOwner) -> ApiFuture<'a, Option<String>> {
        Box::pin(async move {
            if !self.automation_runtimes.lock().contains_key(&owner.root) {
                let root = (!owner.root.is_empty()).then(|| owner.root.clone());
                // Only learn the catalog: sessions in this root may be mid-turn.
                let _ = self.reload_extensions(root, false).await;
            }
            Ok(self
                .automation_runtimes
                .lock()
                .get(&owner.root)
                .and_then(|rows| {
                    rows.get(&(owner.extension.clone(), owner.key.clone()))
                        .cloned()
                }))
        })
    }

    fn start<'a>(
        &'a self,
        facts: &'a SessionFacts,
        activation: AutomationActivation<'a>,
    ) -> ApiFuture<'a, String> {
        Box::pin(self.start_callback(facts, activation))
    }
}

impl Installed {
    pub(super) async fn sync_automations(
        &self,
        root: Option<&Path>,
        catalog: BTreeMap<String, (String, Declaration)>,
        complete: bool,
    ) -> Result<(), ApiError> {
        let root = root
            .map(|root| root.to_string_lossy().into_owned())
            .unwrap_or_default();
        let mut runtimes = BTreeMap::new();
        let mut rows = BTreeMap::new();
        for (name, (runtime, extension)) in catalog {
            runtimes.insert(name.clone(), runtime);
            rows.insert(name, declared(&extension.json));
        }
        let owned: Vec<_> = rows
            .iter()
            .flat_map(|(name, rows)| rows.iter().map(|row| (name.clone(), row.key.clone())))
            .collect();
        self.store
            .register_automation_callbacks(root.clone(), rows, complete, crate::server::wall_ms())
            .await?;
        let mut known = self.automation_runtimes.lock();
        let known = known.entry(root).or_default();
        known.retain(|(extension, _), _| !complete && !runtimes.contains_key(extension));
        for (extension, key) in owned {
            if let Some(runtime) = runtimes.get(&extension) {
                known.insert((extension, key), runtime.clone());
            }
        }
        Ok(())
    }

    async fn start_callback(
        &self,
        facts: &SessionFacts,
        activation: AutomationActivation<'_>,
    ) -> Result<String, ApiError> {
        let unavailable = || {
            ApiError::new(
                503,
                "automation-error",
                "The extension automation host is not available.",
            )
        };
        let Some(resources) = self.resources.clone() else {
            return Err(unavailable());
        };
        let AutomationActivation {
            owner,
            request,
            idempotency_key,
            timeout_ms,
            payload,
        } = activation;
        let run = idempotency_key
            .strip_prefix("automation-")
            .ok_or_else(unavailable)?;
        let payload = payload.as_object().cloned().ok_or_else(unavailable)?;
        let session = &facts.session;
        let settings = self
            .store
            .settings_read(SettingOwner::Session(session.id.clone()))
            .await?;
        let runtime = self.package(&session.runtime_id).ok_or_else(unavailable);
        let id = NativeRandom.uuid().map(CallId).ok_or_else(unavailable)?;
        let claim = self
            .store
            .begin_automation_callback(run.into(), owner.clone(), session.id.clone(), request)
            .await
            .map_err(|error| match error {
                StoreError::Conflict => ApiError::new(
                    409,
                    "automation-error",
                    "A turn is already running in this session.",
                ),
                error => error.into(),
            })?
            .ok_or_else(unavailable)?;
        let turn = claim.turn_id;
        if let Some(attempt) = claim.attempt_id {
            let runtime_root = runtime.as_ref().map(|row| row.root().to_owned());
            let root = facts.root.as_ref().map(PathBuf::from);
            let watch = self.extension_scopes.watch(
                &session.id,
                root,
                runtime_root.unwrap_or_default(),
                ConfigSources {
                    global: owner.root.is_empty(),
                    project: !owner.root.is_empty(),
                },
            );
            let call = AutomationCall {
                watch,
                owner: owner.clone(),
                root: facts.root.as_ref().map(PathBuf::from),
                sources: ConfigSources::from_saved(settings.get(vis_config::SESSION_SOURCES)),
                id,
                payload,
                timeout_ms,
            };
            let host = InstalledContext {
                store: self.store.clone(),
                session: session.id.clone(),
                attachments: Default::default(),
                gateway: self.gateway.lock().clone(),
            };
            let home = self.home.clone();
            let turn = turn.clone();
            crate::server::spawn(Box::pin(async move {
                let start = Instant::now();
                let reply = match runtime {
                    Ok(runtime) => run_automation(home, &resources, runtime, &host, call).await,
                    Err(_) => Err("The extension automation host is not available.".into()),
                };
                let outcome = reply.and_then(outcome);
                let duration = start.elapsed().as_millis().min(i64::MAX as u128) as i64;
                let _ = host
                    .store
                    .finish_automation_callback(turn, attempt, duration, outcome)
                    .await;
            }));
        }
        Ok(turn)
    }
}

/// The reply of a callback that uses the result of a slash command.
#[derive(Deserialize)]
#[serde(tag = "marker")]
enum Reply {
    #[serde(rename = "slash_result")]
    Slash {
        #[serde(default, deserialize_with = "or_default")]
        status: Option<String>,
        #[serde(default, deserialize_with = "or_default")]
        body: Option<String>,
        #[serde(default, deserialize_with = "or_default")]
        title: Option<String>,
    },
}

/// The answer of a callback. An empty one is silent.
fn outcome(reply: Value) -> Result<String, String> {
    fn text(value: Option<String>) -> Option<String> {
        let value = value?.trim().to_owned();
        Some(value).filter(|text| !text.is_empty())
    }
    let answer = match reply {
        Value::Null => None,
        Value::String(reply) => text(Some(reply)),
        reply => {
            let Ok(result) = Reply::deserialize(&reply) else {
                return Ok(reply.to_string());
            };
            let Reply::Slash {
                status,
                body,
                title,
            } = result;
            let message = text(body).or_else(|| text(title));
            if status.as_deref() == Some("error") {
                return Err(message.unwrap_or_else(|| "The automation callback failed.".into()));
            }
            message
        }
    };
    Ok(answer.unwrap_or_else(|| "[SILENT]".into()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_callback_answers_with_a_value_a_text_or_a_slash_result() {
        let slash = |status: &str, body: Value| {
            outcome(json!({"marker":"slash_result","status":status,"body":body,"title":" Done "}))
        };
        assert_eq!(outcome(Value::Null).unwrap(), "[SILENT]");
        assert_eq!(outcome(json!(" ready ")).unwrap(), "ready");
        assert_eq!(
            outcome(json!({"marker":"other"})).unwrap(),
            r#"{"marker":"other"}"#
        );
        assert_eq!(slash("ok", json!("Text")).unwrap(), "Text");
        assert_eq!(slash("ok", json!(7)).unwrap(), "Done");
        assert_eq!(slash("error", json!(null)).unwrap_err(), "Done");
    }
}
