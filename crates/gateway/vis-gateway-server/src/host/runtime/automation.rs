//! Start a durable turn for one model-free extension callback.

use super::*;
use crate::host::extensions::{AutomationCall, InstalledContext, run_automation};
use vis_gateway_core::{
    automation::{AutomationActivation, AutomationRunner, Owner},
    services::ApiFuture,
    store::{SettingOwner, StoreError},
};
use vis_guest::CallId;

type Owned = BTreeMap<(String, String), String>;
pub(super) type RuntimeCatalog = BTreeMap<String, Owned>;

impl AutomationRunner for Installed {
    fn runtime<'a>(&'a self, owner: &'a Owner) -> ApiFuture<'a, Option<String>> {
        Box::pin(async move {
            if !self.automation_runtimes.borrow().contains_key(&owner.root) {
                let root = (!owner.root.is_empty()).then(|| owner.root.clone());
                // Only learn the catalog: sessions in this root may be mid-turn.
                let _ = self.reload_extensions(root, false).await;
            }
            Ok(self
                .automation_runtimes
                .borrow()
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
        catalog: BTreeMap<String, (String, Value)>,
        complete: bool,
    ) -> Result<(), ApiError> {
        let root = root
            .map(|root| root.to_string_lossy().into_owned())
            .unwrap_or_default();
        let stored = catalog
            .iter()
            .map(|(name, (_, row))| (name.clone(), row["automations"].clone()))
            .collect();
        let now = i64::try_from(crate::server::wall_ms()).unwrap_or(i64::MAX);
        self.store
            .register_automation_callbacks(root.clone(), stored, complete, now)
            .await?;
        let mut runtimes = self.automation_runtimes.borrow_mut();
        let known = runtimes.entry(root).or_default();
        known.retain(|(extension, _), _| !complete && !catalog.contains_key(extension));
        for (name, (runtime, extension)) in catalog {
            let keys = extension
                .get("automations")
                .and_then(Value::as_array)
                .into_iter()
                .flatten()
                .filter_map(|row| row.get("key").and_then(Value::as_str));
            for key in keys {
                known.insert((name.clone(), key.to_owned()), runtime.clone());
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
                gateway: self.gateway.borrow().clone(),
            };
            let home = self.home.clone();
            let turn = turn.clone();
            crate::server::spawn_local(Box::pin(async move {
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

fn outcome(reply: Value) -> Result<String, String> {
    fn text(value: &Value) -> Option<&str> {
        value.as_str().map(str::trim).filter(|s| !s.is_empty())
    }
    let answer = match reply {
        Value::Null => None,
        Value::String(_) => text(&reply),
        _ if reply["marker"] == "slash_result" => {
            let message = text(&reply["body"]).or_else(|| text(&reply["title"]));
            if reply["status"] == "error" {
                return Err(message.unwrap_or("The automation callback failed.").into());
            }
            message
        }
        _ => return Ok(reply.to_string()),
    };
    Ok(answer.unwrap_or("[SILENT]").into())
}
