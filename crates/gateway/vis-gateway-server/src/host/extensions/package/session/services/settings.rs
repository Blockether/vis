//! Read only the setting IDs of the approved package.

use serde_json::Value;
use std::{
    path::{Path, PathBuf},
    rc::Weak,
};
use tokio::sync::{mpsc, oneshot};
use vis_config::{
    Config, ConfigSources, SettingSpec, Tier,
    settings::{Layer, ToggleRow},
};
use vis_gateway_core::{Gateway, store::SettingOwner};
use vis_guest::native::HostFailure;

pub(in super::super) struct Settings {
    root: String,
    session_root: Option<String>,
    specs: Vec<SettingSpec>,
    reads: Option<mpsc::Sender<Read>>,
}

struct Read {
    spec: SettingSpec,
    reply: oneshot::Sender<Value>,
}

pub(in super::super) fn declarations(declaration: &Value, project: bool) -> Vec<SettingSpec> {
    declaration["settings"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|row| {
            let external = row["read"].is_string() && row["write"].is_string();
            let mut spec = SettingSpec::extension(row, declaration["name"].as_str()?, external)?;
            if (project || external) && spec.is_secret {
                return None;
            }
            if project {
                let mut have_project = false;
                spec.scopes.retain_mut(|scope| {
                    if scope == "global" || scope == "project" {
                        *scope = "project".into();
                        !std::mem::replace(&mut have_project, true)
                    } else {
                        true
                    }
                });
            }
            Some(spec)
        })
        .collect()
}

impl Settings {
    pub(in super::super) fn start(
        root: &Path,
        project_root: Option<PathBuf>,
        specs: Vec<SettingSpec>,
        gateway: Weak<Gateway>,
        sid: String,
        sources: ConfigSources,
    ) -> Self {
        let session_root = project_root
            .as_ref()
            .map(|root| root.to_string_lossy().into_owned());
        let reads = (gateway.strong_count() > 0 && specs.iter().any(|spec| !spec.is_external))
            .then(|| {
                let (send, mut recv) = mpsc::channel::<Read>(1);
                crate::server::spawn_local(Box::pin(async move {
                    while let Some(Read { spec, reply }) = recv.recv().await {
                        let value = match gateway.upgrade() {
                            Some(gateway) => {
                                resolve(&gateway, project_root.as_deref(), &sid, sources, spec)
                                    .await
                            }
                            None => spec.default,
                        };
                        let _ = reply.send(value);
                    }
                }));
                send
            });
        Self {
            root: root.to_string_lossy().into_owned(),
            session_root,
            specs,
            reads,
        }
    }

    pub(super) fn root(&self, payload: &Value) -> Result<Value, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        Ok(Value::String(self.root.clone()))
    }

    pub(super) fn session_root(&self, payload: &Value) -> Result<Value, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        Ok(self.session_root.clone().map_or(Value::Null, Value::String))
    }

    pub(super) fn files(&self, payload: &Value) -> Result<Value, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        Ok(serde_json::json!(self.session_root.as_deref().and_then(
            |root| { crate::server::vc_files(Path::new(root)) }
        )))
    }

    pub(super) fn read(&self, payload: &Value) -> Result<Value, HostFailure> {
        let (id, fallback) = if let Some(id) = payload.as_str() {
            (id, None)
        } else if let Some(row) = payload.as_object().filter(|row| row.len() == 2) {
            (
                row.get("id").and_then(Value::as_str).ok_or(HostFailure)?,
                Some(row.get("default").ok_or(HostFailure)?),
            )
        } else {
            return Err(HostFailure);
        };
        let Some(spec) = self.specs.iter().rev().find(|spec| spec.id == id) else {
            return Ok(Value::Null);
        };
        if spec.is_external {
            return Ok(fallback
                .and_then(|value| spec.coerce(value))
                .unwrap_or_else(|| spec.default.clone()));
        }
        let Some(reads) = &self.reads else {
            return Ok(spec.default.clone());
        };
        let (reply, result) = oneshot::channel();
        reads
            .try_send(Read {
                spec: spec.clone(),
                reply,
            })
            .map_err(|_| HostFailure)?;
        result.blocking_recv().map_err(|_| HostFailure)
    }
}

// Resolve the approved ID without reading the catalog or running its callbacks.
async fn resolve(
    gateway: &Gateway,
    project_root: Option<&Path>,
    sid: &str,
    sources: ConfigSources,
    spec: SettingSpec,
) -> Value {
    let services = gateway.services();
    let config = &services.configuration;
    let mut paths = config.paths.clone();
    paths.root = project_root.and_then(Path::to_str).map(str::to_owned);
    let Ok(cfg) = Config::read(config.files.clone(), paths, sources).await else {
        return spec.default;
    };
    let mut layers = vec![];
    for (scope, tier) in [
        ("global", Tier::GlobalYaml),
        ("global", Tier::State),
        ("project", Tier::ProjectYaml),
        ("project", Tier::Overlay),
    ] {
        layers.push(Layer {
            scope,
            raw: cfg.layer(tier),
            stored: None,
        });
    }
    let store = &services.store;
    let group = if sid.is_empty() {
        None
    } else {
        store
            .session_get(sid.into())
            .await
            .ok()
            .flatten()
            .and_then(|row| row.session.group_id)
    };
    let group = match group {
        Some(id) => store.settings_read(SettingOwner::Group(id)).await.ok(),
        None => None,
    };
    let session = if sid.is_empty() {
        None
    } else {
        store
            .settings_read(SettingOwner::Session(sid.into()))
            .await
            .ok()
    };
    for (scope, stored) in [("group", group.as_ref()), ("session", session.as_ref())] {
        if let Some(stored) = stored {
            layers.push(Layer {
                scope,
                raw: &Value::Null,
                stored: Some(stored),
            });
        }
    }
    ToggleRow::resolve(spec, &layers, usize::MAX)
        .current()
        .value
        .clone()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_testkit::assert_schema;

    #[test]
    fn session_roots_come_from_the_bound_session_not_the_worker() {
        let root = Path::new("/scratch");
        let bound = PathBuf::from("/project");
        for (root_bound, expected) in [(None, Value::Null), (Some(bound), json!("/project"))] {
            let settings = Settings::start(
                root,
                root_bound,
                vec![],
                Weak::new(),
                String::new(),
                ConfigSources::default(),
            );
            let result = settings.session_root(&Value::Null).unwrap();
            assert_eq!(result, expected);
            for schema in ["session-root_service", "project-root_service"] {
                assert_schema(
                    "extension-host",
                    schema,
                    &json!({"payload":null,"result":result}),
                );
            }
            assert!(settings.session_root(&json!("/different")).is_err());
            assert!(settings.files(&json!("/different")).is_err());
            if expected.is_null() {
                assert_eq!(settings.files(&Value::Null).unwrap(), Value::Null);
            }
        }
    }

    #[test]
    fn only_declared_external_settings_accept_a_typed_fallback() {
        let declaration = json!({"name":"fixture", "settings":[
            {"id":"ordinary","label":"Ordinary","default":false},
            {"id":"external","label":"External","default":false,"read":"read","write":"write"}
        ]});
        let root = Path::new("/fixture");
        let specs = declarations(&declaration, true);
        assert_eq!(specs[0].scopes, ["project"]);
        let settings = Settings::start(
            root,
            Some(root.to_owned()),
            specs,
            Weak::new(),
            String::new(),
            ConfigSources::default(),
        );
        for (payload, result) in [
            (json!("missing"), Value::Null),
            (json!({"id":"missing","default":true}), Value::Null),
            (json!({"id":"ordinary","default":true}), json!(false)),
            (json!({"id":"external","default":"yes"}), json!(true)),
            (json!({"id":"external","default":[]}), json!(false)),
        ] {
            assert_eq!(settings.read(&payload).unwrap(), result);
            assert_schema(
                "extension-host",
                "setting_service",
                &json!({"payload":payload,"result":result}),
            );
        }
        let result = settings.root(&Value::Null).unwrap();
        assert_schema(
            "extension-host",
            "setting_root_service",
            &json!({"payload":null,"result":result}),
        );
        assert_eq!(result, "/fixture");
        assert!(settings.read(&json!({"invalid":0,"default":true})).is_err());
    }
}
