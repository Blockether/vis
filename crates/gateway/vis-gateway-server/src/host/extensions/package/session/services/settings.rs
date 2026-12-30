//! Read only the setting IDs of the approved package.

use crate::host::extensions::package::{
    gateway_call::{given, shaped},
    manifest::Declaration,
};
use serde::Deserialize;
use serde_json::Value;
use std::{
    borrow::Cow,
    path::{Path, PathBuf},
    sync::Weak,
};
use tokio::sync::{mpsc, oneshot};
use vis_config::{
    Config, ConfigSources, SettingSpec, Tier,
    settings::{Layer, ToggleRow},
};
use vis_contract::settings::SettingScope;
use vis_gateway_core::{Gateway, store::SettingOwner};
use vis_tools::worker::host::HostFailure;

pub(in super::super) struct Settings {
    root: String,
    session_root: Option<String>,
    specs: Vec<SettingSpec>,
    reads: Option<mpsc::Sender<Read>>,
}

/// A setting that a worker reads, with its own default value.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Wanted {
    id: String,
    #[serde(deserialize_with = "given")]
    default: Option<Value>,
}

impl Wanted {
    fn read(payload: Value) -> Option<Self> {
        match payload {
            Value::String(id) => Some(Self { id, default: None }),
            payload => shaped(payload),
        }
    }
}

struct Read {
    spec: SettingSpec,
    reply: oneshot::Sender<Value>,
}

/// The settings of a package, and a sentence about each row that Vis leaves out.
pub(in super::super) fn declarations(
    declaration: &Declaration,
    project: bool,
) -> (Vec<SettingSpec>, Vec<String>) {
    let mut left_out = Vec::new();
    let specs = declaration
        .settings
        .iter()
        .filter_map(|row| {
            let external = row.is_external();
            let spec = SettingSpec::extension(&row.row, &declaration.name, external);
            let mut leave_out = |reason: &dyn std::fmt::Display| {
                left_out.push(format!("Setting \"{}\" is left out: {reason}.", row.id));
            };
            let mut spec = spec.inspect_err(|error| leave_out(error)).ok()?;
            if (project || external) && spec.is_secret {
                leave_out(&if project {
                    "a project extension cannot have a secret"
                } else {
                    "an extension cannot keep a secret itself"
                });
                return None;
            }
            if project {
                let mut have_project = false;
                spec.scopes.retain_mut(|scope| {
                    if matches!(scope, SettingScope::Global | SettingScope::Project) {
                        *scope = SettingScope::Project;
                        !std::mem::replace(&mut have_project, true)
                    } else {
                        true
                    }
                });
            }
            Some(spec)
        })
        .collect();
    (specs, left_out)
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
                crate::server::spawn(Box::pin(async move {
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

    pub(super) fn root(&self, payload: &Value) -> Result<String, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        Ok(self.root.clone())
    }

    pub(super) fn session_root(&self, payload: &Value) -> Result<Option<String>, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        Ok(self.session_root.clone())
    }

    pub(super) fn files(&self, payload: &Value) -> Result<Option<Vec<String>>, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        let root = self.session_root.as_deref();
        Ok(root.and_then(|root| crate::server::vc_files(Path::new(root))))
    }

    pub(super) fn read(&self, payload: Value) -> Result<Value, HostFailure> {
        let wanted = Wanted::read(payload).ok_or(HostFailure)?;
        let Some(spec) = self.specs.iter().rev().find(|spec| spec.id == wanted.id) else {
            return Ok(Value::Null);
        };
        if spec.is_external {
            return Ok(wanted
                .default
                .and_then(|value| spec.coerce(&value).map(Cow::into_owned))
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
        (SettingScope::Global, Tier::GlobalYaml),
        (SettingScope::Global, Tier::State),
        (SettingScope::Project, Tier::ProjectYaml),
        (SettingScope::Project, Tier::Overlay),
    ] {
        layers.push(Layer {
            scope,
            raw: cfg.layer(tier),
            stored: None,
        });
    }
    let store = &services.store;
    let session = if sid.is_empty() {
        None
    } else {
        store
            .settings_read(SettingOwner::Session(sid.into()))
            .await
            .ok()
    };
    if let Some(stored) = session.as_ref() {
        layers.push(Layer {
            scope: SettingScope::Session,
            raw: &Value::Null,
            stored: Some(stored),
        });
    }
    ToggleRow::resolve(Cow::Owned(spec), &layers, usize::MAX).into_value()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::host::extensions::package::manifest::declared;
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
            let result = json!(settings.session_root(&Value::Null).unwrap());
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
                assert!(settings.files(&Value::Null).unwrap().is_none());
            }
        }
    }

    #[test]
    fn a_setting_that_vis_leaves_out_gives_its_name_and_the_reason() {
        let declaration = declared(json!({"name":"fixture", "settings":[
            {"id":"mode","label":"Mode","default":false,"group":"Fixture tools"},
            {"id":"tint","label":"Tint","type":"object","default":{},"editor":"tint"},
            {"id":"token","label":"Token","type":"string","default":"","is_secret":true}
        ]}));
        let (specs, left_out) = declarations(&declaration, true);
        let kept: Vec<_> = specs.iter().map(|spec| spec.id.as_str()).collect();
        assert_eq!(kept, ["mode"]);
        let [tint, token] = left_out.as_slice() else {
            panic!("{left_out:?}");
        };
        assert!(
            tint.starts_with("Setting \"tint\" is left out: unknown variant `tint`"),
            "{tint}"
        );
        assert!(
            token.starts_with("Setting \"token\" is left out: a project"),
            "{token}"
        );
        assert_eq!(declarations(&declaration, false).1.len(), 1);
    }

    #[test]
    fn only_declared_external_settings_accept_a_typed_fallback() {
        let declaration = declared(json!({"name":"fixture", "settings":[
            {"id":"ordinary","label":"Ordinary","default":false},
            {"id":"external","label":"External","default":false,"read":"read","write":"write"}
        ]}));
        let root = Path::new("/fixture");
        let (specs, left_out) = declarations(&declaration, true);
        assert_eq!(left_out, Vec::<String>::new());
        assert_eq!(specs[0].scopes, [SettingScope::Project]);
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
            assert_eq!(settings.read(payload.clone()).unwrap(), result);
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
        assert!(settings.read(json!({"invalid":0,"default":true})).is_err());
    }
}
