//! Dispatch services for the installed extension, not an identity in a worker frame.

pub(super) mod activity;
mod attachments;
mod bus;
mod contracts;
pub(in crate::host) use contracts::problems as contract_problems;
mod gateway_stream;
mod host_exec;
mod input;
mod interactive;
mod language;
mod relay;
mod scratch;
pub(super) mod settings;
mod speech;
mod ui_media;
pub(super) use attachments::AttachmentAccess;
pub(super) use bus::Bus;
pub(in crate::host) use host_exec::end_all as end_host_programs;
pub(super) use interactive::Interactive;
pub(super) use relay::{Relay, WorkerPeer};
pub(in crate::host) use relay::{release_session, reload};
pub(in crate::host) use ui_media::reply as ui_media_fields;

use crate::review::history;
use crate::store::NativeStore;
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    sync::{
        Arc, Mutex, PoisonError,
        atomic::{AtomicBool, Ordering},
    },
};
use vis_gateway_core::{extensions::AuthPrint, turns::State};
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_guest::{CallId, HostResult};

/// The ID is minted for this extension worker, not supplied by the session guest.
#[derive(Clone, Default)]
pub(super) struct CallProvider(Arc<Mutex<BTreeMap<String, ProviderCall>>>);

struct ProviderCall {
    provider: String,
    auth: Option<AuthPrint>,
}

pub(super) struct ProviderScope<'a>(&'a CallProvider, &'a CallId);
impl Drop for ProviderScope<'_> {
    fn drop(&mut self) {
        self.0
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .remove(&self.1.0);
    }
}

impl CallProvider {
    pub(super) fn begin<'a>(&'a self, call: &'a CallId, provider: String) -> ProviderScope<'a> {
        self.begin_call(call, provider, None)
    }

    pub(super) fn begin_call<'a>(
        &'a self,
        call: &'a CallId,
        provider: String,
        auth: Option<AuthPrint>,
    ) -> ProviderScope<'a> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .insert(call.0.clone(), ProviderCall { provider, auth });
        ProviderScope(self, call)
    }

    fn get(&self, call: Option<&CallId>) -> Option<String> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(&call?.0)
            .map(|context| context.provider.clone())
    }

    fn auth(&self, call: &CallId) -> Option<AuthPrint> {
        self.0.lock().ok()?.get(&call.0)?.auth.clone()
    }
}

pub(super) struct Services {
    language: Option<language::Worker>,
    store: NativeStore,
    owner: String,
    attachments: Option<AttachmentAccess>,
    interactive: Option<Interactive>,
    automation_input: Option<Arc<AtomicBool>>,
    bus: Option<Bus>,
    settings: Option<settings::Settings>,
    provider: CallProvider,
    nested: Option<super::nested::Door>,
    scratch: Option<scratch::Directories>,
    state_directory: Option<String>,
    host_env: Vec<String>,
    host_exec: Option<host_exec::Approved>,
    caller: Option<(String, crate::store::guest_files::Active)>,
}

#[derive(Clone, Copy)]
enum Service {
    Get,
    Set,
    Delete,
    Keys,
    Items,
    Update,
    Clear,
    Pop,
    Setting,
    SettingRoot,
    SessionRoot,
    Affected,
    Build,
    VcFiles,
    TempDir,
    StateDir,
    HostEnv,
    HostExec,
    Log,
    ContractProblems,
    UiMedia,
    Caller,
    ContextProvider,
    HookEnv,
    ProviderAuthPrint,
    SecretReveal,
    SecretForget,
    ToolCall,
    Attachment(attachments::Door),
    Interactive(interactive::Door),
    Bus(bus::Door),
}

impl Service {
    fn named(name: &str) -> Option<Self> {
        Some(match name {
            "state-get" => Self::Get,
            "state-set" => Self::Set,
            "state-delete" => Self::Delete,
            "state-keys" => Self::Keys,
            "state-items" => Self::Items,
            "state-update" => Self::Update,
            "state-clear" => Self::Clear,
            "state-pop" => Self::Pop,
            "setting" => Self::Setting,
            "setting-root" => Self::SettingRoot,
            "session-root" | "project-root" => Self::SessionRoot,
            "language-affected" => Self::Affected,
            "language-build" => Self::Build,
            "vc-files" => Self::VcFiles,
            "temp-dir" => Self::TempDir,
            "state-dir" => Self::StateDir,
            "host-env" => Self::HostEnv,
            "host-exec" => Self::HostExec,
            "log" => Self::Log,
            "contract-problems" => Self::ContractProblems,
            "ui-media" => Self::UiMedia,
            "caller" => Self::Caller,
            "model-list" => Self::Bus(bus::Door::ModelList),
            "notify" => Self::Bus(bus::Door::Notify),
            "context-provider" => Self::ContextProvider,
            "context-detached" => Self::Bus(bus::Door::ContextDetached),
            "hook-env" => Self::HookEnv,
            "provider-auth-print" => Self::ProviderAuthPrint,
            "tool-call" => Self::ToolCall,
            vis_guest::runtime::services::ACTIVITY_PUBLISH => {
                Self::Interactive(interactive::Door::Activity)
            }
            "live" => Self::Interactive(interactive::Door::Live),
            "ask-form" => Self::Interactive(interactive::Door::Form),
            "ask" => Self::Interactive(interactive::Door::Ask),
            "input-cancel" => Self::Interactive(interactive::Door::Input),
            "secret-reveal" => Self::SecretReveal,
            "secret-forget" => Self::SecretForget,
            "bus-publish" => Self::Bus(bus::Door::Publish),
            "bus-subscribe" => Self::Bus(bus::Door::Subscribe),
            "gateway-request" => Self::Bus(bus::Door::SdkRequest),
            "attachment-upload" => Self::Bus(bus::Door::AttachmentUpload),
            "speech" => Self::Bus(bus::Door::SpeechWorkflow),
            _ => {
                if let Some(door) = speech::Door::named(name) {
                    Self::Bus(bus::Door::Speech(door))
                } else if let Some(door) = gateway_stream::Door::named(name) {
                    Self::Bus(bus::Door::GatewayStream(door))
                } else {
                    Self::Attachment(attachments::Door::named(name)?)
                }
            }
        })
    }

    fn operation(self, mut payload: Value) -> Option<State> {
        if payload.is_null() {
            return match self {
                Self::Keys | Self::Items => Some(State::List),
                Self::Clear => Some(State::Clear),
                _ => None,
            };
        }
        let fields = payload.as_object_mut()?;
        let key = |fields: &mut serde_json::Map<String, Value>| {
            let key = fields.remove("key")?;
            Some(key.as_str().filter(|s| !s.trim().is_empty())?.to_owned())
        };
        let operation = match self {
            Self::Get => State::Get(key(fields)?),
            Self::Set => State::Set(key(fields)?, fields.remove("value")?),
            Self::Delete => State::Delete(key(fields)?),
            Self::Update => State::Update(fields.remove("values")?.as_object()?.clone()),
            Self::Pop => State::Pop(key(fields)?, Value::Null),
            _ => return None,
        };
        fields.is_empty().then_some(operation)
    }
}

impl Services {
    pub(super) fn with_provider(mut self, provider: CallProvider) -> Self {
        self.provider = provider;
        self
    }

    pub(super) fn new(store: NativeStore, owner: String) -> Self {
        Self {
            store,
            owner,
            language: None,
            attachments: None,
            interactive: None,
            automation_input: None,
            bus: None,
            settings: None,
            provider: CallProvider::default(),
            nested: None,
            scratch: None,
            state_directory: None,
            host_env: vec![],
            host_exec: None,
            caller: None,
        }
    }

    pub(super) fn with_caller(mut self, host: &super::HostContext) -> Self {
        if !host.session.is_empty() {
            self.caller = Some((host.session.clone(), host.attachments.clone()));
        }
        self
    }

    pub(super) fn with_nested(mut self, nested: Option<super::nested::Door>) -> Self {
        self.nested = nested;
        self
    }

    pub(super) fn with_attachments(mut self, access: AttachmentAccess) -> Self {
        self.attachments = Some(access);
        self
    }

    pub(super) fn with_interactive(
        mut self,
        interactive: Option<Interactive>,
        automation_input: Option<Arc<AtomicBool>>,
    ) -> Self {
        self.interactive = interactive;
        self.automation_input = automation_input;
        self
    }

    pub(super) fn with_bus(mut self, bus: Option<Bus>) -> Self {
        self.bus = bus;
        self
    }

    pub(super) fn with_settings(mut self, settings: settings::Settings) -> Self {
        self.settings = Some(settings);
        self
    }

    pub(super) fn with_scratch(mut self, root: std::path::PathBuf, owner: super::Scratch) -> Self {
        self.scratch = Some(scratch::Directories::new(root, owner));
        self
    }

    pub(super) fn with_state_directory(mut self, directory: Option<String>) -> Self {
        self.state_directory = directory;
        self
    }

    pub(super) fn with_host_env(mut self, names: &Value) -> Self {
        self.host_env = names
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
            .map(str::to_owned)
            .collect();
        self
    }

    pub(super) fn with_host_exec(
        mut self,
        allowed: BTreeMap<String, super::approval::Program>,
        home: std::path::PathBuf,
        session_root: Option<std::path::PathBuf>,
        vis_home: Option<std::path::PathBuf>,
    ) -> Self {
        let state = self.state_directory.as_ref().map(std::path::PathBuf::from);
        self.host_exec = host_exec::Approved::new(allowed, home, session_root, state, vis_home);
        self
    }

    fn state_directory(&self, payload: Value) -> Result<Value, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        Ok(json!(self.state_directory.as_ref().ok_or(HostFailure)?))
    }

    fn state(&self, service: Service, payload: Value) -> Result<Value, HostFailure> {
        let op = service.operation(payload).ok_or(HostFailure)?;
        let value = self
            .store
            .extension_state(self.owner.clone(), op)
            .map_err(|_| HostFailure)?;
        let keys = match service {
            Service::Keys => true,
            Service::Items => false,
            _ => return Ok(value),
        };
        let mut entries: Vec<_> = value.as_object().ok_or(HostFailure)?.iter().collect();
        entries.sort_unstable_by(|a, b| a.0.encode_utf16().cmp(b.0.encode_utf16()));
        Ok(Value::Array(
            entries
                .into_iter()
                .map(|(key, value)| {
                    if keys {
                        json!(key)
                    } else {
                        json!([key, value])
                    }
                })
                .collect(),
        ))
    }
}

impl HostCalls for Services {
    fn allows_extension_service(&self, name: &str) -> bool {
        match Service::named(name) {
            Some(Service::Interactive(_)) => {
                self.interactive.is_some() || self.automation_input.is_some()
            }
            Some(Service::SecretReveal | Service::SecretForget) => self.interactive.is_some(),
            Some(Service::Bus(bus::Door::GatewayStream(_))) => {
                self.bus.as_ref().is_some_and(Bus::streams_enabled)
            }
            Some(
                Service::UiMedia | Service::Bus(bus::Door::Speech(_) | bus::Door::SpeechWorkflow),
            ) => self
                .bus
                .as_ref()
                .is_some_and(Bus::installed_services_enabled),
            Some(Service::Bus(bus::Door::ContextDetached)) => true,
            Some(Service::Bus(_)) => self.bus.is_some(),
            Some(Service::Affected | Service::Build) => self.language.is_some(),
            Some(Service::ToolCall) => self.nested.is_some(),
            Some(Service::TempDir) => self.scratch.is_some(),
            Some(Service::StateDir) => self.state_directory.is_some(),
            Some(Service::HostEnv) => !self.host_env.is_empty(),
            Some(Service::HostExec) => self.host_exec.is_some(),
            Some(
                Service::Setting | Service::SettingRoot | Service::SessionRoot | Service::VcFiles,
            ) => self.settings.is_some(),
            Some(_) => true,
            None => false,
        }
    }

    fn close_extension_signals(&self, call: Option<&CallId>) {
        if let Some(bus) = &self.bus {
            bus.close(call.cloned());
        }
    }

    fn close_extension_call(&self, call: Option<&CallId>) {
        if let Some(worker) = &self.language {
            worker.close(call);
        }
        if let Some(scratch) = &self.scratch {
            scratch.close(call);
        }
    }

    fn close_extension_inputs(&self, call: Option<&CallId>) {
        if let Some(interactive) = &self.interactive {
            interactive.close(call);
        }
    }

    fn close_extension_lane(&self) {
        if let Some(bus) = &self.bus {
            bus.reset();
        }
        self.close_extension_call(None);
        if let Some(interactive) = &self.interactive {
            interactive.reset();
        }
    }

    fn extension_reply_is_masked(&self, call: &CallId, value: &Value) -> bool {
        self.interactive
            .as_ref()
            .is_some_and(|interactive| interactive.secrets.is_masked(call, value))
    }

    fn call(
        &self,
        mut request: HostRequest,
        cancel: CallbackCancel,
    ) -> Result<HostResult, HostFailure> {
        let [payload] = <[Value; 1]>::try_from(std::mem::take(&mut request.arguments.args))
            .map_err(|_| HostFailure)?;
        let service = Service::named(&request.tool).ok_or(HostFailure)?;
        if cancel.is_cancelled() {
            return Err(HostFailure);
        }
        let verdict = matches!(service, Service::Interactive(interactive::Door::Input))
            && payload["op"] == "validate";
        if !verdict && self.extension_reply_is_masked(&request.active_block, &payload) {
            return Err(HostFailure);
        }
        if let Service::Attachment(door) = service {
            return self
                .attachments
                .as_ref()
                .ok_or(HostFailure)?
                .call(door, request, payload, cancel);
        }
        if matches!(service, Service::Interactive(interactive::Door::Activity))
            && self.interactive.is_none()
        {
            return Ok(HostResult::Value {
                value: Value::Bool(false),
            });
        }
        if matches!(service, Service::Interactive(_))
            && let Some(asked) = &self.automation_input
        {
            asked.store(true, Ordering::Relaxed);
            return Ok(HostResult::Error {
                error: super::automation::cannot_ask().into(),
                error_data: None,
                cancelled: Some(true),
            });
        }
        if let Service::Interactive(door) = service {
            return self.interactive.as_ref().ok_or(HostFailure)?.call(
                door,
                request.active_block,
                payload,
                cancel,
            );
        }
        if let Service::Bus(door) = service {
            if matches!(door, bus::Door::ContextDetached)
                && (!payload.is_null() || self.bus.is_none())
            {
                return payload
                    .is_null()
                    .then_some(HostResult::Value {
                        value: Value::Bool(false),
                    })
                    .ok_or(HostFailure);
            }
            return self.bus.as_ref().ok_or(HostFailure)?.call(
                door,
                request.active_block,
                payload,
                cancel,
            );
        }
        if let Service::ToolCall = service {
            return self.nested.as_ref().ok_or(HostFailure)?.call(
                request.active_block,
                payload,
                cancel,
            );
        }
        if let Service::HostExec = service {
            return Ok(host_exec::call(self.host_exec.as_ref(), payload, &cancel));
        }
        let value = match service {
            Service::Affected => self
                .language
                .as_ref()
                .ok_or(HostFailure)?
                .affected(&payload, &cancel)?,
            Service::Build => self.language.as_ref().ok_or(HostFailure)?.build(
                &request.active_block,
                &payload,
                &cancel,
                self.scratch.as_ref().map(scratch::Directories::root),
            )?,
            Service::HostEnv => {
                let name = payload.as_str().ok_or(HostFailure)?;
                if !self.host_env.iter().any(|allowed| allowed == name) {
                    return Ok(HostResult::Error {
                        error: "Declare the environment name in the extension contract.".into(),
                        error_data: None,
                        cancelled: None,
                    });
                }
                json!(std::env::var(name).ok())
            }
            Service::StateDir => self.state_directory(payload)?,
            Service::TempDir => self.scratch.as_ref().ok_or(HostFailure)?.open(
                request.active_block,
                payload,
                cancel,
            )?,
            Service::SecretReveal | Service::SecretForget => {
                let secrets = &self.interactive.as_ref().ok_or(HostFailure)?.secrets;
                let call = &request.active_block;
                let handle = payload
                    .as_str()
                    .filter(|s| s.starts_with("vis-secret:"))
                    .ok_or(HostFailure)?;
                if matches!(service, Service::SecretReveal) {
                    json!(secrets.reveal(call, handle))
                } else {
                    json!(secrets.forget(call, handle))
                }
            }
            Service::Log => {
                let [level, message] = payload.as_array().map(Vec::as_slice).ok_or(HostFailure)?
                else {
                    return Err(HostFailure);
                };
                let level = match level.as_str().ok_or(HostFailure)? {
                    level @ ("trace" | "debug" | "info" | "warn" | "error") => level,
                    _ => "info",
                };
                let message = message.as_str().ok_or(HostFailure)?;
                let session = self.caller.as_ref().map(|(sid, _)| sid.as_str());
                vis_guest::log::line(
                    session,
                    format_args!("extension {:?} {level}: {message:?}", self.owner),
                );
                Value::Null
            }
            Service::UiMedia => {
                if !self
                    .bus
                    .as_ref()
                    .is_some_and(Bus::installed_services_enabled)
                {
                    return Err(HostFailure);
                }
                let [rule, request] = payload.as_array().map(Vec::as_slice).ok_or(HostFailure)?
                else {
                    return Err(HostFailure);
                };
                match ui_media::reply(rule.as_str().ok_or(HostFailure)?, request) {
                    Ok(value) => value,
                    Err(error) => {
                        return Ok(HostResult::Error {
                            error,
                            error_data: None,
                            cancelled: None,
                        });
                    }
                }
            }
            Service::ContractProblems => {
                let [name, definition, value] =
                    payload.as_array().map(Vec::as_slice).ok_or(HostFailure)?
                else {
                    return Err(HostFailure);
                };
                let (name, definition) = (
                    name.as_str().ok_or(HostFailure)?,
                    definition.as_str().ok_or(HostFailure)?,
                );
                match contracts::problems(name, definition, value) {
                    Ok(lines) => json!(lines),
                    Err(error) => {
                        return Ok(HostResult::Error {
                            error,
                            error_data: None,
                            cancelled: None,
                        });
                    }
                }
            }
            Service::Caller if payload.is_null() => {
                let (sid, active) = self.caller.as_ref().ok_or(HostFailure)?;
                let run = active.invocation(sid).map(|(run, _)| run.turn_id);
                let sid = sid.clone();
                self.store
                    .extension_caller(sid, run)
                    .map_err(|_| HostFailure)?
            }
            Service::Setting => self.settings.as_ref().ok_or(HostFailure)?.read(&payload)?,
            Service::SettingRoot => self.settings.as_ref().ok_or(HostFailure)?.root(&payload)?,
            Service::SessionRoot => self
                .settings
                .as_ref()
                .ok_or(HostFailure)?
                .session_root(&payload)?,
            Service::VcFiles => self.settings.as_ref().ok_or(HostFailure)?.files(&payload)?,
            Service::HookEnv if payload.is_null() => hook_env(
                self.caller.is_some(),
                self.scratch.as_ref().map(scratch::Directories::root),
            )?,
            Service::ContextProvider if payload.is_null() => {
                json!(self.provider.get(Some(&request.active_block)))
            }
            Service::ProviderAuthPrint => {
                let print = self
                    .provider
                    .auth(&request.active_block)
                    .ok_or(HostFailure)?;
                let line = payload
                    .as_str()
                    .filter(|text| text.chars().count() <= 16_384)
                    .ok_or(HostFailure)?;
                print(line);
                Value::Null
            }
            _ => self.state(service, payload)?,
        };
        Ok(HostResult::Value { value })
    }
}

// The pinned host has no hook delta here: this gateway runs no package `before` hooks.
// A session call sees its scratch directory, and a call without a session sees none.
fn hook_env(session: bool, scratch: Option<&std::path::Path>) -> Result<Value, HostFailure> {
    let Some(dir) = scratch.filter(|_| session) else {
        return Ok(json!({}));
    };
    let dir = dir.to_str().ok_or(HostFailure)?;
    Ok(json!({"TMPDIR": dir, "VIS_SESSION_TMPDIR": dir}))
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_gateway_core::ports::Random;
    use vis_store::{
        AggregateFilter, AggregateScope, AggregateStore, NewAggregate, NewSession, SessionStore,
        Store as _,
    };
    use vis_testkit::assert_schema;

    fn exchange(services: &Services, name: &str, payload: Value, expected: Value) {
        let answer = services
            .state(Service::named(name).unwrap(), payload.clone())
            .unwrap();
        assert_schema(
            "extension-host",
            &format!("{name}_service"),
            &json!({"payload":payload,"result":answer}),
        );
        assert_eq!(answer, expected, "{name}");
    }

    #[test]
    fn installed_worker_has_a_state_directory_service() {
        use crate::server::Canonical;
        let root = std::env::temp_dir().join(format!(
            "vis-state-directory-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        std::fs::create_dir(&root).unwrap();
        let root = root.canonical().unwrap();
        let _scratch = super::super::super::Scratch(root.clone());
        let (store, opened, worker) = NativeStore::start(
            root.join("store.sqlite").to_str().unwrap().into(),
            root.clone(),
        )
        .unwrap();
        opened.blocking_recv().unwrap().unwrap();
        let host = Services::new(store, "sample".into());
        assert!(!host.allows_extension_service("state-dir"));
        let location = |scope| {
            super::super::state_directory::Directory::for_package(
                &root,
                "portable",
                scope,
                &root.join("extensions"),
                "sample",
            )
            .unwrap()
            .open()
            .unwrap()
        };
        let path = location("global");
        std::fs::write(std::path::Path::new(&path).join("cache"), b"kept").unwrap();
        assert_eq!(location("global"), path);
        let project = location("project");
        assert_ne!(project, path);
        #[cfg(unix)]
        {
            std::fs::remove_dir(&project).unwrap();
            std::os::unix::fs::symlink(&path, &project).unwrap();
            assert!(
                super::super::state_directory::Directory::for_package(
                    &root,
                    "portable",
                    "project",
                    &root.join("extensions"),
                    "sample",
                )
                .unwrap()
                .open()
                .is_err()
            );
        }
        let host = host.with_state_directory(Some(path.clone()));
        assert!(host.allows_extension_service("state-dir"));
        let value = host.state_directory(Value::Null).unwrap();
        assert_schema(
            "extension-host",
            "state-dir_service",
            &json!({"payload": null, "result": value}),
        );
        assert_eq!(value, path);
        assert!(host.state_directory(json!({"path":"/outside"})).is_err());
        drop(host);
        worker.join().unwrap();
    }

    #[test]
    fn hook_env_names_the_session_scratch_directory() {
        let dir = std::path::Path::new("/scratch/run");
        for (session, scratch, expected) in [
            (
                true,
                Some(dir),
                json!({"TMPDIR":"/scratch/run","VIS_SESSION_TMPDIR":"/scratch/run"}),
            ),
            (false, Some(dir), json!({})),
            (true, None, json!({})),
        ] {
            let result = hook_env(session, scratch).unwrap();
            assert_eq!(result, expected);
            assert_schema(
                "extension-host",
                "hook-env_service",
                &json!({"payload": null, "result": result}),
            );
        }
        assert!(matches!(Service::named("hook-env"), Some(Service::HookEnv)));
    }

    #[test]
    fn context_detached_is_false_without_a_gateway() {
        assert!(matches!(
            Service::named("context-detached"),
            Some(Service::Bus(bus::Door::ContextDetached))
        ));
        assert_schema(
            "extension-host",
            "context-detached_service",
            &json!({"payload": null, "result": false}),
        );
    }

    #[test]
    fn installed_worker_accepts_media_and_speech_service_names() {
        for name in ["ui-media", "speech"] {
            assert!(Service::named(name).is_some(), "{name}");
        }
    }

    #[test]
    fn staged_worker_service_coverage() {
        let audit: Value = serde_json::from_str(include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../../tests/sdk/extension-services.json"
        )))
        .unwrap();
        let strict = std::env::var("VIS_SDK_STRICT_SERVICES").as_deref() == Ok("1");
        let mut missing = BTreeMap::new();
        for (runtime, row) in audit.as_object().unwrap() {
            let (loose, unavailable): (Vec<_>, Vec<_>) = row["emitted"]
                .as_array()
                .unwrap()
                .iter()
                .map(|name| name.as_str().unwrap())
                .filter(|name| Service::named(name).is_none())
                .partition(|name| {
                    crate::host::extensions::loose_review::worker::handles_service(name)
                });
            if !strict {
                assert_eq!(json!(loose), row["loose_only"], "{runtime}");
                assert_eq!(json!(unavailable), row["unavailable"], "{runtime}");
            }
            if !unavailable.is_empty() {
                missing.insert(runtime, unavailable);
            }
        }
        assert!(
            !strict || missing.is_empty(),
            "Missing worker services: {missing:#?}"
        );
    }

    #[test]
    fn provider_auth_output_does_not_cross_callback_ids() {
        let providers = CallProvider::default();
        let call = CallId("auth".into());
        let other = CallId("other".into());
        let lines = Arc::new(Mutex::new(Vec::new()));
        let print_lines = lines.clone();
        let scope = providers.begin_call(
            &call,
            "fixture".into(),
            Some(Arc::new(move |line| {
                print_lines.lock().unwrap().push(line.to_owned());
            })),
        );
        assert!(providers.auth(&other).is_none());
        providers.auth(&call).unwrap()("Open the sign-in page.");
        drop(scope);
        assert!(providers.auth(&call).is_none());
        let lines = lines.lock().unwrap();
        assert_eq!(*lines, ["Open the sign-in page."]);
        assert_schema(
            "extension-host",
            "provider_auth_print_service",
            &json!({"payload":lines[0],"result":null}),
        );
    }

    #[test]
    fn provider_is_visible_only_to_the_bound_call() {
        let providers = CallProvider::default();
        let first = CallId("first".into());
        let second = CallId("second".into());
        let scope = providers.begin(&first, "fixture".into());
        assert_eq!(providers.get(Some(&first)).as_deref(), Some("fixture"));
        assert_eq!(providers.get(Some(&second)), None);
        assert_eq!(providers.get(None), None);
        drop(scope);
        assert_eq!(providers.get(Some(&first)), None);
        assert_schema(
            "extension-host",
            "context-provider_service",
            &json!({"payload":null,"result":"fixture"}),
        );
    }

    #[test]
    fn extension_state_is_global_owner_scoped_and_persistent() {
        let home = std::env::temp_dir().join(format!(
            "vis-state-test-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        std::fs::create_dir(&home).unwrap();
        let _scratch = super::super::super::Scratch(home.clone());
        let path = home.join("store.sqlite").to_str().unwrap().to_owned();
        let mut db = vis_store_sqlite::SqliteStore::open(&path).unwrap();
        let session = db
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let row = NewAggregate {
            extension_id: "example".into(),
            aggregate_key: json!("old"),
            kind: json!("py-state"),
            index_data: None,
            content: Some(json!(true)),
            scope: AggregateScope {
                session_soul_id: Some(session),
                ..Default::default()
            },
        };
        db.extension_aggregate_put(&row).unwrap();
        db.close();
        let open = || {
            let (store, opened, worker) = NativeStore::start(path.clone(), home.clone()).unwrap();
            opened.blocking_recv().unwrap().unwrap();
            (store, worker)
        };
        let (store, worker) = open();
        let host = Services::new(store.clone(), "example".into());
        exchange(&host, "state-get", json!({"key":"old"}), Value::Null);
        let value = json!({"nested":[false, 0.125, {"$vis":"literal"}]});
        exchange(
            &host,
            "state-set",
            json!({"key":"old","value":value}),
            Value::Null,
        );
        exchange(
            &host,
            "state-update",
            json!({"values":{"a":42,"absent":null}}),
            Value::Null,
        );
        assert!(
            Service::Get
                .operation(json!({"key":"old","owner":"other"}))
                .is_none()
        );
        let other = Services::new(store, "other".into());
        exchange(&other, "state-items", Value::Null, json!([]));
        drop((host, other));
        worker.join().unwrap();

        let (store, worker) = open();
        let host = Services::new(store, "example".into());
        exchange(&host, "state-keys", Value::Null, json!(["a", "old"]));
        exchange(
            &host,
            "state-items",
            Value::Null,
            json!([["a", 42], ["old", value]]),
        );
        exchange(&host, "state-pop", json!({"key":"old"}), value);
        exchange(&host, "state-get", json!({"key":"old"}), Value::Null);
        exchange(&host, "state-delete", json!({"key":"a"}), Value::Null);
        exchange(&host, "state-clear", Value::Null, Value::Null);
        exchange(&host, "state-keys", Value::Null, json!([]));
        drop(host);
        worker.join().unwrap();
        let mut db = vis_store_sqlite::SqliteStore::open(&path).unwrap();
        assert_eq!(
            db.extension_aggregate_list(&AggregateFilter {
                extension_id: Some("example".into()),
                ..Default::default()
            })
            .unwrap()
            .len(),
            1
        );
        db.close();
    }
}
