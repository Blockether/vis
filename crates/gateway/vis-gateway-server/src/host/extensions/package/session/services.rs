//! Dispatch services for the installed extension, not an identity in a worker frame.

pub(super) mod activity;
mod attachments;
mod bus;
pub(in crate::host::extensions::package) mod contracts;
pub(in crate::host) use contracts::Definition;
mod gateway_stream;
mod host_exec;
mod input;
mod interactive;
mod relay;
mod scratch;
pub(super) mod settings;
mod shells;
mod speech;
pub(in crate::host) mod ui_media;
pub(super) use attachments::AttachmentAccess;
pub(super) use bus::Bus;
pub(in crate::host) use host_exec::end_all as end_host_programs;
pub(super) use interactive::Interactive;
pub(in crate::host) use relay::release_session;
pub(super) use relay::{Relay, WorkerPeer};
pub(super) use shells::Shells;

use crate::{host::extensions::package::gateway_call::shaped, store::NativeStore};
use serde::Serialize;
use serde_json::Value;
use std::{
    collections::BTreeMap,
    sync::{
        Arc, Mutex, PoisonError,
        atomic::{AtomicBool, Ordering},
    },
};
use vis_contract::{
    extension_host::{StateEntry, StateKey},
    extensions::StateUpdate,
    services::MediaRule,
    worker::{CallId, HostService},
};
use vis_gateway_core::{ApiError, extensions::AuthPrint, turns::State};
use vis_tools::worker::HostResult;
use vis_tools::worker::host::{CallbackCancel, HostCalls, HostFailure, HostRequest};

/// The refusal of the gateway as the answer of a service.
pub(super) fn refusal(error: &ApiError) -> HostResult {
    HostResult::Error {
        error: error.message().into(),
        error_data: Some(error.fields()),
    }
}

/// The refusal of a service that has only a text.
fn problem(error: impl Into<String>) -> HostResult {
    HostResult::Error {
        error: error.into(),
        error_data: None,
    }
}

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
    /// The values of the declared variables, as the worker got them at its start.
    variables: BTreeMap<String, String>,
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
    VcFiles,
    TempDir,
    StateDir,
    Env,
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
    /// `None` for a service that a package does not get. A loose worker has some of them.
    fn of(service: HostService) -> Option<Self> {
        Some(match service {
            HostService::StateGet => Self::Get,
            HostService::StateSet => Self::Set,
            HostService::StateDelete => Self::Delete,
            HostService::StateKeys => Self::Keys,
            HostService::StateItems => Self::Items,
            HostService::StateUpdate => Self::Update,
            HostService::StateClear => Self::Clear,
            HostService::StatePop => Self::Pop,
            HostService::Setting => Self::Setting,
            HostService::SettingRoot => Self::SettingRoot,
            HostService::SessionRoot | HostService::ProjectRoot => Self::SessionRoot,
            HostService::VcFiles => Self::VcFiles,
            HostService::TempDir => Self::TempDir,
            HostService::StateDir => Self::StateDir,
            HostService::Env => Self::Env,
            HostService::HostEnv => Self::HostEnv,
            HostService::HostExec => Self::HostExec,
            HostService::Log => Self::Log,
            HostService::ContractProblems => Self::ContractProblems,
            HostService::UiMedia => Self::UiMedia,
            HostService::Caller => Self::Caller,
            HostService::ContextProvider => Self::ContextProvider,
            HostService::HookEnv => Self::HookEnv,
            HostService::ProviderAuthPrint => Self::ProviderAuthPrint,
            HostService::SecretReveal => Self::SecretReveal,
            HostService::SecretForget => Self::SecretForget,
            HostService::ToolCall => Self::ToolCall,
            HostService::Attach => Self::Attachment(attachments::Door::Attach),
            HostService::AttachmentList => Self::Attachment(attachments::Door::List),
            HostService::AttachmentGet => Self::Attachment(attachments::Door::Get),
            HostService::AttachmentRead => Self::Attachment(attachments::Door::Read),
            HostService::AttachmentShow => Self::Attachment(attachments::Door::Show),
            HostService::ActivityPublish => Self::Interactive(interactive::Door::Activity),
            HostService::Live => Self::Interactive(interactive::Door::Live),
            HostService::AskForm => Self::Interactive(interactive::Door::Form),
            HostService::Ask => Self::Interactive(interactive::Door::Ask),
            HostService::InputCancel => Self::Interactive(interactive::Door::Input),
            HostService::ModelList => Self::Bus(bus::Door::ModelList),
            HostService::Notify => Self::Bus(bus::Door::Notify),
            HostService::ContextDetached => Self::Bus(bus::Door::ContextDetached),
            HostService::BusPublish => Self::Bus(bus::Door::Publish),
            HostService::BusSubscribe => Self::Bus(bus::Door::Subscribe),
            HostService::GatewayRequest => Self::Bus(bus::Door::SdkRequest),
            HostService::AttachmentUpload => Self::Bus(bus::Door::AttachmentUpload),
            HostService::Speech => Self::Bus(bus::Door::SpeechWorkflow),
            HostService::SpeechEvents => Self::speech(speech::Door::Job),
            HostService::SpeechTranscriptionEvents => Self::speech(speech::Door::Transcription),
            HostService::SpeechModel => Self::speech(speech::Door::Model),
            HostService::VoiceSample => Self::speech(speech::Door::Sample),
            HostService::GatewayStreamOpen => Self::stream(gateway_stream::Door::Open),
            HostService::GatewayStreamRead => Self::stream(gateway_stream::Door::Read),
            HostService::GatewayStreamClose => Self::stream(gateway_stream::Door::Close),
            HostService::AccessRequest
            | HostService::Process
            | HostService::Shell
            | HostService::ShellAttach
            | HostService::ShellCancel
            | HostService::ShellList
            | HostService::ShellOutput
            | HostService::ShellSend
            | HostService::ShellWait => return None,
        })
    }

    const fn speech(door: speech::Door) -> Self {
        Self::Bus(bus::Door::Speech(door))
    }

    const fn stream(door: gateway_stream::Door) -> Self {
        Self::Bus(bus::Door::GatewayStream(door))
    }

    fn operation(self, payload: Value) -> Option<State> {
        let key = |payload| {
            let StateKey { key } = shaped(payload)?;
            (!key.trim().is_empty()).then_some(key)
        };
        Some(match self {
            Self::Keys | Self::Items if payload.is_null() => State::List,
            Self::Clear if payload.is_null() => State::Clear,
            Self::Get => State::Get(key(payload)?),
            Self::Set => {
                let StateEntry { key, value } = shaped(payload)?;
                let key = Some(key).filter(|key| !key.trim().is_empty())?;
                State::Set(key, value.unwrap_or_default())
            }
            Self::Delete => State::Delete(key(payload)?),
            Self::Update => State::Update(shaped::<StateUpdate>(payload)?.values),
            Self::Pop => State::Pop(key(payload)?, Value::Null),
            _ => return None,
        })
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
            variables: BTreeMap::new(),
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

    pub(super) fn with_host_env(mut self, names: &[String]) -> Self {
        if !self.store.has_identity() {
            self.host_env = names.to_vec();
        }
        self
    }

    pub(super) fn with_variables(mut self, variables: BTreeMap<String, String>) -> Self {
        self.variables = variables;
        self
    }

    pub(super) fn with_host_exec(
        mut self,
        allowed: BTreeMap<String, super::approval::Program>,
        home: std::path::PathBuf,
        session_root: Option<std::path::PathBuf>,
        vis_home: Option<std::path::PathBuf>,
    ) -> Self {
        if self.store.has_identity() {
            return self;
        }
        let state = self.state_directory.as_ref().map(std::path::PathBuf::from);
        self.host_exec = host_exec::Approved::new(allowed, home, session_root, state, vis_home);
        self
    }

    fn settings(&self) -> Result<&settings::Settings, HostFailure> {
        self.settings.as_ref().ok_or(HostFailure)
    }

    fn state_directory(&self, payload: &Value) -> Result<String, HostFailure> {
        if !payload.is_null() {
            return Err(HostFailure);
        }
        self.state_directory.clone().ok_or(HostFailure)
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
        let Value::Object(fields) = value else {
            return Err(HostFailure);
        };
        let mut entries: Vec<_> = fields.into_iter().collect();
        entries.sort_unstable_by(|(a, _), (b, _)| a.encode_utf16().cmp(b.encode_utf16()));
        let rows = entries.into_iter().map(|(key, value)| {
            let key = Value::String(key);
            if keys {
                key
            } else {
                Value::Array(vec![key, value])
            }
        });
        Ok(rows.collect())
    }
}

impl HostCalls for Services {
    fn allows_extension_service(&self, service: HostService) -> bool {
        match Service::of(service) {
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
        let payload = std::mem::take(&mut request.payload);
        let service = Service::of(request.service).ok_or(HostFailure)?;
        if cancel.is_cancelled() {
            return Err(HostFailure);
        }
        let verdict = matches!(service, Service::Interactive(interactive::Door::Input))
            && input::is_verdict(&payload);
        if !verdict && self.extension_reply_is_masked(&request.active_block, &payload) {
            return Err(HostFailure);
        }
        if let Service::Attachment(door) = service {
            return self
                .attachments
                .as_ref()
                .ok_or(HostFailure)?
                .call(door, request, payload, &cancel);
        }
        if matches!(service, Service::Interactive(interactive::Door::Activity))
            && self.interactive.is_none()
        {
            return Ok(HostResult::value(false));
        }
        if matches!(service, Service::Interactive(_))
            && let Some(asked) = &self.automation_input
        {
            asked.store(true, Ordering::Relaxed);
            return Ok(HostResult::Error {
                error: super::automation::cannot_ask().into(),
                error_data: None,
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
                    .then(|| HostResult::value(false))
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
        Ok(match service {
            Service::Env => {
                let name = payload.as_str().ok_or(HostFailure)?;
                HostResult::value(self.variables.get(name).cloned())
            }
            Service::HostEnv => {
                let name = payload.as_str().ok_or(HostFailure)?;
                if !self.host_env.iter().any(|allowed| allowed == name) {
                    return Ok(problem(
                        "Declare the environment name in the extension contract.",
                    ));
                }
                HostResult::value(
                    vis_contract::env::read(name).and_then(|value| value.into_string().ok()),
                )
            }
            Service::StateDir => HostResult::value(self.state_directory(&payload)?),
            Service::TempDir => {
                let scratch = self.scratch.as_ref().ok_or(HostFailure)?;
                HostResult::value(scratch.open(request.active_block, payload, cancel)?)
            }
            Service::SecretReveal | Service::SecretForget => {
                let secrets = &self.interactive.as_ref().ok_or(HostFailure)?.secrets;
                let call = &request.active_block;
                let handle = payload
                    .as_str()
                    .filter(|s| s.starts_with("vis-secret:"))
                    .ok_or(HostFailure)?;
                if matches!(service, Service::SecretReveal) {
                    HostResult::value(secrets.reveal(call, handle))
                } else {
                    HostResult::value(secrets.forget(call, handle))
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
                vis_tools::log::line(
                    session,
                    format_args!("extension {:?} {level}: {message:?}", self.owner),
                );
                HostResult::value(())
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
                let rule = rule.as_str().ok_or(HostFailure)?;
                let Some(rule) = MediaRule::from_wire(rule) else {
                    return Ok(problem("Give the picture or media rule."));
                };
                ui_media::fields(rule, ui_media::Request::read(request))
                    .map_or_else(problem, HostResult::value)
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
                contracts::problems(name, definition, value).map_or_else(problem, HostResult::value)
            }
            Service::Caller if payload.is_null() => {
                let (sid, active) = self.caller.as_ref().ok_or(HostFailure)?;
                let run = active.invocation(sid).map(|(run, _)| run.turn_id.clone());
                let caller = self.store.extension_caller(sid.clone(), run);
                HostResult::value(caller.map_err(|_| HostFailure)?)
            }
            Service::Setting => HostResult::value(self.settings()?.read(payload)?),
            Service::SettingRoot => HostResult::value(self.settings()?.root(&payload)?),
            Service::SessionRoot => HostResult::value(self.settings()?.session_root(&payload)?),
            Service::VcFiles => HostResult::value(self.settings()?.files(&payload)?),
            Service::HookEnv if payload.is_null() => HostResult::value(hook_env(
                self.caller.is_some(),
                self.scratch.as_ref().map(scratch::Directories::root),
            )?),
            Service::ContextProvider if payload.is_null() => {
                HostResult::value(self.provider.get(Some(&request.active_block)))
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
                HostResult::value(())
            }
            _ => HostResult::value(self.state(service, payload)?),
        })
    }
}

// The pinned host has no hook delta here: this gateway runs no package `before` hooks.
// A session call sees its scratch directory, and a call without a session sees none.
fn hook_env(session: bool, scratch: Option<&std::path::Path>) -> Result<HookEnv, HostFailure> {
    let dir = scratch.filter(|_| session);
    let dir = dir.map(|dir| dir.to_str().ok_or(HostFailure)).transpose()?;
    let dir = dir.map(str::to_owned);
    Ok(HookEnv {
        temp: dir.clone(),
        session_temp: dir,
    })
}

/// The environment variables that a hook gets.
#[derive(Serialize)]
struct HookEnv {
    #[serde(rename = "TMPDIR", skip_serializing_if = "Option::is_none")]
    temp: Option<String>,
    #[serde(rename = "VIS_SESSION_TMPDIR", skip_serializing_if = "Option::is_none")]
    session_temp: Option<String>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_gateway_core::ports::Random;
    use vis_store::{
        AggregateFilter, AggregateKey, AggregateKind, AggregateStore, NewAggregate, NewSession,
        SessionStore, Store as _,
    };
    use vis_testkit::assert_schema;

    fn exchange(services: &Services, name: HostService, payload: Value, expected: Value) {
        let answer = services
            .state(Service::of(name).unwrap(), payload.clone())
            .unwrap();
        assert_schema(
            "extension-host",
            &format!("{}_service", name.wire()),
            &json!({"payload":payload,"result":answer}),
        );
        assert_eq!(answer, expected, "{name:?}");
    }

    #[test]
    fn installed_worker_has_a_state_directory_service() {
        use crate::server::Canonical;
        use vis_contract::extensions::ExtensionLayer;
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
        assert!(!host.allows_extension_service(HostService::StateDir));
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
        let path = location(ExtensionLayer::Global);
        std::fs::write(std::path::Path::new(&path).join("cache"), b"kept").unwrap();
        assert_eq!(location(ExtensionLayer::Global), path);
        let project = location(ExtensionLayer::Project);
        assert_ne!(project, path);
        #[cfg(unix)]
        {
            std::fs::remove_dir(&project).unwrap();
            std::os::unix::fs::symlink(&path, &project).unwrap();
            assert!(
                super::super::state_directory::Directory::for_package(
                    &root,
                    "portable",
                    ExtensionLayer::Project,
                    &root.join("extensions"),
                    "sample",
                )
                .unwrap()
                .open()
                .is_err()
            );
        }
        let host = host.with_state_directory(Some(path.clone()));
        assert!(host.allows_extension_service(HostService::StateDir));
        let value = host.state_directory(&Value::Null).unwrap();
        assert_schema(
            "extension-host",
            "state-dir_service",
            &json!({"payload": null, "result": value}),
        );
        assert_eq!(value, path);
        assert!(host.state_directory(&json!({"path":"/outside"})).is_err());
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
            let result = json!(hook_env(session, scratch).unwrap());
            assert_eq!(result, expected);
            assert_schema(
                "extension-host",
                "hook-env_service",
                &json!({"payload": null, "result": result}),
            );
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
                .map(|name| HostService::from_wire(name.as_str().unwrap()).unwrap())
                .filter(|service| Service::of(*service).is_none())
                .partition(|service| {
                    crate::host::extensions::loose_review::worker::handles_service(*service)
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
            "provider-auth-print_service",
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
            kind: AggregateKind::State("example"),
            key: AggregateKey::Text("old".into()),
            index: None,
            content: Some("true".into()),
            session: Some(session),
            turn_state: None,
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
        exchange(
            &host,
            HostService::StateGet,
            json!({"key":"old"}),
            Value::Null,
        );
        let value = json!({"nested":[false, 0.125, {"$vis":"literal"}]});
        exchange(
            &host,
            HostService::StateSet,
            json!({"key":"old","value":value}),
            Value::Null,
        );
        exchange(
            &host,
            HostService::StateUpdate,
            json!({"values":{"a":42,"absent":null}}),
            Value::Null,
        );
        assert!(
            Service::Get
                .operation(json!({"key":"old","owner":"other"}))
                .is_none()
        );
        let other = Services::new(store, "other".into());
        exchange(&other, HostService::StateItems, Value::Null, json!([]));
        drop((host, other));
        worker.join().unwrap();

        let (store, worker) = open();
        let host = Services::new(store, "example".into());
        exchange(
            &host,
            HostService::StateKeys,
            Value::Null,
            json!(["a", "old"]),
        );
        exchange(
            &host,
            HostService::StateItems,
            Value::Null,
            json!([["a", 42], ["old", value]]),
        );
        exchange(&host, HostService::StatePop, json!({"key":"old"}), value);
        exchange(
            &host,
            HostService::StateGet,
            json!({"key":"old"}),
            Value::Null,
        );
        exchange(
            &host,
            HostService::StateDelete,
            json!({"key":"a"}),
            Value::Null,
        );
        exchange(&host, HostService::StateClear, Value::Null, Value::Null);
        exchange(&host, HostService::StateKeys, Value::Null, json!([]));
        drop(host);
        worker.join().unwrap();
        let mut db = vis_store_sqlite::SqliteStore::open(&path).unwrap();
        assert_eq!(
            db.extension_aggregate_list(&AggregateFilter::of(AggregateKind::State("example")))
                .unwrap()
                .len(),
            1
        );
        db.close();
    }
}
