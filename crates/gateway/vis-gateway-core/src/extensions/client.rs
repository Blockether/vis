//! Session callbacks owned by a live client lease. No executable code is stored.

mod validate;
use validate::Refused;

use super::{HeldTool, Holder, Names, names_collide};
use crate::ApiError;
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet, VecDeque},
    future::Future,
    pin::Pin,
    sync::Arc,
    task::{Context, Poll, Waker},
};
use vis_codec::{etag::json_sha256, lock::Lock};
use vis_contract::{
    activity::Presentation,
    extensions::{ClientCall, ClientCallResult, ClientCalls, ClientExtension},
    services::Arguments,
};

pub const RESULT_LIMIT: usize = 1_048_576;
const PENDING_LIMIT: usize = 64;
const RETAINED_LIMIT: usize = 256;

pub trait Browser: Send + Sync {
    fn shutdown(&self) -> crate::services::ApiFuture<'_, ()>;
    fn execute(&self, call: ClientCall) -> crate::services::ApiFuture<'_, ClientCallResult>;
}

const BROWSER_OWNER: &str = "gateway:browser";

struct Registration {
    browser: Option<Arc<dyn Browser>>,
    owner: String,
    specs: Arc<[ClientExtension]>,
    calls: BTreeMap<String, Call>,
    finished: VecDeque<String>,
    era: Arc<()>,
}

/// Only the host of a call may opt into receiving a staged screenshot.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Expected {
    Value,
    Screenshot,
}

struct Call {
    wire: ClientCall,
    expected: Expected,
    cell: Arc<Lock<State>>,
    /// The SHA-256 of the result, to know the same result again.
    result: Option<[u8; 32]>,
}

#[derive(Default)]
struct State {
    result: Option<Result<ClientCallResult, ApiError>>,
    activity: Option<Presentation>,
    wake: Option<Waker>,
}

/// A declaration era. A callback from a detached era cannot use a later lease.
#[derive(Clone, Debug)]
pub struct Binding {
    sid: String,
    era: Arc<()>,
}

/// The host polls a call while its invoking turn is alive. It owns timeout and
/// cancellation. Dropping this handle cancels the pending invocation.
pub struct Pending {
    cell: Arc<Lock<State>>,
    era: Arc<()>,
    id: String,
    sid: String,
    registry: Arc<Registry>,
}

impl std::fmt::Debug for Pending {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Pending { .. }")
    }
}

impl Pending {
    pub fn take_activity(&self) -> Option<Presentation> {
        self.cell.lock().activity.take()
    }
}

impl Future for Pending {
    type Output = Result<ClientCallResult, ApiError>;
    fn poll(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Self::Output> {
        let mut state = self.cell.lock();
        if let Some(result) = state.result.take() {
            Poll::Ready(result)
        } else {
            state.wake = Some(cx.waker().clone());
            Poll::Pending
        }
    }
}

impl Drop for Pending {
    fn drop(&mut self) {
        if let Some(r) = self.registry.0.lock().get_mut(&self.sid)
            && Arc::ptr_eq(&r.era, &self.era)
            && r.calls.get(&self.id).is_some_and(|c| c.result.is_none())
        {
            r.calls.remove(&self.id);
        }
    }
}

#[derive(Default)]
pub struct Registry(Lock<BTreeMap<String, Registration>>);

impl std::fmt::Debug for Registry {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Registry { .. }")
    }
}

pub fn owner_error(message: &'static str) -> ApiError {
    public(403, "client_extension_owner", message)
}

pub(crate) fn public(status: u16, code: &'static str, message: &'static str) -> ApiError {
    ApiError::new(status, code, message).public(message)
}

fn invalid_manifest(refused: Refused) -> ApiError {
    let code = "invalid_client_extension";
    let (name, message) = match refused {
        Refused::Forbidden(name) => {
            let word = name.wire();
            (name, format!("A client extension cannot declare {word}."))
        }
        Refused::Wrong(name) => {
            let word = name.wire();
            (name, format!("Invalid client extension field: {word}."))
        }
        Refused::Unknown => {
            return public(400, code, "Check the client extension declaration.");
        }
    };
    ApiError::new(400, code, &message)
        .public(&message)
        .detail(|error| error.manifest_field = Some(name))
}

fn gone() -> ApiError {
    ApiError::new(
        410,
        "client_call_gone",
        "Application call is no longer pending",
    )
}

fn owned<'a>(
    registration: Option<&'a mut Registration>,
    owner: &str,
) -> Result<&'a mut Registration, ApiError> {
    registration
        .filter(|r| r.owner == owner)
        .ok_or_else(|| owner_error("The client does not own these session extensions"))
}

fn conflict(message: &str) -> ApiError {
    ApiError::new(409, "client_extension_conflict", message).public(message)
}

/// A validated set of callbacks without any session or lease side effects.
#[derive(Clone)]
pub struct Manifest(Arc<[ClientExtension]>);

impl std::fmt::Debug for Manifest {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Manifest { .. }")
    }
}

impl Manifest {
    pub fn check(wire: Value) -> Result<Self, ApiError> {
        let specs = validate::manifest(wire)?;
        let by_name = by_name(&specs);
        if by_name.len() != specs.len() {
            return Err(conflict(
                "Existing declarations can change only their prompt",
            ));
        }
        check_names(&specs, &by_name, &Names::default())?;
        Ok(Self(specs.into()))
    }

    /// Refuse a name that `existing` has.
    pub fn fits(&self, existing: &Names) -> Result<(), ApiError> {
        check_names(&self.0, &by_name(&self.0), existing)
    }

    /// Load warnings as `(extension name, text)`: parameter names with a time unit.
    #[must_use]
    pub fn warnings(&self) -> Vec<(String, String)> {
        validate::duration_warnings(&self.0)
    }
}

type ByName<'a> = BTreeMap<&'a str, &'a ClientExtension>;

fn by_name(specs: &[ClientExtension]) -> ByName<'_> {
    specs
        .iter()
        .map(|spec| (spec.name.as_str(), spec))
        .collect()
}

fn has_callable(spec: &ClientExtension, name: &str) -> bool {
    let mut gates = spec.gates.iter().flatten();
    spec.symbols.iter().any(|tool| tool.name == name) || gates.any(|gate| gate.symbol == name)
}

fn check_names(
    specs: &[ClientExtension],
    by_name: &ByName<'_>,
    existing: &Names,
) -> Result<(), ApiError> {
    let mut held = existing.extensions.iter();
    if let Some(name) = held.find(|name| by_name.contains_key(name.as_str())) {
        let message = format!("The session already has an extension `{name}`.");
        return Err(conflict(&message));
    }
    let mut aliases = BTreeSet::new();
    if let Some(spec) = specs.iter().find(|spec| !aliases.insert(&spec.alias)) {
        let message = format!("Two extensions have the alias `{}`.", spec.alias);
        return Err(conflict(&message));
    }
    let mut names = existing.clone();
    for spec in specs {
        let tools = spec.symbols.iter().map(|tool| tool.name.clone());
        names
            .take(&spec.name, tools)
            .map_err(|why| conflict(&why))?;
    }
    Ok(())
}

fn background_manifest() -> vis_contract::extensions::ClientExtensions {
    use vis_contract::{
        extensions::{Callable, CallableParameter, ClientExtension, ClientExtensions, ClientTool},
        open::Object,
        runtime::ParameterKind,
    };
    let symbol = |&(name, fields, tag): &(&str, &[&str], vis_contract::extensions::ToolTag)| {
        let scalar = Object::from_iter([
            ("kind".into(), "scalar".into()),
            ("name".into(), "str".into()),
        ]);
        let parameters = fields
            .iter()
            .map(|&field| CallableParameter {
                name: field.into(),
                r#type: scalar.clone(),
                required: true,
                has_default: false,
                default_is_none: false,
                default_source: None,
                kind: ParameterKind::PositionalOrKeyword,
            })
            .collect();
        let contract = Callable {
            version: 1,
            name: name.into(),
            tag,
            description: name.into(),
            signature: format!("({})", fields.join(", ")),
            parameters,
            returns: Object::from_iter([
                ("kind".into(), "any".into()),
                ("name".into(), "Any".into()),
            ]),
        };
        ClientTool::new(
            name.into(),
            contract.tag,
            false,
            name.into(),
            contract,
            fields.iter().map(|&field| field.into()).collect(),
            false,
        )
    };
    ClientExtensions {
        extensions: vec![ClientExtension::new(
            "browser".into(),
            "Browser".into(),
            "browser".into(),
            vis_contract::services::BROWSER_TOOLS
                .iter()
                .map(symbol)
                .collect(),
        )],
    }
}

impl Registry {
    pub(crate) fn start_browser(
        &self,
        sid: &str,
        browser: Arc<dyn Browser>,
        existing: &Names,
    ) -> Result<(), ApiError> {
        let wire = serde_json::to_value(background_manifest())
            .map_err(|_| public(500, "browser_manifest", "Invalid browser tools."))?;
        let manifest = Manifest::check(wire)?;
        manifest.fits(existing)?;
        let mut all = self.0.lock();
        if all.contains_key(sid) {
            return Err(conflict("Session already has an extension owner"));
        }
        all.insert(
            sid.to_owned(),
            Registration {
                browser: Some(browser),
                owner: BROWSER_OWNER.into(),
                specs: manifest.0,
                calls: BTreeMap::new(),
                finished: VecDeque::new(),
                era: Arc::new(()),
            },
        );
        Ok(())
    }

    pub(crate) async fn stop_browser(&self, sid: &str) -> Result<(), ApiError> {
        let binding = self.binding(sid).ok_or_else(gone)?;
        let browser = self.browser(&binding).ok_or_else(gone)?;
        let result = browser.shutdown().await;
        let mut all = self.0.lock();
        if all
            .get(sid)
            .is_some_and(|r| Arc::ptr_eq(&r.era, &binding.era))
        {
            let removed = all.remove(sid);
            drop(all);
            detach(removed);
        }
        result
    }

    pub fn browser(&self, binding: &Binding) -> Option<Arc<dyn Browser>> {
        self.0
            .lock()
            .get(&binding.sid)
            .filter(|r| Arc::ptr_eq(&r.era, &binding.era))?
            .browser
            .clone()
    }

    pub(crate) fn attach_new(&self, sid: String, owner: String, manifest: Manifest) {
        self.0.lock().entry(sid).or_insert_with(|| Registration {
            browser: None,
            owner,
            specs: manifest.0,
            calls: BTreeMap::new(),
            finished: VecDeque::new(),
            era: Arc::new(()),
        });
    }

    /// Replace the registration with an extension of the old declaration set.
    /// Returns load warnings as `(extension name, text)`.
    pub fn register(
        &self,
        sid: String,
        owner: String,
        wire: Value,
        existing: &Names,
    ) -> Result<Vec<(String, String)>, ApiError> {
        let specs = validate::manifest(wire)?;
        let mut all = self.0.lock();
        let prior = all.get_mut(&sid);
        if prior.as_ref().is_some_and(|r| r.owner != owner) {
            return Err(owner_error("Another client owns these session extensions"));
        }
        let by_name = by_name(&specs);
        if by_name.len() != specs.len()
            || prior.as_ref().is_some_and(|r| {
                r.specs.iter().any(|before| {
                    let after = by_name.get(before.name.as_str());
                    after.is_none_or(|after| without_prompt(before) != without_prompt(after))
                })
            })
        {
            return Err(conflict(
                "Existing declarations can change only their prompt",
            ));
        }
        check_names(&specs, &by_name, existing)?;
        let warnings = validate::duration_warnings(&specs);
        if let Some(r) = prior {
            r.specs = specs.into();
        } else {
            all.insert(
                sid,
                Registration {
                    browser: None,
                    owner,
                    specs: specs.into(),
                    calls: BTreeMap::new(),
                    finished: VecDeque::new(),
                    era: Arc::new(()),
                },
            );
        }
        Ok(warnings)
    }

    pub fn declarations(&self, sid: &str) -> Arc<[ClientExtension]> {
        let all = self.0.lock();
        all.get(sid).map(|r| r.specs.clone()).unwrap_or_default()
    }

    /// The tools that the client of a session has now.
    pub fn held_tools(&self, sid: &str) -> Vec<HeldTool> {
        let specs = self.declarations(sid);
        let held = specs.iter().flat_map(|spec| {
            spec.symbols.iter().map(|tool| HeldTool {
                name: tool.name.clone(),
                extension: spec.name.clone(),
                holder: Holder::Client,
            })
        });
        held.collect()
    }

    pub fn binding(&self, sid: &str) -> Option<Binding> {
        self.0.lock().get(sid).map(|r| Binding {
            sid: sid.into(),
            era: r.era.clone(),
        })
    }

    /// Check that the declaration era has not been detached or replaced.
    pub fn is_current(&self, binding: &Binding) -> bool {
        self.0
            .lock()
            .get(&binding.sid)
            .is_some_and(|row| Arc::ptr_eq(&row.era, &binding.era))
    }

    pub fn detach_owned(&self, sid: &str, owner: &str) -> Result<(), ApiError> {
        let mut all = self.0.lock();
        if let Some(r) = all.get_mut(sid) {
            owned(Some(r), owner)?;
        }
        let row = all.remove(sid);
        drop(all);
        detach(row);
        Ok(())
    }

    pub fn detach_session(&self, sid: &str) {
        let row = self.0.lock().remove(sid);
        detach(row);
    }

    pub fn release(&self, owners: &[String]) {
        let rows: Vec<_> = self
            .0
            .lock()
            .extract_if(.., |_, r| owners.contains(&r.owner))
            .collect();
        for (_, row) in rows {
            detach(Some(row));
        }
    }

    pub fn pending(&self, sid: &str, owner: &str) -> Result<ClientCalls, ApiError> {
        let mut all = self.0.lock();
        let r = owned(all.get_mut(sid), owner)?;
        let waiting = r.calls.values().filter(|call| call.result.is_none());
        Ok(ClientCalls {
            calls: waiting.map(|call| call.wire.clone()).collect(),
        })
    }

    /// Queue a declared symbol with a fresh call ID.
    pub fn invoke(
        self: &Arc<Self>,
        binding: &Binding,
        id: String,
        name: &str,
        args: Arguments,
        expected: Expected,
    ) -> Result<Pending, ApiError> {
        let sid = &binding.sid;
        let mut all = self.0.lock();
        let r = all
            .get_mut(sid)
            .filter(|r| Arc::ptr_eq(&r.era, &binding.era))
            .ok_or_else(gone)?;
        if !r.specs.iter().any(|spec| has_callable(spec, name)) || r.calls.contains_key(&id) {
            return Err(gone());
        }
        if r.calls.len() - r.finished.len() >= PENDING_LIMIT {
            return Err(ApiError::new(
                429,
                "client_call_limit",
                "Too many pending application calls",
            ));
        }
        let cell = Arc::new(Lock::new(State::default()));
        r.calls.insert(
            id.clone(),
            Call {
                wire: ClientCall {
                    id: id.clone(),
                    name: name.to_owned(),
                    args: args.positional,
                    kwargs: args.named,
                },
                expected,
                cell: cell.clone(),
                result: None,
            },
        );
        Ok(Pending {
            cell,
            era: r.era.clone(),
            id,
            sid: sid.clone(),
            registry: self.clone(),
        })
    }

    pub fn activity(
        &self,
        sid: &str,
        owner: &str,
        id: &str,
        activity: Presentation,
    ) -> Result<(), ApiError> {
        let wake = {
            let mut all = self.0.lock();
            let call = owned(all.get_mut(sid), owner)?
                .calls
                .get(id)
                .filter(|c| c.result.is_none())
                .ok_or_else(gone)?;
            let mut state = call.cell.lock();
            state.activity = Some(activity);
            state.wake.take()
        };
        if let Some(w) = wake {
            w.wake();
        }
        Ok(())
    }

    /// Take the result of a call. The same result again changes nothing.
    pub fn result(
        &self,
        sid: &str,
        owner: &str,
        id: &str,
        result: ClientCallResult,
    ) -> Result<(), ApiError> {
        let digest = json_sha256(&result);
        let wake = {
            let mut all = self.0.lock();
            let r = owned(all.get_mut(sid), owner)?;
            let call = r.calls.get_mut(id).ok_or_else(gone)?;
            validate::result(call.expected, &result)?;
            match call.result {
                Some(before) if before == digest => return Ok(()),
                Some(_) => {
                    return Err(ApiError::new(
                        409,
                        "client_call_conflict",
                        "Application call already has a different result",
                    ));
                }
                None => call.result = Some(digest),
            }
            let mut state = call.cell.lock();
            state.result = Some(Ok(result));
            let wake = state.wake.take();
            drop(state);
            r.finished.push_back(id.into());
            if r.finished.len() > RETAINED_LIMIT
                && let Some(id) = r.finished.pop_front()
            {
                r.calls.remove(&id);
            }
            wake
        };
        if let Some(w) = wake {
            w.wake();
        }
        Ok(())
    }
}

fn without_prompt(extension: &ClientExtension) -> ClientExtension {
    ClientExtension {
        prompt: None,
        ..extension.clone()
    }
}

fn detach(r: Option<Registration>) {
    for c in r
        .into_iter()
        .flat_map(|r| r.calls.into_values())
        .filter(|c| c.result.is_none())
    {
        let wake = {
            let mut state = c.cell.lock();
            state.result = Some(Err(ApiError::new(
                410,
                "client_call_gone",
                "Application disconnected",
            )));
            state.wake.take()
        };
        if let Some(w) = wake {
            w.wake();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::{race, ready};
    use serde_json::json;
    use std::sync::atomic::{AtomicU8, Ordering};

    fn manifest() -> Value {
        json!({"extensions":[{
            "name":"fixture","description":"Fixture extension.","alias":"fixture",
            "symbols":[{
                "name":"fixture.echo","tag":"observation","hidden":false,"doc":"Echo text.",
                "params":["text"],"varargs":false,
                "contract":{
                    "version":1,"name":"fixture.echo","tag":"observation",
                    "description":"Echo text.","signature":"(text)","parameters":[],
                    "returns":{"kind":"any","name":"Any"}
                }
            }]
        }]})
    }

    fn register(registry: &Registry, owner: &str) {
        registry
            .register("s".into(), owner.into(), manifest(), &Names::default())
            .unwrap();
    }

    #[test]
    fn a_refused_name_is_in_the_message() {
        let named = |tool: &str| {
            let text = manifest().to_string().replace("fixture.echo", tool);
            serde_json::from_str::<Value>(&text).unwrap()
        };
        let existing = Names {
            extensions: vec!["greeting".into()],
            reserved: vec!["edit".into(), "task.wait".into()],
            tools: vec![crate::extensions::HeldTool {
                name: "notes/add".into(),
                extension: "notes".into(),
                holder: Holder::Gateway,
            }],
        };
        let refusal = |wire: Value| {
            let registry = Registry::default();
            let created = Manifest::check(wire.clone()).and_then(|own| own.fits(&existing));
            let error = registry.register("s".into(), "a".into(), wire, &existing);
            let error = error.unwrap_err();
            assert_eq!(created.unwrap_err().envelope(), error.envelope());
            assert_eq!(
                (error.status, error.kind()),
                (409, "client_extension_conflict")
            );
            error.envelope()["error"]["message"]
                .as_str()
                .unwrap()
                .to_owned()
        };
        for (tool, word) in [
            ("edit", "edit"),
            ("edit.lines", "edit"),
            ("task", "task.wait"),
            ("task_wait", "task.wait"),
        ] {
            assert_eq!(
                refusal(named(tool)),
                format!(
                    "The tool name `{tool}` is reserved: Vis or the language of the session uses `{word}`. Rename the tool."
                )
            );
        }
        assert_eq!(
            refusal(named("notes.add")),
            "The tool name `notes.add` is taken: the extension `notes` has the tool `notes/add`. Rename the tool."
        );
        let client = Registry::default();
        register(&client, "a");
        let mut later = Names {
            tools: client.held_tools("s"),
            ..Names::default()
        };
        assert_eq!(
            later.take("echo", ["fixture.echo".to_owned()]).unwrap_err(),
            "The tool name `fixture.echo` is taken: the client extension `fixture` has the tool `fixture.echo` until its client leaves. Rename the tool, or reload the extensions after that."
        );
        assert!(client.held_tools("other").is_empty());
        let mut held = manifest();
        held["extensions"][0]["name"] = "greeting".into();
        assert_eq!(
            refusal(held),
            "The session already has an extension `greeting`."
        );
        let registry = Registry::default();
        let free = registry.register("s".into(), "a".into(), named("notes.edit"), &existing);
        assert!(free.is_ok());
    }

    #[test]
    fn a_call_takes_one_of_two_results() {
        race(
            || {
                let registry = Arc::new(Registry::default());
                register(&registry, "a");
                let binding = registry.binding("s").unwrap();
                let call = registry
                    .invoke(
                        &binding,
                        "1".into(),
                        "fixture.echo",
                        Arguments::default(),
                        Expected::Value,
                    )
                    .unwrap();
                (registry, Lock::new(Some(call)), AtomicU8::new(0))
            },
            |(registry, _, taken)| answer(registry, "left", taken),
            |(registry, _, taken)| answer(registry, "right", taken),
            |(registry, call, taken)| {
                assert_eq!(taken.load(Ordering::SeqCst), 1);
                let result = ready(call.take().unwrap()).unwrap();
                assert!(registry.result("s", "a", "1", result).is_ok());
            },
        );
    }

    fn answer(registry: &Registry, text: &str, taken: &AtomicU8) {
        let result = json!({"status":"success","result":text});
        let result = serde_json::from_value(result).unwrap();
        if registry.result("s", "a", "1", result).is_ok() {
            taken.fetch_add(1, Ordering::SeqCst);
        }
    }

    #[test]
    fn a_released_client_never_takes_the_extensions_of_the_next_one() {
        let attach = |registry: &Registry, sid: String, owner: &str| {
            registry.attach_new(sid, owner.into(), Manifest(Arc::default()));
        };
        race(
            || {
                let registry = Registry::default();
                (0..32).for_each(|n| attach(&registry, format!("{n:02}"), "a"));
                registry
            },
            |registry| registry.release(&["a".into()]),
            |registry| {
                registry.detach_session("31");
                attach(registry, "31".into(), "b");
            },
            |registry| assert!(registry.binding("31").is_some()),
        );
    }
}
