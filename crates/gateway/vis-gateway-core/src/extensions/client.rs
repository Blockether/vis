//! Session callbacks owned by a live client lease. No executable code is stored.

mod validate;
pub(super) use validate::Refused;

use super::Names;
use crate::{ApiError, rules::Shape};
use serde::Deserialize;
use serde_json::Value;
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet, VecDeque},
    future::Future,
    pin::Pin,
    sync::Arc,
    task::{Context, Poll, Waker},
};
use vis_codec::lock::Lock;
use vis_contract::{
    extensions::{ClientCall, ClientCalls},
    foreign,
    open::Object,
};

pub const RESULT_LIMIT: usize = 1_048_576;
const PENDING_LIMIT: usize = 64;
const RETAINED_LIMIT: usize = 256;

struct Registration {
    owner: String,
    specs: Arc<[Value]>,
    calls: BTreeMap<String, Call>,
    finished: VecDeque<String>,
    era: Arc<()>,
}

struct Call {
    wire: ClientCall,
    cell: Arc<Lock<State>>,
    response: Option<Value>,
}

impl Call {
    /// Whether `result` is new. The same result again changes nothing.
    fn waits_for(&self, result: &Value) -> Result<bool, ApiError> {
        match &self.response {
            Some(before) if before == result => Ok(false),
            Some(_) => Err(ApiError::new(
                409,
                "client_call_conflict",
                "Application call already has a different result",
            )),
            None => Ok(true),
        }
    }
}

#[derive(Default)]
struct State {
    reply: Option<Result<Reply, ApiError>>,
    activity: Option<Value>,
    wake: Option<Waker>,
}

#[derive(Debug)]
pub struct Reply {
    pub payload: Value,
    pub attachments: Vec<Value>,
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
    pub fn take_activity(&self) -> Option<Value> {
        self.cell.lock().activity.take()
    }
}

impl Future for Pending {
    type Output = Result<Reply, ApiError>;
    fn poll(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Self::Output> {
        let mut state = self.cell.lock();
        if let Some(reply) = state.reply.take() {
            Poll::Ready(reply)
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
            && r.calls.get(&self.id).is_some_and(|c| c.response.is_none())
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

pub(super) fn invalid_manifest(refused: Refused<'_>) -> ApiError {
    let code = "invalid_client_extension";
    let (name, message) = match refused {
        Refused::Forbidden(name) => (name, format!("A client extension cannot declare {name}.")),
        Refused::Wrong(name) => (name, format!("Invalid client extension field: {name}.")),
        Refused::Unknown => {
            return public(400, code, "Check the client extension declaration.");
        }
    };
    ApiError::new(400, code, &message)
        .public(&message)
        .extra("manifest_field", name)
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

fn conflict(message: &'static str) -> ApiError {
    public(409, "client_extension_conflict", message)
}

fn names_overlap(a: &str, b: &str) -> bool {
    a == b
        || a.strip_prefix(b).is_some_and(|s| s.starts_with('.'))
        || b.strip_prefix(a).is_some_and(|s| s.starts_with('.'))
}

/// A validated set of callbacks without any session or lease side effects.
#[derive(Clone)]
pub struct Manifest(Arc<[Value]>);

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

/// The declarations of one client.
#[derive(Deserialize)]
#[serde(default, bound(deserialize = "T: Deserialize<'de> + Default"))]
struct ClientExtensions<T> {
    #[serde(deserialize_with = "foreign::rows")]
    extensions: Vec<T>,
}

impl<T> Default for ClientExtensions<T> {
    fn default() -> Self {
        Self {
            extensions: Vec::new(),
        }
    }
}

/// The names in a client extension. The gateway checks them and serves the extension as it came.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Declared<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    alias: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::rows")]
    symbols: Vec<DeclaredTool<'a>>,
    #[serde(borrow, deserialize_with = "foreign::rows")]
    gates: Vec<DeclaredGate<'a>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct DeclaredTool<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    tag: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::texts")]
    params: Vec<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    contract: DeclaredContract<'a>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct DeclaredContract<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    name: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    tag: Cow<'a, str>,
}

impl DeclaredTool<'_> {
    /// Whether its contract is about this tool.
    fn has_own_contract(&self) -> bool {
        self.contract.name == self.name && self.contract.tag == self.tag
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct DeclaredGate<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    op: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    symbol: Cow<'a, str>,
}

impl<'a> Declared<'a> {
    fn read(spec: &'a Value) -> Self {
        foreign::view(spec)
    }

    fn has_callable(&self, name: &str) -> bool {
        self.symbols.iter().any(|tool| tool.name == name)
            || self.gates.iter().any(|gate| gate.symbol == name)
    }
}

type ByName<'a> = BTreeMap<Cow<'a, str>, &'a Value>;

fn by_name(specs: &[Value]) -> ByName<'_> {
    let rows = specs.iter();
    rows.map(|spec| (Declared::read(spec).name, spec)).collect()
}

fn check_names(specs: &[Value], by_name: &ByName<'_>, existing: &Names) -> Result<(), ApiError> {
    let declared: Vec<_> = specs.iter().map(Declared::read).collect();
    let aliases: BTreeSet<_> = declared.iter().map(|spec| &spec.alias).collect();
    let tools = declared.iter().flat_map(|spec| &spec.symbols);
    let tools: Vec<_> = tools.map(|tool| tool.name.as_ref()).collect();
    if aliases.len() != specs.len()
        || existing
            .extensions
            .iter()
            .any(|n| by_name.contains_key(n.as_str()))
        || tools.iter().enumerate().any(|(i, a)| {
            tools.iter().skip(i + 1).any(|b| names_overlap(a, b))
                || existing.symbols.iter().any(|b| names_overlap(a, b))
        })
    {
        return Err(conflict("Extension or symbol name already exists"));
    }
    Ok(())
}

impl Registry {
    pub(crate) fn attach_new(&self, sid: String, owner: String, manifest: Manifest) {
        self.0.lock().entry(sid).or_insert_with(|| Registration {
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
                    by_name
                        .get(&Declared::read(before).name)
                        .is_none_or(|after| without_prompt(before) != without_prompt(after))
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

    pub fn declarations(&self, sid: &str) -> Arc<[Value]> {
        let all = self.0.lock();
        all.get(sid).map(|r| r.specs.clone()).unwrap_or_default()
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
        let waiting = r.calls.values().filter(|call| call.response.is_none());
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
        args: Vec<Value>,
        kwargs: Object,
    ) -> Result<Pending, ApiError> {
        let sid = &binding.sid;
        let mut all = self.0.lock();
        let r = all
            .get_mut(sid)
            .filter(|r| Arc::ptr_eq(&r.era, &binding.era))
            .ok_or_else(gone)?;
        let mut declared = r.specs.iter().map(Declared::read);
        if !declared.any(|spec| spec.has_callable(name)) || r.calls.contains_key(&id) {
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
                    args,
                    kwargs,
                },
                cell: cell.clone(),
                response: None,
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

    pub fn activity(&self, sid: &str, owner: &str, id: &str, value: Value) -> Result<(), ApiError> {
        if !Shape::ActivityPresentation.fits(&value) {
            return Err(ApiError::new(
                400,
                "invalid_client_activity",
                "Invalid Activity presentation",
            ));
        }
        let wake = {
            let mut all = self.0.lock();
            let call = owned(all.get_mut(sid), owner)?
                .calls
                .get(id)
                .filter(|c| c.response.is_none())
                .ok_or_else(gone)?;
            let mut state = call.cell.lock();
            state.activity = Some(value);
            state.wake.take()
        };
        if let Some(w) = wake {
            w.wake();
        }
        Ok(())
    }

    /// Validate the complete result before resolving attachments.
    pub fn result_ids(
        &self,
        sid: &str,
        owner: &str,
        id: &str,
        value: &Value,
    ) -> Result<Option<Vec<String>>, ApiError> {
        let ids = validate::result(value)?;
        let mut all = self.0.lock();
        let call = owned(all.get_mut(sid), owner)?
            .calls
            .get(id)
            .ok_or_else(gone)?;
        Ok(call.waits_for(value)?.then_some(ids))
    }

    pub fn result(
        &self,
        sid: &str,
        owner: &str,
        id: &str,
        payload: Value,
        attachments: Vec<Value>,
    ) -> Result<(), ApiError> {
        validate::result(&payload)?;
        let wake = {
            let mut all = self.0.lock();
            let r = owned(all.get_mut(sid), owner)?;
            let call = r.calls.get_mut(id).ok_or_else(gone)?;
            if !call.waits_for(&payload)? {
                return Ok(());
            }
            call.response = Some(payload.clone());
            let mut state = call.cell.lock();
            state.reply = Some(Ok(Reply {
                payload,
                attachments,
            }));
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

fn without_prompt(v: &Value) -> Value {
    let mut copy = v.clone();
    if let Some(fields) = copy.as_object_mut() {
        fields.shift_remove("prompt");
    }
    copy
}

fn detach(r: Option<Registration>) {
    for c in r
        .into_iter()
        .flat_map(|r| r.calls.into_values())
        .filter(|c| c.response.is_none())
    {
        let wake = {
            let mut state = c.cell.lock();
            state.reply = Some(Err(ApiError::new(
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
    fn a_call_takes_one_of_two_results() {
        race(
            || {
                let registry = Arc::new(Registry::default());
                register(&registry, "a");
                let binding = registry.binding("s").unwrap();
                let call = registry
                    .invoke(&binding, "1".into(), "fixture.echo", vec![], Object::new())
                    .unwrap();
                (registry, Lock::new(Some(call)), AtomicU8::new(0))
            },
            |(registry, _, taken)| answer(registry, "left", taken),
            |(registry, _, taken)| answer(registry, "right", taken),
            |(registry, call, taken)| {
                assert_eq!(taken.load(Ordering::SeqCst), 1);
                let reply = ready(call.take().unwrap()).unwrap().payload;
                assert!(registry.result("s", "a", "1", reply, vec![]).is_ok());
            },
        );
    }

    fn answer(registry: &Registry, text: &str, taken: &AtomicU8) {
        let result = json!({"status":"success","result":text});
        if registry.result("s", "a", "1", result, vec![]).is_ok() {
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
