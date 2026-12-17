//! Session callbacks owned by a live client lease. No executable code is stored.

mod validate;

use super::Names;
use crate::ApiError;
use serde_json::{Value, json};
use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet, VecDeque},
    future::Future,
    pin::Pin,
    rc::Rc,
    task::{Context, Poll, Waker},
};

pub const RESULT_LIMIT: usize = 1_048_576;
const PENDING_LIMIT: usize = 64;
const RETAINED_LIMIT: usize = 256;

struct Registration {
    owner: String,
    specs: Vec<Value>,
    calls: BTreeMap<String, Call>,
    finished: VecDeque<String>,
    era: Rc<()>,
}

struct Call {
    wire: Value,
    cell: Rc<RefCell<State>>,
    response: Option<Value>,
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
    era: Rc<()>,
}

/// The host polls a call while its invoking turn is alive. It owns timeout and
/// cancellation. Dropping this handle cancels the pending invocation.
pub struct Pending {
    cell: Rc<RefCell<State>>,
    era: Rc<()>,
    id: String,
    sid: String,
    registry: Rc<Registry>,
}

impl std::fmt::Debug for Pending {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Pending { .. }")
    }
}

impl Pending {
    pub fn take_activity(&self) -> Option<Value> {
        self.cell.borrow_mut().activity.take()
    }
}

impl Future for Pending {
    type Output = Result<Reply, ApiError>;
    fn poll(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Self::Output> {
        let mut state = self.cell.borrow_mut();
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
        if let Some(r) = self.registry.0.borrow_mut().get_mut(&self.sid)
            && Rc::ptr_eq(&r.era, &self.era)
            && r.calls.get(&self.id).is_some_and(|c| c.response.is_none())
        {
            r.calls.remove(&self.id);
        }
    }
}

#[derive(Default)]
pub struct Registry(RefCell<BTreeMap<String, Registration>>);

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

pub(super) fn invalid_manifest(field: Option<(&'static str, bool)>) -> ApiError {
    let code = "invalid_client_extension";
    if let Some((name, allowed)) = field {
        let message = if allowed {
            format!("Invalid client extension field: {name}.")
        } else {
            format!("A client extension cannot declare {name}.")
        };
        ApiError::new(400, code, &message)
            .public(&message)
            .extra("manifest_field", name)
    } else {
        public(400, code, "Check the client extension declaration.")
    }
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
pub struct Manifest(Vec<Value>);

impl std::fmt::Debug for Manifest {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Manifest { .. }")
    }
}

impl Manifest {
    pub fn check(wire: Value, existing: &Names) -> Result<Self, ApiError> {
        let specs = validate::manifest(wire)?;
        let by_name = by_name(&specs);
        if by_name.len() != specs.len() {
            return Err(conflict(
                "Existing declarations can change only their prompt",
            ));
        }
        check_names(&specs, &by_name, existing)?;
        Ok(Self(specs))
    }

    /// Load warnings as `(extension name, text)`: parameter names with a time unit.
    #[must_use]
    pub fn warnings(&self) -> Vec<(String, String)> {
        validate::duration_warnings(&self.0)
    }
}

fn by_name(specs: &[Value]) -> BTreeMap<&str, &Value> {
    specs
        .iter()
        .map(|s| (s["name"].as_str().unwrap_or_default(), s))
        .collect()
}

fn check_names(
    specs: &[Value],
    by_name: &BTreeMap<&str, &Value>,
    existing: &Names,
) -> Result<(), ApiError> {
    validate::symbol_metadata(specs)?;
    let aliases: BTreeSet<_> = specs
        .iter()
        .map(|s| s["alias"].as_str().unwrap_or_default())
        .collect();
    let tools: Vec<_> = specs
        .iter()
        .flat_map(|s| s["symbols"].as_array().into_iter().flatten())
        .map(|s| s["name"].as_str().unwrap_or_default())
        .collect();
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
        self.0
            .borrow_mut()
            .entry(sid)
            .or_insert_with(|| Registration {
                owner,
                specs: manifest.0,
                calls: BTreeMap::new(),
                finished: VecDeque::new(),
                era: Rc::new(()),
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
        let mut all = self.0.borrow_mut();
        let prior = all.get_mut(&sid);
        if prior.as_ref().is_some_and(|r| r.owner != owner) {
            return Err(owner_error("Another client owns these session extensions"));
        }
        let by_name = by_name(&specs);
        if by_name.len() != specs.len()
            || prior.as_ref().is_some_and(|r| {
                r.specs.iter().any(|before| {
                    by_name
                        .get(before["name"].as_str().unwrap_or_default())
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
            r.specs = specs;
        } else {
            all.insert(
                sid,
                Registration {
                    owner,
                    specs,
                    calls: BTreeMap::new(),
                    finished: VecDeque::new(),
                    era: Rc::new(()),
                },
            );
        }
        Ok(warnings)
    }

    pub fn declarations(&self, sid: &str) -> Vec<Value> {
        self.0
            .borrow()
            .get(sid)
            .map_or_else(Vec::new, |r| r.specs.clone())
    }

    pub fn binding(&self, sid: &str) -> Option<Binding> {
        self.0.borrow().get(sid).map(|r| Binding {
            sid: sid.into(),
            era: r.era.clone(),
        })
    }

    /// Check that the declaration era has not been detached or replaced.
    pub fn is_current(&self, binding: &Binding) -> bool {
        self.0
            .borrow()
            .get(&binding.sid)
            .is_some_and(|row| Rc::ptr_eq(&row.era, &binding.era))
    }

    pub fn detach_owned(&self, sid: &str, owner: &str) -> Result<(), ApiError> {
        let mut all = self.0.borrow_mut();
        if let Some(r) = all.get_mut(sid) {
            owned(Some(r), owner)?;
        }
        let row = all.remove(sid);
        drop(all);
        detach(row);
        Ok(())
    }

    pub fn detach_session(&self, sid: &str) {
        let row = self.0.borrow_mut().remove(sid);
        detach(row);
    }

    pub fn release(&self, owners: &[String]) {
        let ids: Vec<_> = self
            .0
            .borrow()
            .iter()
            .filter(|(_, r)| owners.contains(&r.owner))
            .map(|(id, _)| id.clone())
            .collect();
        for id in ids {
            self.detach_session(&id);
        }
    }

    pub fn pending(&self, sid: &str, owner: &str) -> Result<Value, ApiError> {
        let mut all = self.0.borrow_mut();
        let r = owned(all.get_mut(sid), owner)?;
        Ok(
            json!({"calls":r.calls.values().filter(|c|c.response.is_none()).map(|c|&c.wire).collect::<Vec<_>>()}),
        )
    }

    /// Queue a declared symbol with a fresh call ID.
    pub fn invoke(
        self: &Rc<Self>,
        binding: &Binding,
        id: String,
        name: &str,
        args: Vec<Value>,
        kwargs: Value,
    ) -> Result<Pending, ApiError> {
        let sid = &binding.sid;
        let mut all = self.0.borrow_mut();
        let r = all
            .get_mut(sid)
            .filter(|r| Rc::ptr_eq(&r.era, &binding.era))
            .ok_or_else(gone)?;
        if !r.specs.iter().any(|d| {
            d["symbols"]
                .as_array()
                .into_iter()
                .flatten()
                .any(|t| t["name"] == name)
                || d["gates"]
                    .as_array()
                    .is_some_and(|gates| gates.iter().any(|g| g["symbol"] == name))
        }) || r.calls.contains_key(&id)
        {
            return Err(gone());
        }
        if r.calls.len() - r.finished.len() >= PENDING_LIMIT {
            return Err(ApiError::new(
                429,
                "client_call_limit",
                "Too many pending application calls",
            ));
        }
        let cell = Rc::new(RefCell::new(State::default()));
        r.calls.insert(
            id.clone(),
            Call {
                wire: json!({"id":id,"name":name,"args":args,"kwargs":kwargs}),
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
        if !validate::activity(&value) {
            return Err(ApiError::new(
                400,
                "invalid_client_activity",
                "Invalid Activity presentation",
            ));
        }
        let wake = {
            let mut all = self.0.borrow_mut();
            let call = owned(all.get_mut(sid), owner)?
                .calls
                .get(id)
                .filter(|c| c.response.is_none())
                .ok_or_else(gone)?;
            let mut state = call.cell.borrow_mut();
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
        let mut all = self.0.borrow_mut();
        let call = owned(all.get_mut(sid), owner)?
            .calls
            .get(id)
            .ok_or_else(gone)?;
        match &call.response {
            Some(before) if before == value => Ok(None),
            Some(_) => Err(ApiError::new(
                409,
                "client_call_conflict",
                "Application call already has a different result",
            )),
            None => Ok(Some(ids)),
        }
    }

    pub fn result(
        &self,
        sid: &str,
        owner: &str,
        id: &str,
        payload: Value,
        attachments: Vec<Value>,
    ) -> Result<(), ApiError> {
        if self.result_ids(sid, owner, id, &payload)?.is_none() {
            return Ok(());
        }
        let wake = {
            let mut all = self.0.borrow_mut();
            let r = owned(all.get_mut(sid), owner)?;
            let call = r.calls.get_mut(id).ok_or_else(gone)?;
            call.response = Some(payload.clone());
            let mut state = call.cell.borrow_mut();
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
            let mut state = c.cell.borrow_mut();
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
