//! Private one-shot native jobs only. No shell, tool relay, agent callbacks,
//! Council or legacy runtime pool. Unsupported platforms have no entry point.
use super::{
    Invalid,
    credentials::{Approved, Credential, Login},
    enrollment::{Parties, Target},
    session::Sessions,
};
use crate::identity_files::worker_state::{MAX, State};
use std::{
    io::{Read, Write},
    path::PathBuf,
    time::{Duration, Instant},
};
use vis_codec::etag::sha256;
use vis_contract::{
    runtime::ToolBinding,
    services::binding,
    worker::{Call, CallKind},
};
use vis_tools::jail::Jail;
use zeroize::Zeroizing;

/// The host establishes the source, never the runtime call. A delegated
/// agent needs its own independent grant, not its parent's identity alone.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize)]
pub enum Source {
    Direct,
    Agent([u8; 32]),
}

/// The host knows whether this is first use. Never retry a failed resume as new.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Start {
    Create,
    Resume,
}

/// Supplied only by the trusted host. The entry is an immutable, verified
/// native snapshot, never a project path or interpreter. Rotate generation
/// on regrant, rejoin, binding change or change of the approved binary.
#[derive(Clone, PartialEq, Eq)]
pub struct Grant {
    pub project: String,
    pub(crate) execution: crate::store::project_admin::Execution,
    pub generation: [u8; 32],
    pub entry: PathBuf,
    /// Dedicated private directory per binding, outside all guest roots.
    pub checkpoint: PathBuf,
}
impl std::fmt::Debug for Grant {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Grant(..)")
    }
}

/// Resolve the exact private session from independent host pins. Require live
/// execute permission and resource reservation. Serialize changes with dispatch.
/// No implicit permission from membership, session ownership or project ID.
pub trait Policy {
    fn execution(&self, target: Target, session: &str, source: Source) -> Result<Grant, Invalid>;
    fn delegation(&self) -> Result<Permit, Invalid> {
        Err(Invalid)
    }
}

/// A host-issued assignment for exactly one private job. Keep the permit in
/// the host policy, not the worker. Withdrawal removes it before the next poll.
/// Never resolve an agent through its parent's direct assignment.
#[derive(Clone)]
pub struct Permit {
    nonce: [u8; 32],
    target: Target,
    login: Login,
    session: String,
    source: Source,
    grant: Grant,
}
impl std::fmt::Debug for Permit {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Permit(..)")
    }
}
impl Permit {
    pub fn issue(caller: &Caller<'_>, session: &str, grant: Grant) -> Result<Self, Invalid> {
        let target = caller.target;
        let source = caller.source;
        if session.is_empty()
            || source == Source::Direct
            || source == Source::Agent([0; 32])
            || grant.generation == [0; 32]
        {
            return Err(Invalid);
        }
        drop(grant.execution.guard(target, &grant.project)?);
        let mut nonce = [0; 32];
        getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
        Ok(Self {
            nonce,
            login: caller.credential.login(),
            target,
            session: session.into(),
            source,
            grant,
        })
    }
    fn authorize(
        &self,
        caller: &Caller<'_>,
        session: &str,
        grant: &mut Grant,
    ) -> Result<(), Invalid> {
        if self.target != caller.target
            || !self.login.matches(caller.credential)
            || self.session != session
            || self.source != caller.source
            || &self.grant != grant
        {
            return Err(Invalid);
        }
        grant.generation = sha256(&[grant.generation, self.nonce].concat());
        Ok(())
    }
}

pub struct Caller<'a> {
    pub source: Source,
    pub credential: &'a Credential,
    pub target: Target,
    pub parties: &'a Parties<'a>,
}
impl std::fmt::Debug for Caller<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Caller(..)")
    }
}

/// A single exclusively leased checkpoint. Never deserialize a handle or accept
/// caller-selected bindings, workspace paths or checkpoint identifiers.
pub struct Worker<'a, R> {
    sessions: &'a Sessions<'a, R>,
    policy: &'a dyn Policy,
    target: Target,
    login: Login,
    session: String,
    owner: String,
    grant: Grant,
    source: Source,
    tool: String,
    state: State,
}
impl<R> std::fmt::Debug for Worker<'_, R> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Worker(..)")
    }
}

fn resolve<R: Approved>(
    sessions: &Sessions<'_, R>,
    policy: &dyn Policy,
    caller: &Caller<'_>,
    id: &str,
) -> Result<(String, Grant), Invalid> {
    let target = caller.target;
    let source = caller.source;
    let binding = sessions.binding(target)?;
    let row = binding
        .resume(sessions.store, id)
        .map_err(|_| Invalid)?
        .ok_or(Invalid)?;
    if row.archived_at.is_some() || row.id != id {
        return Err(Invalid);
    }
    if source == Source::Agent([0; 32]) {
        return Err(Invalid);
    }
    let mut grant = policy.execution(target, id, source)?;
    if !vis_codec::id::is_uuid(&grant.project) || grant.generation == [0; 32] {
        return Err(Invalid);
    }
    if matches!(source, Source::Agent(_)) {
        policy.delegation()?.authorize(caller, id, &mut grant)?;
    }
    Ok((binding.row, grant))
}

fn fresh(caller: &Caller<'_>, wall: u64) -> bool {
    super::credentials::ticks().is_ok_and(|ticks| caller.credential.current(false, wall, ticks))
}

// Synchronous dispatch stays on the calling thread. Count attempts and
// returned children separately, without mixing parallel tests.
#[cfg(test)]
std::thread_local! {
    static LEAF_SPAWNS: std::cell::Cell<(usize, usize)> = const { std::cell::Cell::new((0, 0)) };
}

#[cfg(test)]
pub(super) fn leaf_spawns() -> (usize, usize) {
    LEAF_SPAWNS.get()
}

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

impl<'a, R: Approved> Worker<'a, R> {
    pub fn bind(
        sessions: &'a Sessions<'a, R>,
        policy: &'a dyn Policy,
        caller: &Caller<'_>,
        id: &str,
        start: Start,
    ) -> Result<Self, Invalid> {
        let target = caller.target;
        sessions
            .authority
            .dispatch(caller.credential, target, caller.parties, || {
                let (owner, grant) = resolve(sessions, policy, caller, id)?;
                let scope = sha256(
                    &serde_json::to_vec(&(
                        "vis:private-worker",
                        target.gateway.as_bytes(),
                        target.human.as_bytes(),
                        target.client.as_bytes(),
                        target.surface,
                        target.client_purpose,
                        caller.source,
                        id,
                        &owner,
                        &grant.project,
                        grant.generation,
                        grant.execution.scope,
                        &grant.entry,
                        &grant.checkpoint,
                    ))
                    .map_err(|_| Invalid)?,
                );
                let mut nonce = [0u8; 16];
                getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
                let tool = format!("private_{:032x}", u128::from_be_bytes(nonce));
                Ok(move || {
                    let guard = grant
                        .execution
                        .guard_with(target, &grant.project, |wall| fresh(caller, wall))?;
                    let state = State::open(&grant.checkpoint, scope, start == Start::Create)?;
                    drop(guard);
                    Ok(Self {
                        sessions,
                        policy,
                        target,
                        login: caller.credential.login(),
                        session: id.to_owned(),
                        owner,
                        state,
                        source: caller.source,
                        tool,
                        grant,
                    })
                })
            })
    }

    fn checked<T>(
        &self,
        caller: &Caller<'_>,
        commit: impl FnOnce() -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        if self.target != caller.target
            || self.source != caller.source
            || !self.login.matches(caller.credential)
        {
            return Err(Invalid);
        }
        self.sessions
            .authority
            .dispatch(caller.credential, self.target, caller.parties, || {
                let (owner, grant) = resolve(self.sessions, self.policy, caller, &self.session)?;
                if owner != self.owner || grant != self.grant {
                    return Err(Invalid);
                }
                Ok(|| {
                    let _grant = self.grant.execution.guard_with(
                        self.target,
                        &self.grant.project,
                        |wall| fresh(caller, wall),
                    )?;
                    commit()
                })
            })
    }

    /// Advertise only this leaf. Never append host or subagent services.
    pub fn binding(&self, caller: &Caller<'_>) -> Result<ToolBinding, Invalid> {
        self.checked(caller, || {
            Ok(binding(
                &self.tool,
                &[],
                &[],
                "Run the approved private operation.",
            ))
        })
    }

    /// The reviewed leaf reads its previous opaque state to EOF. Only a
    /// successful, bounded stdout replaces it. Output never dispatches a tool.
    pub fn invoke(
        &mut self,
        call: &Call,
        caller: &Caller<'_>,
        jail: &Jail,
    ) -> Result<Zeroizing<Vec<u8>>, Invalid> {
        if call.target != self.tool
            || call.kind != CallKind::Tool
            || call.package.is_some()
            || !call.arguments.is_empty()
            || call.context != Default::default()
        {
            return Err(Invalid);
        }
        let state = self.checked(caller, || self.state.load())?;
        let scratch = self.checked(caller, || {
            crate::host::runtime::scratch::create("vis-turn-")
                .map(|(_, path)| Scratch(path))
                .map_err(|_| Invalid)
        })?;
        let mut child = self.checked(caller, || {
            #[cfg(test)]
            LEAF_SPAWNS.update(|(attempts, started)| (attempts + 1, started));
            jail.spawn_leaf(&self.grant.entry, &scratch.0, || {
                // Preparing the sandbox may consume the last of either lease.
                self.grant
                    .execution
                    .check(|wall| fresh(caller, wall))
                    .map_err(|_| std::io::Error::from(std::io::ErrorKind::PermissionDenied))
            })
            .map_err(|_| Invalid)
        })?;
        #[cfg(test)]
        LEAF_SPAWNS.update(|(attempts, started)| (attempts, started + 1));
        let mut pipes = child.take_control().ok_or(Invalid)?;
        self.checked(caller, || {
            pipes.write.write_all(&state).map_err(|_| Invalid)
        })?;
        drop(pipes.write);
        let start = Instant::now();
        // stdout is blocking. The leaf cannot fork or pass descriptors, so
        // only read after exit. A full pipe also hits the deadline.
        loop {
            if start.elapsed() >= Duration::from_secs(2) {
                return Err(Invalid);
            }
            // Dropping the child stops the isolated process tree.
            self.checked(caller, || Ok(()))?;
            if let Some(status) = child.try_wait().map_err(|_| Invalid)? {
                if !status.success() {
                    return Err(Invalid);
                }
                break;
            }
            std::thread::sleep(Duration::from_millis(2));
        }
        let mut output = Zeroizing::new(Vec::with_capacity(MAX + 1));
        pipes
            .read
            .take(u64::try_from(MAX + 1).map_err(|_| Invalid)?)
            .read_to_end(&mut output)
            .map_err(|_| Invalid)?;
        if output.len() > MAX {
            return Err(Invalid);
        }
        self.checked(caller, || self.state.publish(&output))?;
        Ok(output)
    }
}
