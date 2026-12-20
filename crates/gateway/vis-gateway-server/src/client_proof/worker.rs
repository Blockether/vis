//! Private one-shot native jobs only. No shell, tool relay, agent callbacks,
//! Council or legacy runtime pool. Unsupported platforms have no entry point.
use super::{
    Invalid,
    credentials::{Approved, Credential},
    enrollment::{Parties, Target},
    session::Sessions,
};
use std::{
    io::{Read, Write},
    path::PathBuf,
    time::{Duration, Instant},
};
use vis_guest::jail::Jail;
use zeroize::Zeroizing;

const MAX: usize = 4096;

/// Supplied only by the trusted host. The entry is an immutable, verified
/// native snapshot, never a project path or interpreter. Rotate generation
/// on regrant, rejoin, binding change or change of the approved binary.
#[derive(Clone, PartialEq, Eq)]
pub struct Grant {
    pub project: String,
    pub generation: [u8; 32],
    pub entry: PathBuf,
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
    fn execution(&self, target: Target, session: &str) -> Result<Grant, Invalid>;
}

pub struct Caller<'a> {
    pub credential: &'a Credential,
    pub target: Target,
    pub parties: &'a Parties<'a>,
}
impl std::fmt::Debug for Caller<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Caller(..)")
    }
}

/// A single in-memory checkpoint. Never deserialize a handle or accept
/// caller-selected bindings, workspace paths or checkpoint identifiers.
pub struct Worker<'a, R> {
    sessions: &'a Sessions<'a, R>,
    policy: &'a dyn Policy,
    target: Target,
    session: String,
    owner: String,
    grant: Grant,
    state: Zeroizing<Vec<u8>>,
}
impl<R> std::fmt::Debug for Worker<'_, R> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Worker(..)")
    }
}

fn resolve<R: Approved>(
    sessions: &Sessions<'_, R>,
    policy: &dyn Policy,
    target: Target,
    id: &str,
) -> Result<(String, Grant), Invalid> {
    let binding = sessions.binding(target)?;
    let row = binding
        .resume(sessions.store, id)
        .map_err(|_| Invalid)?
        .ok_or(Invalid)?;
    if row.archived_at.is_some() || row.id != id {
        return Err(Invalid);
    }
    let grant = policy.execution(target, id)?;
    if !vis_codec::id::is_uuid(&grant.project) || grant.generation == [0; 32] {
        return Err(Invalid);
    }
    Ok((binding.row, grant))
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
    ) -> Result<Self, Invalid> {
        let target = caller.target;
        sessions
            .authority
            .dispatch(caller.credential, target, caller.parties, || {
                let (owner, grant) = resolve(sessions, policy, target, id)?;
                Ok(move || {
                    Ok(Self {
                        sessions,
                        policy,
                        target,
                        session: id.to_owned(),
                        owner,
                        grant,
                        state: Zeroizing::default(),
                    })
                })
            })
    }

    fn checked<T>(
        &self,
        caller: &Caller<'_>,
        commit: impl FnOnce() -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        if self.target != caller.target {
            return Err(Invalid);
        }
        self.sessions
            .authority
            .dispatch(caller.credential, self.target, caller.parties, || {
                let (owner, grant) =
                    resolve(self.sessions, self.policy, self.target, &self.session)?;
                if owner != self.owner || grant != self.grant {
                    return Err(Invalid);
                }
                Ok(commit)
            })
    }

    /// The reviewed leaf reads its previous opaque state to EOF. Only a
    /// successful, bounded stdout replaces it. Output never dispatches a tool.
    pub fn step(
        &mut self,
        caller: &Caller<'_>,
        jail: &Jail,
    ) -> Result<Zeroizing<Vec<u8>>, Invalid> {
        let scratch = self.checked(caller, || {
            crate::host::runtime::scratch::create("vis-turn-")
                .map(|(_, path)| Scratch(path))
                .map_err(|_| Invalid)
        })?;
        let mut child = self.checked(caller, || {
            jail.spawn_leaf(&self.grant.entry, &scratch.0, || Ok(()))
                .map_err(|_| Invalid)
        })?;
        let mut pipes = child.take_control().ok_or(Invalid)?;
        self.checked(caller, || {
            pipes.write.write_all(&self.state).map_err(|_| Invalid)
        })?;
        drop(pipes.write);
        let start = Instant::now();
        // stdout is blocking. The leaf cannot fork or pass descriptors, so
        // only read after exit. A full pipe also hits the deadline.
        loop {
            if start.elapsed() >= Duration::from_secs(2) {
                return Err(Invalid);
            }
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
        let result = self.checked(caller, || Ok(output.clone()))?;
        self.state = output;
        Ok(result)
    }
}
