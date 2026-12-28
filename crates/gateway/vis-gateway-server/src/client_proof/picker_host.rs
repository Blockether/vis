//! Operator decisions for the HTTP picker. Never use a client-supplied policy.
use super::{Directory, Invalid, verify_set};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    os::fd::AsRawFd,
    path::{Path, PathBuf},
};
use vis_gateway_core::{HostScope, PathAction, services::FileCall};
use vis_tools::native::{DirectoryCandidate, directory_candidates};

#[derive(Clone, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
enum Reach {
    Scoped,
    Full,
}

#[derive(Clone, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub(crate) struct Approval {
    pub gateway: String,
    pub human: String,
    pub client: String,
    scope: Reach,
    root: PathBuf,
    device: u64,
    inode: u64,
    #[serde(default)]
    exclude: Vec<PathBuf>,
}

#[derive(Clone, PartialEq, Eq)]
pub(crate) struct Access {
    pub approval: Approval,
    pub protected: Vec<PathBuf>,
}

struct Pinned {
    start: Directory,
    full: bool,
    closed: Vec<Directory>,
}

impl Access {
    /// A legacy project is not a new picker grant. Never trust a stored path alone.
    pub(crate) fn separate(path: &Path, protected: &[PathBuf]) -> Result<(), Invalid> {
        let target = Directory::pin(path)?;
        let closed = protected
            .iter()
            .map(|root| Directory::pin(root))
            .collect::<Result<Vec<_>, _>>()?;
        let chains = closed
            .iter()
            .map(|d| d.chain.as_slice())
            .collect::<Vec<_>>();
        if !HostScope::Full.permits(PathAction::Attach, &target.chain, &chains) {
            return Err(Invalid);
        }
        verify_set(closed.iter().chain([&target]), || {})
    }
    fn pin(&self) -> Result<Pinned, Invalid> {
        let rule = &self.approval;
        let start = Directory::pin(&rule.root)?;
        let id = start.chain.last().ok_or(Invalid)?;
        if id.filesystem != rule.device || id.object != u128::from(rule.inode) {
            return Err(Invalid);
        }
        let closed = self
            .protected
            .iter()
            .chain(&rule.exclude)
            .map(|p| Directory::pin(p))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(Pinned {
            start,
            full: rule.scope == Reach::Full,
            closed,
        })
    }

    pub(crate) fn attach(&self, root: &str) -> Result<vis_gateway_core::DirectoryId, Invalid> {
        let grant = self.pin()?;
        let target = grant.resolve(Path::new(root), PathAction::Attach)?;
        grant.verify(&target)?;
        target.chain.last().copied().ok_or(Invalid)
    }

    pub(crate) fn pick<G>(
        &self,
        call: FileCall,
        current: impl FnOnce() -> Result<G, Invalid>,
    ) -> Result<Value, Invalid> {
        let grant = self.pin()?;
        match call {
            FileCall::Browse { path } => {
                let path = path
                    .as_deref()
                    .filter(|s| !s.is_empty() && *s != "~")
                    .map(Path::new)
                    .unwrap_or(&grant.start.path);
                let target = grant.resolve(path, PathAction::Browse)?;
                grant.verify(&target)?;
                let mut limit = 4096;
                let names = directory_candidates(&target.file, &mut limit).map_err(|_| Invalid)?;
                let mut entries = Vec::new();
                for name in names {
                    let DirectoryCandidate::Directory(name) = name else {
                        continue;
                    };
                    if name.starts_with('.') {
                        continue;
                    }
                    let child = path.join(&name);
                    if grant.resolve(&child, PathAction::Browse).is_ok() {
                        entries.push(entry(&name, &child));
                    }
                }
                let parent = path
                    .parent()
                    .filter(|p| grant.resolve(p, PathAction::Browse).is_ok());
                grant.verify(&target)?;
                let _guard = current()?;
                Ok(
                    json!({"path":path,"home":grant.start.path,"parent":parent,"entries":entries,"is_truncated":false}),
                )
            }
            FileCall::CreateFolder { path, name } => {
                if name.is_empty()
                    || name.starts_with('.')
                    || name.contains(['/', ':', '\\'])
                    || name.chars().any(char::is_control)
                {
                    return Err(Invalid);
                }
                let target = grant.resolve(Path::new(&path), PathAction::Attach)?;
                let leaf = std::ffi::CString::new(name.as_str()).map_err(|_| Invalid)?;
                grant.verify(&target)?;
                let _guard = current()?;
                grant.verify(&target)?;
                // SAFETY: the parent stays pinned and the name is a single terminated component.
                if unsafe { libc::mkdirat(target.file.as_raw_fd(), leaf.as_ptr(), 0o700) } != 0 {
                    return Err(Invalid);
                }
                grant.verify(&target)?;
                Ok(entry(&name, &target.path.join(&name)))
            }
            _ => Err(Invalid),
        }
    }
}

fn entry(name: &str, path: &Path) -> Value {
    json!({"name":name,"path":path,"entry_count":null,"is_repo":false})
}

impl Pinned {
    fn resolve(&self, path: &Path, action: PathAction) -> Result<Directory, Invalid> {
        if !self.full && !path.starts_with(&self.start.path) {
            return Err(Invalid);
        }
        let dir = Directory::pin(path)?;
        let roots = [self.start.chain.as_slice()];
        let scope = if self.full {
            HostScope::Full
        } else {
            HostScope::Scoped(&roots)
        };
        let closed = self
            .closed
            .iter()
            .map(|d| d.chain.as_slice())
            .collect::<Vec<_>>();
        scope
            .permits(action, &dir.chain, &closed)
            .then_some(dir)
            .ok_or(Invalid)
    }
    fn verify(&self, target: &Directory) -> Result<(), Invalid> {
        verify_set(self.closed.iter().chain([&self.start, target]), || {})
    }
}
