//! Operator decisions for the HTTP picker. Never use a client-supplied policy.
use super::{Directory, Invalid, verify_set};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    os::fd::AsRawFd,
    path::{Path, PathBuf},
};
use vis_gateway_core::{HostScope, PathAction, services::FileCall};
use vis_tools::native::DirectoryCandidate;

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
    /// A snapshot of private workspaces, independent of operator exclusions.
    pub reserved: Vec<PathBuf>,
}

struct Pinned {
    start: Directory,
    full: bool,
    closed: Protection,
}

struct Protection {
    present: Vec<Directory>,
    /// A reserved path may not exist yet. Pin its nearest existing ancestor
    /// so an attachment cannot include it after creation.
    absent: Vec<(PathBuf, Directory)>,
}

impl Protection {
    fn pin<'a>(
        required: impl Iterator<Item = &'a PathBuf>,
        reserved: &[PathBuf],
    ) -> Result<Self, Invalid> {
        let mut present = required
            .map(|root| Directory::pin(root))
            .collect::<Result<Vec<_>, _>>()?;
        let mut absent = Vec::new();
        for path in reserved {
            for ancestor in path.ancestors() {
                match std::fs::symlink_metadata(ancestor) {
                    Ok(_) => {
                        let dir = Directory::pin(ancestor)?;
                        if ancestor == path {
                            present.push(dir);
                        } else {
                            absent.push((path.clone(), dir));
                        }
                        break;
                    }
                    Err(error) if error.kind() == std::io::ErrorKind::NotFound => (),
                    Err(_) => return Err(Invalid),
                }
            }
        }
        Ok(Self { present, absent })
    }

    fn permits(&self, scope: HostScope<'_>, action: PathAction, target: &Directory) -> bool {
        let present = self
            .present
            .iter()
            .map(|dir| dir.chain.as_slice())
            .collect::<Vec<_>>();
        crate::host::runtime::member::outside_private(
            &target.chain,
            (action == PathAction::Attach).then_some(&target.file),
        ) && scope.permits(action, &target.chain, &present)
            && (action == PathAction::Browse
                || !self.absent.iter().any(|(_, ancestor)| {
                    target
                        .chain
                        .last()
                        .is_some_and(|id| ancestor.chain.contains(id))
                }))
    }

    fn verify<'a>(
        &'a self,
        dirs: impl Iterator<Item = &'a Directory> + Clone,
    ) -> Result<(), Invalid> {
        verify_set(
            self.present
                .iter()
                .chain(self.absent.iter().map(|(_, ancestor)| ancestor))
                .chain(dirs),
            || {},
        )?;
        for (path, _) in &self.absent {
            match std::fs::symlink_metadata(path) {
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => (),
                _ => return Err(Invalid),
            }
        }
        Ok(())
    }
}

impl Access {
    /// A legacy project is not a new picker grant. Never trust a stored path alone.
    pub(crate) fn separate(path: &Path, protected: &[PathBuf]) -> Result<(), Invalid> {
        let target = Directory::pin(path)?;
        let reserved = crate::host::runtime::member::picker_roots();
        let closed = Protection::pin(protected.iter(), &reserved)?;
        if !closed.permits(HostScope::Full, PathAction::Attach, &target) {
            return Err(Invalid);
        }
        closed.verify([&target].into_iter())?;
        (closed.permits(HostScope::Full, PathAction::Attach, &target)
            && reserved == crate::host::runtime::member::picker_roots())
        .then_some(())
        .ok_or(Invalid)
    }
    fn pin(&self) -> Result<Pinned, Invalid> {
        let rule = &self.approval;
        let start = Directory::pin(&rule.root)?;
        let id = start.chain.last().ok_or(Invalid)?;
        if id.filesystem != rule.device || id.object != u128::from(rule.inode) {
            return Err(Invalid);
        }
        let closed = Protection::pin(self.protected.iter().chain(&rule.exclude), &self.reserved)?;
        // A browse response always publishes the start as its home.
        if !closed.permits(HostScope::Full, PathAction::Browse, &start) {
            return Err(Invalid);
        }
        Ok(Pinned {
            start,
            full: rule.scope == Reach::Full,
            closed,
        })
    }

    pub(crate) fn attach(&self, root: &str) -> Result<vis_gateway_core::DirectoryId, Invalid> {
        let grant = self.pin()?;
        let target = grant.resolve(Path::new(root), PathAction::Attach)?;
        grant.verify(&target, PathAction::Attach)?;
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
                grant.verify(&target, PathAction::Browse)?;
                let entries = DirectoryCandidate::select_directories(&target.file, 4096, |name| {
                    let child = path.join(name);
                    grant.resolve(&child, PathAction::Browse).ok()?;
                    Some(entry(name, &child))
                })
                .map_err(|_| Invalid)?;
                let parent = path
                    .parent()
                    .filter(|p| grant.resolve(p, PathAction::Browse).is_ok());
                let _guard = current()?;
                grant.verify(&target, PathAction::Browse)?;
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
                grant.verify(&target, PathAction::Attach)?;
                let _guard = current()?;
                grant.verify(&target, PathAction::Attach)?;
                // SAFETY: the parent stays pinned and the name is a single terminated component.
                if unsafe { libc::mkdirat(target.file.as_raw_fd(), leaf.as_ptr(), 0o700) } != 0 {
                    return Err(Invalid);
                }
                grant.verify(&target, PathAction::Attach)?;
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
        self.closed
            .permits(scope, action, &dir)
            .then_some(dir)
            .ok_or(Invalid)
    }
    fn verify(&self, target: &Directory, action: PathAction) -> Result<(), Invalid> {
        self.closed.verify([&self.start, target].into_iter())?;
        if !self.closed.permits(HostScope::Full, action, target) {
            return Err(Invalid);
        }
        Ok(())
    }
}
