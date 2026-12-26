//! Plan policy from host inputs. This crate does not resolve or open a path.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

mod network;
mod paths;
mod rules;
pub use network::{Egress, Method, Network, NetworkRefusal, NetworkRule};
pub use rules::{InvalidRule, Rule, split_glob};

use paths::{canonical_path, path_starts_with};
use std::{
    fmt,
    path::{Path, PathBuf},
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Access {
    Read,
    Write,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Refusal<'a> {
    OutsideRoots,
    Held,
    DenyRead(&'a Rule),
    DenyWrite(&'a Rule),
    WriteGrant,
}

impl fmt::Display for Refusal<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::OutsideRoots => out.write_str("Path escapes the allowed filesystem roots"),
            Self::Held => out.write_str(
                "This Vis process keeps the file locked; opening it would release that lock",
            ),
            Self::DenyRead(rule) => write!(
                out,
                "Blocked by jail.filesystem.deny_read: {} is closed to this session: nothing here can read or change it — continue without that file, or ask the operator to change the rule.",
                rule.as_str()
            ),
            Self::DenyWrite(rule) => write!(
                out,
                "Blocked by jail.filesystem.deny_write: {} is closed to writes in this session: nothing here can change it — continue without that file, or ask the operator to change the rule.",
                rule.as_str()
            ),
            Self::WriteGrant => {
                out.write_str("This session can write only to the paths of its write rules.")
            }
        }
    }
}

/// The host supplies canonical paths. Use a fresh view for each access and spawn.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is one limit of its own"
)]
pub struct Policy {
    pub enabled: bool,
    pub read_write: Vec<PathBuf>,
    pub read_only: Vec<PathBuf>,
    /// Runtime boot files and other grants that host file tools cannot read.
    pub process_read: Vec<PathBuf>,
    pub no_search: Vec<PathBuf>,
    pub projects: Vec<PathBuf>,
    pub deny_read: Vec<Rule>,
    pub deny_write: Vec<Rule>,
    pub deny_exec: Vec<Rule>,
    /// `Some([])` means the session can only write to its scratch directory.
    pub write_rules: Option<Vec<Rule>>,
    pub network: Network,
    pub keychain: bool,
    /// Keep each writable root directory in place: a process inside cannot
    /// delete, rename or replace it. Only macOS enforces this.
    pub pin_roots: bool,
}

#[derive(Clone, Copy, Debug)]
pub struct Scope<'a> {
    pub root: &'a Path,
    pub scratch: Option<&'a Path>,
}

#[derive(Clone, Debug, Default)]
pub struct Grants {
    pub write: Vec<Rule>,
    pub read_only: Vec<Rule>,
    pub deny: Vec<Rule>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct HostPolicy;

impl fmt::Display for HostPolicy {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(
            "Project access settings cannot expand the host policy; change the global policy first",
        )
    }
}
impl std::error::Error for HostPolicy {}

fn covered(roots: &[PathBuf], target: &Path) -> bool {
    roots
        .iter()
        .any(|root| canonical_path(root) && path_starts_with(target, root))
}

fn extend_unique<T: PartialEq>(into: &mut Vec<T>, from: impl IntoIterator<Item = T>) {
    for value in from {
        if !into.contains(&value) {
            into.push(value);
        }
    }
}

fn subset<T: PartialEq>(a: &[T], b: &[T]) -> bool {
    a.iter().all(|x| b.contains(x))
}

impl Policy {
    /// No project can relax a host rule or give itself a new root or capability.
    pub fn require_bounded(&self, desired: &Self, root_dir: &Path) -> Result<(), HostPolicy> {
        let write = |path: &Path| {
            canonical_path(path)
                && (path_starts_with(path, root_dir) || covered(&self.read_write, path))
        };
        let read =
            |path: &Path| write(path) || (canonical_path(path) && covered(&self.read_only, path));
        let keeps_denies = subset(&self.deny_read, &desired.deny_read)
            && subset(&self.deny_write, &desired.deny_write)
            && subset(&self.deny_exec, &desired.deny_exec);
        let bounded = !self.enabled
            || (desired.enabled
                && canonical_path(root_dir)
                && desired.read_write.iter().all(|p| write(p))
                && desired.read_only.iter().all(|p| read(p))
                && desired
                    .process_read
                    .iter()
                    .all(|p| read(p) || (canonical_path(p) && covered(&self.process_read, p)))
                && (!desired.keychain || self.keychain)
                && (!self.pin_roots || desired.pin_roots)
                && self.network.bounds(&desired.network));
        if keeps_denies && bounded {
            Ok(())
        } else {
            Err(HostPolicy)
        }
    }

    pub fn outside_write_rules<'a>(&self, rules: &'a [Rule], root_dir: &Path) -> Vec<&'a Rule> {
        rules
            .iter()
            .filter(|rule| {
                self.enabled
                    && !(canonical_path(root_dir) && path_starts_with(rule.root(), root_dir)
                        || covered(&self.read_write, rule.root()))
            })
            .collect()
    }

    /// Restrict child access. Rejected write requests grant no access.
    pub fn restrict(&self, grants: Grants, root_dir: &Path) -> Self {
        let mut narrowed = self.clone();
        extend_unique(&mut narrowed.deny_read, grants.deny);
        extend_unique(&mut narrowed.deny_write, grants.read_only);
        if !grants.write.is_empty() {
            let outside = self.outside_write_rules(&grants.write, root_dir);
            let accepted: Vec<_> = grants
                .write
                .iter()
                .filter(|r| !outside.contains(r))
                .cloned()
                .collect();
            extend_unique(&mut narrowed.read_only, self.read_write.iter().cloned());
            narrowed.read_write.clear();
            extend_unique(
                &mut narrowed.read_write,
                accepted.iter().map(|r| r.root().to_owned()),
            );
            narrowed.write_rules = Some(accepted);
        }
        narrowed
    }

    /// This decision precedes the live extension gate. `held` includes inode aliases.
    pub fn file_refusal<'a>(
        &'a self,
        scope: Scope<'_>,
        target: &Path,
        access: Access,
        held: bool,
    ) -> Option<Refusal<'a>> {
        let scratch = scope
            .scratch
            .is_some_and(|p| canonical_path(p) && path_starts_with(target, p));
        let root_dir = canonical_path(scope.root) && path_starts_with(target, scope.root);
        if !canonical_path(target)
            || (self.enabled
                && !(scratch
                    || root_dir
                    || covered(&self.read_write, target)
                    || (access == Access::Read
                        && (covered(&self.read_only, target) || covered(&self.projects, target)))))
        {
            return Some(Refusal::OutsideRoots);
        }
        if held {
            return Some(Refusal::Held);
        }
        if let Some(rule) = self.deny_read.iter().find(|r| r.covers(target)) {
            return Some(Refusal::DenyRead(rule));
        }
        if access == Access::Write {
            if let Some(rule) = self.deny_write.iter().find(|r| r.covers(target)) {
                return Some(Refusal::DenyWrite(rule));
            }
            if !scratch
                && self
                    .write_rules
                    .as_ref()
                    .is_some_and(|rules| !rules.iter().any(|r| r.covers(target)))
            {
                return Some(Refusal::WriteGrant);
            }
        }
        None
    }

    /// Hide default search roots without removing explicit file access.
    pub fn default_search(&self, path: &Path) -> bool {
        canonical_path(path)
            && (self.enabled || path.parent().is_some())
            && !covered(&self.no_search, path)
    }

    /// Plan a kernel jail from the current roots. `None` means disabled by policy.
    pub fn profile(
        &self,
        live_roots: &[PathBuf],
        scratch: Option<&Path>,
        egress: Egress,
    ) -> Option<Profile> {
        if !self.enabled {
            return None;
        }
        let mut read_write = Vec::new();
        let mut read_only = self.read_only.clone();
        if self.write_rules.is_some() {
            extend_unique(&mut read_only, live_roots.iter().cloned());
        } else {
            extend_unique(&mut read_write, live_roots.iter().cloned());
        }
        extend_unique(&mut read_write, self.read_write.iter().cloned());
        extend_unique(&mut read_write, scratch.map(Path::to_owned));
        extend_unique(&mut read_only, self.process_read.iter().cloned());
        let mut deny_write = self.deny_write.clone();
        extend_unique(&mut deny_write, self.deny_read.iter().cloned());
        Some(Profile {
            read_write,
            read_only,
            deny_read: self.deny_read.clone(),
            deny_write,
            deny_exec: self.deny_exec.clone(),
            egress,
            unix_connect: Vec::new(),
            unix_socket_dirs: Vec::new(),
            inbound: self.network.inbound.clone(),
            keychain: self.keychain,
            pin_roots: self.pin_roots,
            exec_root: None,
            exec_files: Vec::new(),
            landlock_shell: false,
            explicit_env: false,
            start_new_session: false,
            program: false,
            display: false,
            launch_ops: Vec::new(),
            pass_fds: Vec::new(),
        })
    }
}

#[derive(Clone, Debug, Default)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag selects one independent jail rule set"
)]
pub struct Profile {
    pub read_write: Vec<PathBuf>,
    pub read_only: Vec<PathBuf>,
    pub deny_read: Vec<Rule>,
    pub deny_write: Vec<Rule>,
    pub deny_exec: Vec<Rule>,
    pub unix_connect: Vec<PathBuf>,
    pub unix_socket_dirs: Vec<PathBuf>,
    /// A worker runtime root. Keep shared temporary files and host tools out of the jail.
    pub exec_root: Option<PathBuf>,
    /// Checked host executables for the worker. Use exact canonical file paths.
    pub exec_files: Vec<PathBuf>,
    pub egress: Egress,
    pub inbound: Vec<u16>,
    pub keychain: bool,
    /// Keep each writable root directory in place: a process inside cannot
    /// delete, rename or replace it. Only macOS enforces this.
    pub pin_roots: bool,
    /// Use the interactive work profile in the namespace-free Linux jail.
    pub landlock_shell: bool,
    /// Filter the supplied environment without adding launch defaults.
    pub explicit_env: bool,
    /// Make the payload a session leader inside its PID namespace.
    pub start_new_session: bool,
    /// Run an approved host program: shared memory, Mach or Unix sockets, own sessions.
    pub program: bool,
    /// Let a host program open windows. Only meaningful with `program`.
    pub display: bool,
    /// Steps the jail applies in the child before exec, in order. Windows refuses them.
    pub launch_ops: Vec<LaunchOp>,
    /// Host descriptors the child inherits. The caller keeps each source open
    /// until the spawn returns. Windows refuses them.
    pub pass_fds: Vec<PassFd>,
}

/// One step the jail applies in the child before exec.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LaunchOp {
    /// Start a new process group instead of a new session. Not with a terminal.
    SetPgid,
    /// File mode creation mask, at most `0o777`.
    Umask(u32),
    /// Native resource number with soft and hard limits; soft is at most hard.
    SetRlimit { resource: i32, soft: u64, hard: u64 },
    /// Restore the default action of a native signal number.
    ResetSignal(i32),
    /// Raise niceness by 1 to 19.
    Nice(i32),
}

/// Inherit host descriptor `source` as descriptor `target` (3 or more) in the child.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PassFd {
    pub source: i32,
    pub target: i32,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct WorkerPaths {
    pub run_directory: PathBuf,
    pub boot_read_paths: Vec<PathBuf>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct WorkerPolicyRefused;

impl fmt::Display for WorkerPolicyRefused {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("Runtime worker manifest exceeds host authority")
    }
}
impl std::error::Error for WorkerPolicyRefused {}

impl Profile {
    /// Build a restricted profile without inheriting session grants.
    /// The host must resolve these paths and verify the runtime tree and private run directory.
    /// This describes policy; the launcher must enforce it without an unconfined fallback.
    pub fn for_isolated_worker(
        manifest: &WorkerPaths,
        host: &WorkerPaths,
        runtime_root: &Path,
    ) -> Result<Self, WorkerPolicyRefused> {
        let scratch = &host.run_directory;
        if !canonical_path(runtime_root)
            || runtime_root.parent().is_none()
            || scratch.parent().is_none()
            || path_starts_with(scratch, runtime_root)
            || path_starts_with(runtime_root, scratch)
            || host
                .boot_read_paths
                .iter()
                .any(|path| !path_starts_with(path, runtime_root))
        {
            return Err(WorkerPolicyRefused);
        }
        Self {
            exec_root: Some(runtime_root.to_owned()),
            ..Self::default()
        }
        .for_worker(manifest, host, None)
    }

    pub fn for_worker(
        mut self,
        manifest: &WorkerPaths,
        host: &WorkerPaths,
        ca: Option<&Path>,
    ) -> Result<Self, WorkerPolicyRefused> {
        if manifest.run_directory != host.run_directory
            || !canonical_path(&host.run_directory)
            || host.boot_read_paths.iter().any(|p| !canonical_path(p))
            || !subset(&manifest.boot_read_paths, &host.boot_read_paths)
            || ca.is_some_and(|p| !canonical_path(p))
        {
            return Err(WorkerPolicyRefused);
        }
        extend_unique(&mut self.read_write, [host.run_directory.clone()]);
        extend_unique(
            &mut self.read_only,
            manifest
                .boot_read_paths
                .iter()
                .cloned()
                .chain(ca.map(Path::to_owned)),
        );
        Ok(self)
    }
}

/// Check a grant after the host resolves its declared and protected paths.
pub fn extension_grant_permitted(resolved: &Path, home: &Path, vis_home: &Path) -> bool {
    canonical_path(resolved)
        && canonical_path(home)
        && canonical_path(vis_home)
        && resolved.parent().is_some()
        && !path_starts_with(home, resolved)
        && !path_starts_with(vis_home, resolved)
}
