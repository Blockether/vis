//! The session as code in a block sees it: `session_context` of `runtime-session.json`.
//!
//! The engine fills a [`Context`] before each block. A fact that nobody knows is left out, and so
//! is a part without a fact.

use super::is_id;
use crate::{
    agents::AgentStatus,
    context::{
        AccessChangesRequire, AppNoteKind, OmittedImages, ProjectKind, Shell, VersionControlKind,
    },
    ids::{SessionId, TurnId},
    open::Object,
    sessions::{GoalStatus, SessionRole},
    vocab::vocabulary,
};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

vocabulary! {
    /// The root where the session works.
    HomeRoot {
        Project => "project",
    }
    /// Where a root comes from.
    RootSource {
        BuiltIn => "built-in",
        Declared => "declared",
        Session => "session",
        Project => "project",
    }
    /// What the tools can do in a root.
    RootMode {
        ReadOnly => "read-only",
        ReadWrite => "read-write",
    }
}

/// The whole view of a block. The field order is the order on the wire.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct Context {
    pub session: Identity,
    /// The roots by their ID.
    pub filesystem: BTreeMap<String, Root>,
    pub access: Access,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub scope: Option<Position>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub agent: Option<Agent>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub environment: Option<Environment>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub project: Option<Project>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub goal: Option<Goal>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub budget: Option<Budget>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub council: Option<Council>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub omitted_images: Option<OmittedImages>,
    /// The notes of the apps by their ID.
    pub apps: BTreeMap<String, App>,
    /// The live shells by their ID.
    pub shells: BTreeMap<String, Shell>,
    /// What each extension tells, by its ID.
    pub extensions: BTreeMap<String, Object>,
}

/// Who the session is.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct Identity {
    pub id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub runtime: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub root: Option<HomeRoot>,
}

/// The place of a block.
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
pub struct Position {
    pub turn: u64,
    pub iter: u64,
    pub form: u64,
}

/// A folder that has a name.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Root {
    pub path: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub source: RootSource,
}

/// The worker policy, and the grant of each root.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Access {
    pub jailed: bool,
    #[serde(default, skip_serializing_if = "Deny::is_empty")]
    pub deny: Deny,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub network: Option<Network>,
    pub filesystem: BTreeMap<String, RootMode>,
    pub changes_require: AccessChangesRequire,
}

impl Default for Access {
    fn default() -> Self {
        Self {
            jailed: false,
            deny: Deny::default(),
            network: None,
            filesystem: BTreeMap::new(),
            changes_require: AccessChangesRequire::Reload,
        }
    }
}

/// The path rules that close a file or a program.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct Deny {
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub read: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub write: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub exec: Vec<String>,
}

impl Deny {
    const fn is_empty(&self) -> bool {
        self.read.is_empty() && self.write.is_empty() && self.exec.is_empty()
    }
}

/// What code in a block can reach.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Network {
    pub allowed_domains: Vec<String>,
    pub denied_domains: Vec<String>,
    pub exclude_domains: Vec<String>,
    pub allow_private: bool,
    pub inbound_ports: Vec<u16>,
    pub rules: Vec<NetworkRule>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct NetworkRule {
    pub host: String,
    pub methods: Vec<String>,
    pub ports: Vec<u16>,
    pub allow: Vec<AllowedCall>,
}

/// A request that a rule allows. Without a path it allows each path.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct AllowedCall {
    pub method: String,
    pub path: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Agent {
    pub role: SessionRole,
    pub interactive: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub parent_id: Option<SessionId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub leader_id: Option<SessionId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub team_id: Option<TurnId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub iterations_used: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<AgentStatus>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct Environment {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub os: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub shell: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub clock: Option<String>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct Project {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub kind: Option<ProjectKind>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub language: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub vc: Option<VersionControlKind>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct Goal {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<GoalStatus>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub objective: Option<String>,
}

/// How full the context is, in tokens.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct Budget {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub input: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub limit: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub compress_at: Option<u64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Council {
    pub space_ids: Vec<String>,
    /// The replies that the session owes.
    pub pending: Vec<DueReply>,
}

/// A Council request that waits for the session, and the step that must answer it.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct DueReply {
    pub entry_id: u64,
    pub thread_id: u64,
    pub author_session_id: String,
    pub due_iteration: u64,
}

/// The note of an app or a page.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct App {
    pub kind: AppNoteKind,
    pub title: Option<String>,
    pub agent_note: String,
}

impl Context {
    /// Whether a block can get this context. Each name means something in this view.
    #[must_use]
    pub fn is_valid(&self) -> bool {
        let is_available = |id: &str| {
            let root = self.filesystem.get(id);
            root.is_some_and(|root| root.source != RootSource::BuiltIn)
        };
        let mut paths = BTreeSet::new();
        self.session.is_valid()
            && self
                .session
                .root
                .is_none_or(|root| is_available(root.wire()))
            && self.filesystem.iter().all(|(id, root)| {
                is_filled(id)
                    && is_absolute(&root.path)
                    && path_key(&root.path).is_some_and(|key| paths.insert(key))
            })
            && self.access.filesystem.keys().all(|id| is_available(id))
            && self.shells.keys().all(|id| is_shell_id(id))
            && self
                .apps
                .keys()
                .chain(self.extensions.keys())
                .all(|id| is_filled(id))
            && self.scope.is_none_or(|scope| scope.form != 0)
            && self.council.as_ref().is_none_or(Council::is_valid)
    }
}

impl Identity {
    fn is_valid(&self) -> bool {
        is_filled(&self.id) && self.runtime.as_deref().is_none_or(is_filled)
    }
}

impl Council {
    fn is_valid(&self) -> bool {
        let mut pending = self.pending.iter();
        pending.all(|reply| is_id(reply.entry_id) && is_id(reply.thread_id))
    }
}

fn is_filled(text: &str) -> bool {
    !text.trim().is_empty()
}

/// `p` and a number from one.
fn is_shell_id(name: &str) -> bool {
    matches!(name.as_bytes(), [b'p', b'1'..=b'9', rest @ ..] if rest.iter().all(u8::is_ascii_digit))
}

fn is_absolute(path: &str) -> bool {
    path.starts_with('/')
        || path.starts_with(r"\\")
        || matches!(path.as_bytes(), [drive, b':', b'/' | b'\\', ..] if drive.is_ascii_alphabetic())
}

/// Two paths of one folder have the same key. It compares the texts alone on every host, also the
/// verbatim names of Windows.
fn path_key(path: &str) -> Option<String> {
    if path.contains('\0') {
        return None;
    }
    if path.starts_with('/') && !path.starts_with("//") {
        let parts = path.split('/').filter(|part| !matches!(*part, "" | "."));
        let mut key = String::with_capacity(path.len());
        for part in parts {
            if part == ".." {
                return None;
            }
            key.push('/');
            key.push_str(part);
        }
        return Some(key);
    }
    let normalized = path.replace('\\', "/").to_lowercase();
    let (tail, unc) = [("//?/unc/", true), ("//?/", false), ("//", true)]
        .into_iter()
        .find_map(|(prefix, unc)| normalized.strip_prefix(prefix).map(|tail| (tail, unc)))
        .unwrap_or((normalized.as_str(), false));
    let (mut key, tail) = if unc {
        (String::from("/"), tail)
    } else {
        if !matches!(tail.as_bytes(), [drive, b':', b'/', ..] if drive.is_ascii_alphabetic()) {
            return None;
        }
        (tail.get(..2)?.to_owned(), tail.get(3..)?)
    };
    let mut count = 0_usize;
    for part in tail.split('/') {
        if unc && count < 2 && matches!(part, "" | ".") {
            return None;
        }
        if matches!(part, "" | ".") {
            continue;
        }
        if part.ends_with(['.', ' ']) || part.contains([':', '?', '*', '"', '<', '>', '|']) {
            return None;
        }
        key.push('/');
        key.push_str(part);
        count = count.saturating_add(1);
    }
    (!unc || count >= 2).then_some(key)
}

#[test]
fn windows_path_keys_preserve_unicode_after_the_drive() {
    assert_eq!(path_key(r"C:\猫").as_deref(), Some("c:/猫"));
    assert_eq!(path_key(r"\\?\C:\猫"), path_key(r"C:\猫"));
    assert_eq!(path_key(r"\\?\UNC\Host\Share"), path_key(r"\\Host\Share"));
    assert_eq!(path_key(r"猫:\file"), None);
}
