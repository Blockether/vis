//! The session as code in a block sees it: `session_context` of `runtime-session.json`.
//!
//! The engine makes this value. These types only check it, so they borrow their texts.
#![expect(dead_code, reason = "the reader checks the shape of each field")]

use super::is_id;
use crate::strict;
use core::fmt;
use serde::{
    Deserialize, Deserializer,
    de::{Error, IgnoredAny, MapAccess, Visitor},
};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

type Names<'a, T> = BTreeMap<&'a str, T>;
type Texts<'a> = Vec<&'a str>;

#[derive(Deserialize)]
struct Context<'a> {
    cwd: Option<&'a str>,
    #[serde(borrow)]
    session: Option<Identity<'a>>,
    scope: Option<Scope>,
    #[serde(borrow)]
    filesystem: Option<Names<'a, Root<'a>>>,
    #[serde(borrow)]
    access: Option<Access<'a>>,
    #[serde(borrow)]
    agent: Option<Agent<'a>>,
    #[serde(borrow)]
    environment: Option<Environment<'a>>,
    #[serde(borrow)]
    project: Option<Project<'a>>,
    #[serde(borrow)]
    goal: Option<Goal<'a>>,
    budget: Option<Budget>,
    #[serde(borrow)]
    council: Option<Council<'a>>,
    #[serde(borrow)]
    shells: Option<Shells<'a>>,
    #[serde(borrow)]
    apps: Option<Names<'a, AnyObject>>,
    #[serde(borrow)]
    extensions: Option<Names<'a, AnyObject>>,
    symbols: Option<AnyObject>,
    #[serde(borrow)]
    omitted_images: Option<OmittedImages<'a>>,
}

#[derive(Deserialize)]
struct Identity<'a> {
    id: &'a str,
    runtime: Option<&'a str>,
    root: Option<&'a str>,
}

#[derive(Deserialize)]
struct Scope {
    turn: Option<u64>,
    iter: Option<u64>,
    form: Option<u64>,
}

#[derive(Deserialize)]
struct Root<'a> {
    path: &'a str,
    description: Option<&'a str>,
    source: Option<RootSource>,
}

#[derive(Deserialize, Eq, PartialEq)]
#[serde(rename_all = "kebab-case")]
enum RootSource {
    BuiltIn,
    Declared,
    Session,
    Project,
}

#[derive(Deserialize)]
struct Access<'a> {
    jailed: Option<bool>,
    changes_require: Option<ChangesRequire>,
    #[serde(borrow)]
    deny: Option<Deny<'a>>,
    #[serde(borrow)]
    network: Option<Network<'a>>,
    #[serde(borrow)]
    filesystem: Names<'a, Grant>,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum ChangesRequire {
    Reload,
}

#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
enum Grant {
    ReadOnly,
    ReadWrite,
}

#[derive(Deserialize)]
struct Deny<'a> {
    #[serde(borrow)]
    read: Option<Texts<'a>>,
    #[serde(borrow)]
    write: Option<Texts<'a>>,
    #[serde(borrow)]
    exec: Option<Texts<'a>>,
}

#[derive(Deserialize)]
struct Network<'a> {
    #[serde(borrow)]
    allowed_domains: Option<Texts<'a>>,
    #[serde(borrow)]
    denied_domains: Option<Texts<'a>>,
    #[serde(borrow)]
    exclude_domains: Option<Texts<'a>>,
    allow_private: Option<bool>,
    inbound_ports: Option<Vec<u16>>,
    #[serde(borrow)]
    rules: Option<Vec<NetworkRule<'a>>>,
}

#[derive(Deserialize)]
struct NetworkRule<'a> {
    host: &'a str,
    #[serde(borrow)]
    methods: Option<Texts<'a>>,
    ports: Option<Vec<u16>>,
    #[serde(borrow)]
    allow: Option<Vec<AllowedCall<'a>>>,
}

#[derive(Deserialize)]
struct AllowedCall<'a> {
    method: &'a str,
    path: Option<TextOrNull>,
}

#[derive(Deserialize)]
struct Agent<'a> {
    role: Option<&'a str>,
    interactive: Option<bool>,
    parent_id: Option<&'a str>,
    leader_id: Option<&'a str>,
    team_id: Option<&'a str>,
    iterations_used: Option<u64>,
    status: Option<&'a str>,
}

#[derive(Deserialize)]
struct Environment<'a> {
    os: Option<&'a str>,
    shell: Option<&'a str>,
    clock: Option<&'a str>,
}

#[derive(Deserialize)]
struct Project<'a> {
    kind: Option<&'a str>,
    language: Option<&'a str>,
    vc: Option<&'a str>,
}

#[derive(Deserialize)]
struct Goal<'a> {
    status: Option<&'a str>,
    objective: Option<&'a str>,
}

#[derive(Deserialize)]
struct Budget {
    input: Option<u64>,
    limit: Option<u64>,
    compress_at: Option<u64>,
}

#[derive(Deserialize)]
struct Council<'a> {
    #[serde(borrow)]
    space_ids: Option<Texts<'a>>,
    #[serde(borrow)]
    pending: Option<Vec<DueReply<'a>>>,
}

#[derive(Deserialize)]
struct DueReply<'a> {
    entry_id: Option<u64>,
    thread_id: Option<u64>,
    author_session_id: Option<&'a str>,
    due_iteration: Option<u64>,
}

/// The live shells by their ID, and the others.
#[derive(Default)]
struct Shells<'a> {
    live: BTreeSet<&'a str>,
    more: Option<Overflow<'a>>,
}

#[derive(Deserialize)]
struct Shell<'a> {
    command: Option<&'a str>,
    shell: Option<&'a str>,
    started_at: Option<u64>,
    uptime_ms: Option<u64>,
    idle_ms: Option<u64>,
    new_bytes: Option<u64>,
    is_tty: Option<bool>,
}

/// The shells that the context only names.
#[derive(Deserialize)]
struct Overflow<'a> {
    count: usize,
    #[serde(borrow)]
    items: Vec<NamedShell<'a>>,
}

#[derive(Deserialize)]
struct NamedShell<'a> {
    id: &'a str,
}

#[derive(Deserialize)]
struct OmittedImages<'a> {
    meaning: Option<&'a str>,
    recover: Option<&'a str>,
    #[serde(borrow)]
    items: Option<Vec<OmittedImage<'a>>>,
}

#[derive(Deserialize)]
struct OmittedImage<'a> {
    id: Option<&'a str>,
    filename: Option<TextOrNull>,
    scope: Option<&'a str>,
    reason: Option<&'a str>,
}

/// An object whose keys the contract does not know.
struct AnyObject;

/// A field that can say that there is no text.
struct TextOrNull;

/// Whether a block can get this context. The names in it agree with each other.
pub(super) fn is_valid(context: &Value) -> bool {
    let Value::Object(fields) = context else {
        return false;
    };
    // A path alone replaces the whole view.
    let is_alone = |cwd: &str| fields.len() == 1 && is_filled(cwd) && !cwd.contains('\0');
    strict::read(context)
        .is_ok_and(|context: Context<'_>| context.cwd.map_or_else(|| context.agrees(), is_alone))
}

fn is_filled(text: &str) -> bool {
    !text.trim().is_empty()
}

impl Context<'_> {
    /// Each name means something in this view.
    fn agrees(&self) -> bool {
        let Self {
            session: Some(session),
            filesystem: Some(roots),
            access: Some(access),
            shells: Some(shells),
            apps: Some(apps),
            extensions: Some(extensions),
            ..
        } = self
        else {
            return false;
        };
        let is_available = |id: &str| {
            roots
                .get(id)
                .is_some_and(|root| root.source != Some(RootSource::BuiltIn))
        };
        let mut paths = BTreeSet::new();
        session.is_valid()
            && session.root.is_none_or(is_available)
            && roots.iter().all(|(id, root)| {
                is_filled(id)
                    && is_absolute(root.path)
                    && path_key(root.path).is_some_and(|key| paths.insert(key))
            })
            && access.filesystem.keys().all(|id| is_available(id))
            && shells.agrees()
            && apps.keys().chain(extensions.keys()).all(|id| is_filled(id))
            && self
                .scope
                .as_ref()
                .is_none_or(|scope| scope.form != Some(0))
            && self.council.as_ref().is_none_or(Council::is_valid)
    }
}

impl Identity<'_> {
    fn is_valid(&self) -> bool {
        is_filled(self.id)
            && self.runtime.is_none_or(is_filled)
            && self.root.is_none_or(|root| root == "project")
    }
}

impl Council<'_> {
    fn is_valid(&self) -> bool {
        let mut pending = self.pending.iter().flatten();
        pending.all(|reply| reply.entry_id.is_none_or(is_id) && reply.thread_id.is_none_or(is_id))
    }
}

impl Shells<'_> {
    fn agrees(&self) -> bool {
        let Some(more) = &self.more else {
            return true;
        };
        let mut seen = BTreeSet::new();
        more.count == more.items.len()
            && more.items.iter().all(|shell| {
                is_shell_id(shell.id) && !self.live.contains(shell.id) && seen.insert(shell.id)
            })
    }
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

struct ReadShells;

impl<'de> Visitor<'de> for ReadShells {
    type Value = Shells<'de>;

    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("shells by their ID")
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
        let mut shells = Shells::default();
        while let Some(id) = map.next_key::<&str>()? {
            if id == "_more" {
                shells.more = Some(map.next_value()?);
            } else if is_shell_id(id) {
                map.next_value::<Shell<'_>>()?;
                shells.live.insert(id);
            } else {
                return Err(A::Error::custom("not the ID of a shell"));
            }
        }
        Ok(shells)
    }
}

impl<'de: 'a, 'a> Deserialize<'de> for Shells<'a> {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        from.deserialize_map(ReadShells)
    }
}

struct ReadObject;

impl<'de> Visitor<'de> for ReadObject {
    type Value = AnyObject;

    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("an object")
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
        while map.next_entry::<IgnoredAny, IgnoredAny>()?.is_some() {}
        Ok(AnyObject)
    }
}

impl<'de> Deserialize<'de> for AnyObject {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        from.deserialize_map(ReadObject)
    }
}

impl<'de> Deserialize<'de> for TextOrNull {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        struct Read;
        impl Visitor<'_> for Read {
            type Value = TextOrNull;

            fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
                out.write_str("a text or null")
            }

            fn visit_unit<E: Error>(self) -> Result<TextOrNull, E> {
                Ok(TextOrNull)
            }

            fn visit_str<E: Error>(self, _: &str) -> Result<TextOrNull, E> {
                Ok(TextOrNull)
            }
        }
        from.deserialize_any(Read)
    }
}

#[test]
fn windows_path_keys_preserve_unicode_after_the_drive() {
    assert_eq!(path_key(r"C:\猫").as_deref(), Some("c:/猫"));
    assert_eq!(path_key(r"\\?\C:\猫"), path_key(r"C:\猫"));
    assert_eq!(path_key(r"\\?\UNC\Host\Share"), path_key(r"\\Host\Share"));
    assert_eq!(path_key(r"猫:\file"), None);
}
