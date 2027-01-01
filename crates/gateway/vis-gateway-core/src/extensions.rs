//! Runtime-neutral extension contributions supplied by a host.

use crate::{ApiError, automation::AutomationRunner, services::ApiFuture, store::SessionFacts};
use serde_json::Value;
use std::sync::Arc;
use vis_contract::{
    event::{ExtensionsReloaded, Payload},
    extension::{Provider, ProviderSlot},
    extensions::{KeybindingResult, KeybindingRow, KeybindingRun, ReloadedScope, SlashChannel},
    sessions::SlashCommand,
};

pub mod client;
pub mod packages;
mod provider;
pub use provider::provider_handler;

#[derive(Debug)]
pub enum ReloadTarget {
    Session(String),
    Catalog(Option<String>),
    /// Learn the global catalog at start. Revoke nothing: resumed turns already hold scopes.
    Startup,
}

/// A session reload belongs only to that session's event stream.
pub async fn reload(
    g: &crate::Gateway,
    target: ReloadTarget,
) -> Result<(String, Reload), ApiError> {
    let id = g.ports().random.uuid().ok_or_else(|| {
        ApiError::new(
            503,
            "extensions-unavailable",
            "The extension runtime is not available",
        )
    })?;
    let sid = match &target {
        ReloadTarget::Session(sid) => Some(sid.clone()),
        ReloadTarget::Catalog(_) | ReloadTarget::Startup => None,
    };
    let report = g.services().extensions.reload(target).await?;
    g.services()
        .events
        .publish_view(
            sid.as_deref(),
            g.ports().clock.wall_ms(),
            Payload::ExtensionsReloaded(ExtensionsReloaded {
                reload_id: id.clone(),
            }),
            sid.is_some(),
        )
        .await?;
    Ok((id, report))
}

/// The group of a run binding that names none.
pub const RUN_GROUP: &str = "Extensions";

/// Whether a person can press this key in this group.
pub(crate) fn is_run_key(run: &KeybindingRun) -> bool {
    let group = run.group.as_deref().unwrap_or(RUN_GROUP);
    !run.extension.is_empty()
        && matches!(run.key.as_bytes(), [b'!'..=b'~'])
        && (1..=24).contains(&group.chars().count())
}

#[derive(Debug, Default)]
pub struct Reload {
    pub loaded: u64,
    pub failed: u64,
    pub scopes: Vec<ReloadedScope>,
}

impl Reload {
    /// Add a scope to the list and to both totals.
    pub fn add(&mut self, scope: ReloadedScope) {
        self.loaded = self.loaded.saturating_add(scope.loaded);
        self.failed = self.failed.saturating_add(scope.failed);
        self.scopes.push(scope);
    }
}

/// Public operations on an approved provider binding. Credential callbacks are
/// not part of this port.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ProviderCallback {
    Status,
    Limits,
    EnrichModels,
    Auth,
    AuthPrompt,
    Logout,
}

impl ProviderCallback {
    pub const fn slot(self) -> ProviderSlot {
        match self {
            Self::Status => ProviderSlot::StatusFn,
            Self::Limits => ProviderSlot::LimitsFn,
            Self::EnrichModels => ProviderSlot::EnrichModelsFn,
            Self::Auth => ProviderSlot::AuthFn,
            Self::AuthPrompt => ProviderSlot::AuthPromptFn,
            Self::Logout => ProviderSlot::LogoutFn,
        }
    }
}

/// Accept a line from the worker during its active sign-in call.
pub type AuthPrint = Arc<dyn Fn(&str) + Send + Sync>;

/// One lease of the approved registrations for an admitted session. The host
/// supplies trusted callback context, enforces revocation, and bounds calls.
pub trait ProviderBindings: Send + Sync {
    fn live(&self) -> bool {
        true
    }
    fn cached(&self, _id: &str, _callback: ProviderCallback) -> Option<Value> {
        None
    }
    fn provider(&self, id: &str) -> Option<&Provider>;

    fn call<'a>(&'a self, id: &'a str, callback: ProviderCallback) -> ApiFuture<'a, Value>;

    fn authorize<'a>(&'a self, id: &'a str, _print: AuthPrint) -> ApiFuture<'a, Value> {
        self.call(id, ProviderCallback::Auth)
    }
}

/// A resolved callback, not polled until the turn is admitted.
pub type CommandCall = ApiFuture<'static, Value>;

/// The host controls package trust, loading and code execution. A catalog read
/// never evaluates a declaration. Errors must not include package credentials.
pub trait Host: Send + Sync {
    fn browser(
        &self,
        _sid: &str,
        _engine: vis_contract::extensions::BrowserEngine,
    ) -> Result<Arc<dyn client::Browser>, ApiError> {
        Err(ApiError::new(
            503,
            "browser_unavailable",
            "Background browser unavailable.",
        ))
    }

    /// Installed, model-free automation callbacks. An absent runner must not
    /// fall back to a model request.
    fn automation_runner(&self) -> Option<&dyn AutomationRunner> {
        None
    }
    fn commands<'a>(
        &'a self,
        _session: &'a SessionFacts,
        _channel: SlashChannel,
    ) -> ApiFuture<'a, Vec<SlashCommand>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn resolve_command<'a>(
        &'a self,
        _session: &'a SessionFacts,
        _name: &'a str,
        _raw: &'a str,
        _args: &'a str,
    ) -> ApiFuture<'a, Option<CommandCall>> {
        Box::pin(async { Ok(None) })
    }
    fn keybindings<'a>(&'a self, _session: &'a SessionFacts) -> ApiFuture<'a, Vec<KeybindingRow>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    fn keybinding<'a>(
        &'a self,
        _session: &'a SessionFacts,
        _binding: &'a KeybindingRun,
    ) -> ApiFuture<'a, Option<KeybindingResult>> {
        Box::pin(async { Ok(None) })
    }
    fn reload(&self, _target: ReloadTarget) -> ApiFuture<'_, Reload> {
        Box::pin(async {
            Err(ApiError::new(
                503,
                "extensions-unavailable",
                "The extension runtime is not available",
            ))
        })
    }
    /// The skills of the session in their order of precedence, before the
    /// switches. The first skill with a name wins.
    fn skills<'a>(
        &'a self,
        _session: &'a SessionFacts,
    ) -> ApiFuture<'a, Vec<crate::skills::Skill>> {
        Box::pin(async { Ok(Vec::new()) })
    }
    /// Existing extension and public symbol names in the session environment.
    fn names<'a>(&'a self, _session: &'a SessionFacts) -> ApiFuture<'a, Names> {
        Box::pin(async { Ok(Names::default()) })
    }
}

/// The names in a session that a new extension or tool cannot have.
#[derive(Clone, Debug, Default)]
pub struct Names {
    pub extensions: Vec<String>,
    /// The tools of Vis and the words of the session language.
    pub reserved: Vec<String>,
    pub tools: Vec<HeldTool>,
}

/// A tool name and the extension that has it.
#[derive(Clone, Debug)]
pub struct HeldTool {
    pub name: String,
    pub extension: String,
    pub holder: Holder,
}

/// Who runs the extension of a tool.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Holder {
    Gateway,
    /// The name is free again when the client leaves.
    Client,
}

impl Names {
    /// Take each name of `tools` for `extension`, or take none and say which one is not free.
    pub fn take(
        &mut self,
        extension: &str,
        tools: impl IntoIterator<Item = String>,
    ) -> Result<(), String> {
        let before = self.tools.len();
        for name in tools {
            if let Err(why) = self.check(&name) {
                self.tools.truncate(before);
                return Err(why);
            }
            self.tools.push(HeldTool {
                name,
                extension: extension.to_owned(),
                holder: Holder::Gateway,
            });
        }
        Ok(())
    }

    fn check(&self, tool: &str) -> Result<(), String> {
        let mut reserved = self.reserved.iter();
        if let Some(name) = reserved.find(|name| names_collide(name, tool)) {
            return Err(format!(
                "The tool name `{tool}` is reserved: Vis or the language of the session uses `{name}`. Rename the tool."
            ));
        }
        let mut held = self.tools.iter();
        let Some(held) = held.find(|held| names_collide(&held.name, tool)) else {
            return Ok(());
        };
        let HeldTool {
            name, extension, ..
        } = held;
        Err(match held.holder {
            Holder::Gateway => format!(
                "The tool name `{tool}` is taken: the extension `{extension}` has the tool `{name}`. Rename the tool."
            ),
            Holder::Client => format!(
                "The tool name `{tool}` is taken: the client extension `{extension}` has the tool `{name}` until its client leaves. Rename the tool, or reload the extensions after that."
            ),
        })
    }
}

/// True when the two names give one binding: a runtime can write `/`, `.` and `-` as `_`.
#[must_use]
pub fn is_same_binding(left: &str, right: &str) -> bool {
    let flat = |byte| match byte {
        b'/' | b'.' | b'-' => b'_',
        byte => byte,
    };
    left.bytes().map(flat).eq(right.bytes().map(flat))
}

/// True when a session cannot bind both tools: they give one binding, or one of them is the
/// namespace of the other.
#[must_use]
pub fn names_collide(left: &str, right: &str) -> bool {
    // The shorter path ends first: it is the namespace of the longer one.
    let mut parts = left.split(['/', '.']).zip(right.split(['/', '.']));
    is_same_binding(left, right) || parts.all(|(left, right)| is_same_binding(left, right))
}

#[derive(Debug)]
pub struct Offline;
impl Host for Offline {}
