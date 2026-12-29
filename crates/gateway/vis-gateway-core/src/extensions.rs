//! Runtime-neutral extension contributions supplied by a host.

use crate::{ApiError, automation::AutomationRunner, services::ApiFuture, store::SessionFacts};
use serde::Deserialize;
use serde_json::Value;
use std::sync::Arc;
use vis_contract::{
    event::{ExtensionsReloaded, Payload},
    extensions::{KeybindingResult, KeybindingRow, ReloadedScope},
    sessions::SlashCommand,
};

pub mod capabilities;
pub mod client;
pub mod packages;
mod provider;
pub use provider::{DeclaredPreset, ProviderDeclaration};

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

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Channel {
    Web,
    Tui,
}

/// The run binding that a person pressed.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Keybinding {
    pub extension: String,
    #[serde(default = "default_group")]
    pub group: String,
    pub key: String,
}

fn default_group() -> String {
    "Extensions".into()
}

impl Keybinding {
    pub(crate) fn is_valid(&self) -> bool {
        !self.extension.is_empty()
            && matches!(self.key.as_bytes(), [b'!'..=b'~'])
            && (1..=24).contains(&self.group.chars().count())
    }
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
    pub const fn slot(self) -> &'static str {
        match self {
            Self::Status => "status_fn",
            Self::Limits => "limits_fn",
            Self::EnrichModels => "enrich_models_fn",
            Self::Auth => "auth_fn",
            Self::AuthPrompt => "auth_prompt_fn",
            Self::Logout => "logout_fn",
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
    fn provider(&self, id: &str) -> Option<&Value>;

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
    /// Installed, model-free automation callbacks. An absent runner must not
    /// fall back to a model request.
    fn automation_runner(&self) -> Option<&dyn AutomationRunner> {
        None
    }
    fn commands<'a>(
        &'a self,
        _session: &'a SessionFacts,
        _channel: Channel,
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
        _binding: &'a Keybinding,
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
    /// Resolve result attachments in the same session, in upload ID order.
    fn attachments<'a>(
        &'a self,
        _session: &'a SessionFacts,
        ids: &'a [String],
    ) -> ApiFuture<'a, Vec<Value>> {
        Box::pin(async move {
            if ids.is_empty() {
                Ok(vec![])
            } else {
                Err(client::invalid_manifest(client::Refused::Unknown))
            }
        })
    }
}

#[derive(Debug, Default)]
pub struct Names {
    pub extensions: Vec<String>,
    pub symbols: Vec<String>,
}

#[derive(Debug)]
pub struct Offline;
impl Host for Offline {}
