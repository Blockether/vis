//! Provider-side export policy, not a wire format or an invocation grant.
//! Use current host records only. Caller grants are a separate gate.

pub mod arguments;
pub mod typed;

use super::packages::Key;
use serde_json::Map;
use serde_json::Value;
use std::{collections::BTreeSet, num::NonZeroU64};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Provider<'a> {
    pub gateway: &'a str,
    pub owner: &'a str,
    pub package: &'a Key,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Manifest<'a> {
    pub provider: Provider<'a>,
    pub version: &'a str,
    /// SHA-256 of the reviewed manifest, not the installed tree.
    pub sha256: [u8; 32],
    pub requested_host_permissions: &'a BTreeSet<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Limits {
    pub input_bytes: NonZeroU64,
    pub output_bytes: NonZeroU64,
    pub timeout_ms: NonZeroU64,
    pub calls: NonZeroU64,
    pub concurrent_calls: NonZeroU64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Effects {
    Pure,
    ReadOnly,
    MayWrite,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Execution {
    /// No model turn, REPL or general execution endpoint.
    Direct,
    Indirect,
}

/// One exact operation. Claims never imply one another or authorize retries.
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct Descriptor<'a> {
    /// Stable within the provider, independent of tool names and revisions.
    pub export_id: &'a str,
    pub manifest: Manifest<'a>,
    pub operation: &'a str,
    pub arguments: &'a arguments::Fields,
    pub input_schema: &'a Map<String, Value>,
    pub output_schema: &'a Map<String, Value>,
    pub limits: Limits,
    pub effects: Effects,
    pub execution: Execution,
    pub deterministic: bool,
    pub idempotent: bool,
}

#[derive(Debug)]
pub struct Installation<'a> {
    pub reviewed: Manifest<'a>,
    pub approved_host_permissions: &'a BTreeSet<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Boundary {
    SameUserLocal,
    OtherUserLocal,
    Federated,
}

/// Explicit right to delegate just this operation across just this boundary.
/// No host permission is passed on to the caller.
#[derive(Debug)]
pub struct Delegation<'a> {
    pub reviewed: Descriptor<'a>,
    pub boundary: Boundary,
    pub require_jail: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Isolation {
    Jailed,
    LocalUnjailed,
}

/// Classify the resolved target, not its public name or a caller claim.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Target {
    OwnedOperation,
    ArbitraryExecution,
    ForwardedTool,
}

/// Independent provider review of the exact active tool. Absence of a review
/// (including an unknown target) denies export even for installed tools.
#[derive(Debug)]
pub struct ToolReview<'a> {
    pub reviewed: Descriptor<'a>,
    pub exportable: bool,
    pub target: Target,
    /// Complete set of reachable helpers, including indirect calls. None means
    /// unknown; an empty slice means the operation has no helpers.
    pub helpers: Option<&'a [Helper]>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Helper {
    Jailed,
    LocalUnjailed,
    ArbitraryExecution,
    ForwardedTool,
}

#[derive(Clone, Copy, Debug)]
pub struct Context {
    pub boundary: Boundary,
    pub jail_configured: bool,
    pub jail_available: bool,
}

fn exact(name: &str) -> bool {
    !name.is_empty()
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"._-".contains(&b))
}

impl std::fmt::Debug for Descriptor<'_> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.debug_struct("Descriptor")
            .field("export_id", &self.export_id)
            .finish_non_exhaustive()
    }
}

impl Descriptor<'_> {
    /// `self` is the active declaration. Derive the boundary from authenticated
    /// identities and transport; unknown identities must not reach this check.
    /// A jailed plan still requires successful confinement at launch. Never retry
    /// without it. None denies the export, including missing approval records.
    #[must_use]
    pub fn export(
        &self,
        tool: Option<&ToolReview<'_>>,
        installation: Option<&Installation<'_>>,
        delegation: Option<&Delegation<'_>>,
        context: Context,
    ) -> Option<Isolation> {
        self.check_arguments()?;
        let tool = tool?;
        if !tool.exportable || tool.target != Target::OwnedOperation || tool.reviewed != *self {
            return None;
        }
        let isolation = self.isolation(
            installation,
            delegation,
            context.boundary,
            context.jail_configured,
            context.jail_available,
        )?;
        let safe = tool.helpers?.iter().all(|helper| match helper {
            Helper::Jailed => context.jail_available,
            Helper::LocalUnjailed => isolation == Isolation::LocalUnjailed,
            Helper::ArbitraryExecution | Helper::ForwardedTool => false,
        });
        safe.then_some(isolation)
    }

    fn isolation(
        &self,
        installation: Option<&Installation<'_>>,
        delegation: Option<&Delegation<'_>>,
        boundary: Boundary,
        jail_configured: bool,
        jail_available: bool,
    ) -> Option<Isolation> {
        let installation = installation?;
        let delegation = delegation?;
        let manifest = self.manifest;
        if self.execution != Execution::Direct
            || !exact(self.export_id)
            || !exact(self.operation)
            || [
                manifest.provider.gateway,
                manifest.provider.owner,
                manifest.version,
            ]
            .iter()
            .any(|id| id.is_empty() || id.trim() != *id)
            || self.input_schema.is_empty()
            || self.output_schema.is_empty()
            || installation.reviewed != manifest
            || !manifest
                .requested_host_permissions
                .is_subset(installation.approved_host_permissions)
            || delegation.reviewed != *self
            || delegation.boundary != boundary
        {
            return None;
        }
        if boundary == Boundary::SameUserLocal && !jail_configured && !delegation.require_jail {
            return Some(Isolation::LocalUnjailed);
        }
        jail_available.then_some(Isolation::Jailed)
    }
}

#[cfg(test)]
mod tests;
