//! Compile and validate the session tool catalog.

use super::bindings;
use crate::host::callbacks::Bindings;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;
use vis_codec::wire::json_len;
use vis_contract::{
    open::Object,
    runtime::{SessionTool, ToolBinding},
    services::Arguments,
    session_peer::Limits,
};
use vis_gateway_core::ApiError;

/// The same immutable snapshot supplies the peer's stubs and validates invokes.
#[derive(Debug)]
pub(in crate::host) struct Catalog(BTreeMap<String, SessionTool>);

/// Bytes of a configure frame that stay free for the session context.
const CONTEXT_ROOM: usize = 64 << 10;

/// The bytes that the other declarations leave for MCP tools in one configure frame.
pub(in crate::host) fn mcp_room(others: Vec<ToolBinding>) -> usize {
    let used = Catalog::new(others).map_or(0, |catalog| json_len(&catalog.tools()));
    Limits::MAX
        .configure_bytes
        .saturating_sub(CONTEXT_ROOM)
        .saturating_sub(used)
}

/// Keep only the most recent catalog. A new activation always binds fresh callbacks.
#[derive(Default)]
pub(in crate::host) struct CatalogCache(Option<(Inputs, Arc<Catalog>)>);

struct Inputs {
    declarations: Arc<Declarations>,
    shell: bool,
    subagents: bool,
}

/// Only immutable tool data crosses activations. A weak reference identifies
/// the installed exports without keeping retired workers alive.
#[derive(Default)]
pub(in crate::host) struct Declarations {
    rows: Vec<ToolBinding>,
    exports: std::sync::Weak<crate::host::extensions::Installed>,
    features: [bool; 5],
}

impl Declarations {
    pub(in crate::host) fn capture(bindings: &Bindings, prior: Option<&Arc<Self>>) -> Arc<Self> {
        let features = [
            bindings.council,
            bindings.subagents,
            bindings.goal,
            bindings.history,
            bindings.fold.is_some(),
        ];
        let exports = bindings.fixed_exports().map(Arc::downgrade);
        if let (Some(saved), Some(current)) = (prior, &exports)
            && current.ptr_eq(&saved.exports)
            && features == saved.features
        {
            return Arc::clone(saved);
        }
        let rows = bindings.declarations();
        Arc::new(Self {
            rows,
            exports: exports.unwrap_or_default(),
            features,
        })
    }

    pub(super) fn same_rows(self: &Arc<Self>, other: &Arc<Self>) -> bool {
        Arc::ptr_eq(self, other) || self.rows == other.rows
    }
}

impl CatalogCache {
    pub(in crate::host) fn resolve(
        &mut self,
        bindings: &Bindings,
        declarations: Arc<Declarations>,
        shell: bool,
    ) -> Result<Arc<Catalog>, ApiError> {
        let inputs = Inputs {
            declarations,
            shell,
            subagents: bindings.subagents,
        };
        if let Some((saved, catalog)) = &mut self.0
            && saved.shell == shell
            && saved.subagents == inputs.subagents
            && (Arc::ptr_eq(&saved.declarations, &inputs.declarations)
                || saved.declarations.rows == inputs.declarations.rows)
        {
            saved.declarations = inputs.declarations;
            return Ok(Arc::clone(catalog));
        }
        let rows = bindings::with_session_services(inputs.declarations.rows.clone(), shell);
        let catalog = Arc::new(Catalog::new(
            rows.into_iter()
                .chain(bindings::session_services(inputs.subagents)),
        )?);
        self.0 = Some((inputs, Arc::clone(&catalog)));
        Ok(catalog)
    }
}

impl Catalog {
    pub(in crate::host) fn new(
        rows: impl IntoIterator<Item = ToolBinding>,
    ) -> Result<Self, ApiError> {
        let mut tools = BTreeMap::new();
        let mut paths = BTreeSet::new();
        for row in rows {
            let tool = tool(row)?;
            let normalized: Vec<_> = tool
                .path
                .iter()
                .map(|name| name.replace('-', "_"))
                .collect();
            if normalized
                .first()
                .is_some_and(|name| matches!(name.as_str(), "gather" | "ctx"))
                || !paths.insert(normalized)
                || tools.insert(tool.id.clone(), tool).is_some()
            {
                return Err(invalid_catalog());
            }
        }
        let mut sorted = paths.iter().peekable();
        while let Some(path) = sorted.next() {
            if sorted.peek().is_some_and(|next| next.starts_with(path)) {
                return Err(invalid_catalog());
            }
        }
        Ok(Self(tools))
    }

    pub(in crate::host) fn tools(&self) -> Vec<SessionTool> {
        self.0.values().cloned().collect()
    }

    /// SDK calls have no guest namespace. Describe only this admitted catalog.
    pub(in crate::host) fn discovery(&self) -> Result<serde_json::Value, ApiError> {
        #[derive(serde::Serialize)]
        struct Discovery<'a> {
            names: Vec<&'a str>,
            docs: BTreeMap<&'a str, &'a str>,
        }
        let docs: BTreeMap<_, _> = self
            .0
            .values()
            .map(|tool| (tool.id.as_str(), tool.doc.as_deref().unwrap_or_default()))
            .collect();
        let data = Discovery {
            names: docs.keys().copied().collect(),
            docs,
        };
        serde_json::to_value(data)
            .map_err(|_| ApiError::new(500, "internal-error", "Cannot describe the catalog."))
    }

    /// The tools of extensions, MCP servers and the Council. The guide of the runtime has
    /// the built-in ones.
    pub(in crate::host) fn documented(&self) -> impl Iterator<Item = (&str, &str)> {
        self.0
            .values()
            .filter(|tool| !tool.is_built_in)
            .map(|tool| (tool.id.as_str(), tool.doc.as_deref().unwrap_or_default()))
    }

    /// The arguments of a call by their names, however the runtime gave them.
    pub(in crate::host) fn admit(&self, id: &str, args: Arguments) -> Result<Object, ApiError> {
        let tool = self.0.get(id).ok_or_else(|| {
            ApiError::new(
                403,
                "permission-denied",
                "The tool is not configured in this session.",
            )
        })?;
        args.bind(&tool.params).map_err(|faults| {
            let message = format!("Invalid tool arguments for {id}: {faults}");
            ApiError::new(400, "invalid-arguments", message)
        })
    }
}

/// The declaration that the peer gets.
fn tool(row: ToolBinding) -> Result<SessionTool, ApiError> {
    let path: Vec<_> = row.tool.split(['.', '/']).map(str::to_owned).collect();
    if row.tool.len() > 128 || !path.iter().all(|part| valid_name(part)) {
        return Err(invalid_catalog());
    }
    let mut seen = BTreeSet::new();
    let mut names = row.parameters.iter().map(|param| param.name.as_str());
    if !names.all(|name| valid_name(name) && seen.insert(name)) {
        return Err(invalid_catalog());
    }
    let mut doc = row.summary;
    doc.truncate(doc.floor_char_boundary(65_536));
    Ok(SessionTool {
        id: row.tool,
        path,
        params: row.parameters,
        is_built_in: row.is_built_in,
        doc: Some(doc),
    })
}

fn valid_name(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= 128
        && name.bytes().enumerate().all(|(i, b)| {
            b.is_ascii_alphabetic() || b == b'_' || (i > 0 && (b.is_ascii_digit() || b == b'-'))
        })
}

fn invalid_catalog() -> ApiError {
    ApiError::new(
        409,
        "invalid-catalog",
        "The session tool declarations have invalid or colliding names.",
    )
}

#[cfg(test)]
mod tests;
