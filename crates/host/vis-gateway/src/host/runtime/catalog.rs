//! Compile and validate the session tool catalog.

use super::bindings;
use crate::host::callbacks::Bindings;
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet};
use vis_core::ApiError;
use vis_guest::runtime::{Object, ToolBinding};

#[derive(Debug)]
struct Param {
    name: String,
    kind: &'static str,
    required: bool,
}

#[derive(Debug)]
struct Tool {
    id: String,
    path: Vec<String>,
    params: Vec<Param>,
    doc: String,
}

/// The same immutable snapshot supplies the peer's stubs and validates invokes.
#[derive(Debug)]
pub(in crate::host) struct Catalog(BTreeMap<String, Tool>);

impl Catalog {
    /// Freeze one admitted set for stubs, documentation and invoke checks.
    pub(in crate::host) fn for_bindings(
        bindings: &Bindings,
        shell: bool,
    ) -> Result<Self, ApiError> {
        let rows = bindings::with_session_services(bindings.session_declarations(), shell);
        Self::new(
            rows.into_iter()
                .chain(bindings::session_services(bindings.subagents)),
        )
    }

    pub(in crate::host) fn new(
        rows: impl IntoIterator<Item = ToolBinding>,
    ) -> Result<Self, ApiError> {
        let mut tools = BTreeMap::new();
        let mut paths = BTreeSet::new();
        for row in rows {
            let tool = Tool::new(row)?;
            let normalized: Vec<_> = tool
                .path
                .iter()
                .map(|name| name.replace('-', "_"))
                .collect();
            if normalized
                .first()
                .is_some_and(|name| matches!(name.as_str(), "gather" | "vis_context"))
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

    pub(in crate::host) fn configure(&self, id: u64, revision: u64, context: &Object) -> Value {
        json!({"id":id,"op":"configure","revision":revision,"context":context,
            "tools":self.0.values().map(Tool::wire).collect::<Vec<_>>()})
    }

    pub(in crate::host) fn documented(&self) -> impl Iterator<Item = (&str, &str)> {
        self.0
            .values()
            .map(|tool| (tool.id.as_str(), tool.doc.as_str()))
    }

    pub(in crate::host) fn admit(&self, id: &str, args: &Object) -> Result<(), ApiError> {
        let tool = self.0.get(id).ok_or_else(|| {
            ApiError::new(
                403,
                "permission-denied",
                "The tool is not configured in this session.",
            )
        })?;
        let open = tool.params.iter().any(|param| param.kind == "var_keyword");
        let missing = tool
            .params
            .iter()
            .any(|p| p.required && !args.contains_key(&p.name));
        let invalid =
            args.iter().any(
                |(name, value)| match tool.params.iter().find(|p| p.name == *name) {
                    Some(p) if p.kind == "var_positional" => !value.is_array(),
                    Some(_) => false,
                    None => !open,
                },
            );
        if missing || invalid {
            return Err(ApiError::new(
                400,
                "invalid-arguments",
                "Invalid named tool arguments.",
            ));
        }
        Ok(())
    }
}

impl Tool {
    fn wire(&self) -> Value {
        let params: Vec<_> = self
            .params
            .iter()
            .map(|p| json!({"name":p.name,"kind":p.kind,"required":p.required}))
            .collect();
        json!({"id":self.id,"path":self.path,"params":params,"doc":self.doc})
    }

    fn new(row: ToolBinding) -> Result<Self, ApiError> {
        let path: Vec<_> = row.tool.split(['.', '/']).map(str::to_owned).collect();
        if row.tool.len() > 128 || !path.iter().all(|part| valid_name(part)) {
            return Err(invalid_catalog());
        }
        let mut seen = BTreeSet::new();
        let params = row
            .contract
            .get("parameters")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .map(|field| Param::new(field, &mut seen))
            .collect::<Result<_, _>>()?;
        let mut doc = row.summary;
        doc.truncate(doc.floor_char_boundary(65_536));
        Ok(Self {
            id: row.tool,
            path,
            params,
            doc,
        })
    }
}

impl Param {
    fn new<'a>(field: &'a Value, seen: &mut BTreeSet<&'a str>) -> Result<Self, ApiError> {
        let name = field
            .get("name")
            .and_then(Value::as_str)
            .filter(|name| valid_name(name) && seen.insert(name))
            .ok_or_else(invalid_catalog)?;
        let kind = match field.get("kind") {
            None => "positional_or_keyword",
            Some(kind) => [
                "positional_only",
                "positional_or_keyword",
                "var_positional",
                "keyword_only",
                "var_keyword",
            ]
            .into_iter()
            .find(|value| kind == *value)
            .ok_or_else(invalid_catalog)?,
        };
        Ok(Self {
            name: name.into(),
            kind,
            required: field
                .get("required")
                .and_then(Value::as_bool)
                .unwrap_or(false),
        })
    }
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
