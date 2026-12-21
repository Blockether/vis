//! Compile and validate the session tool catalog.

use super::bindings;
use crate::host::callbacks::Bindings;
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet};
use std::rc::Rc;
use vis_gateway_core::ApiError;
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
    /// Only a public lang method has variants. Each retains the worker's own arguments.
    variants: BTreeMap<&'static str, Tool>,
}

/// The same immutable snapshot supplies the peer's stubs and validates invokes.
#[derive(Debug)]
pub(in crate::host) struct Catalog(BTreeMap<String, Tool>);

/// Keep only the most recent catalog. A new activation always binds fresh callbacks.
#[derive(Default)]
pub(in crate::host) struct CatalogCache(Option<(Inputs, Rc<Catalog>)>);

struct Inputs {
    declarations: Rc<Declarations>,
    shell: bool,
    subagents: bool,
}

/// Only immutable tool data crosses activations. A weak reference identifies
/// the installed exports without keeping retired workers alive.
#[derive(Default)]
pub(in crate::host) struct Declarations {
    rows: Vec<ToolBinding>,
    languages: BTreeMap<String, &'static str>,
    exports: std::rc::Weak<crate::host::extensions::Installed>,
    features: [bool; 5],
}

impl Declarations {
    pub(in crate::host) fn capture(bindings: &Bindings, prior: Option<&Rc<Self>>) -> Rc<Self> {
        let features = [
            bindings.council,
            bindings.subagents,
            bindings.goal,
            bindings.history,
            bindings.fold.is_some(),
        ];
        let exports = bindings.fixed_exports().map(Rc::downgrade);
        if let (Some(saved), Some(current)) = (prior, &exports)
            && current.ptr_eq(&saved.exports)
            && features == saved.features
        {
            return Rc::clone(saved);
        }
        let rows = bindings.declarations();
        let languages = rows
            .iter()
            .filter_map(|row| {
                bindings
                    .project_language(&row.tool)
                    .map(|language| (row.tool.clone(), language))
            })
            .collect();
        Rc::new(Self {
            rows,
            languages,
            exports: exports.unwrap_or_default(),
            features,
        })
    }

    pub(super) fn same_rows(self: &Rc<Self>, other: &Rc<Self>) -> bool {
        Rc::ptr_eq(self, other) || self.rows == other.rows
    }
}

impl CatalogCache {
    pub(in crate::host) fn resolve(
        &mut self,
        bindings: &Bindings,
        declarations: Rc<Declarations>,
        shell: bool,
    ) -> Result<Rc<Catalog>, ApiError> {
        let inputs = Inputs {
            declarations,
            shell,
            subagents: bindings.subagents,
        };
        if let Some((saved, catalog)) = &mut self.0
            && saved.shell == shell
            && saved.subagents == inputs.subagents
            && (Rc::ptr_eq(&saved.declarations, &inputs.declarations)
                || (saved.declarations.rows == inputs.declarations.rows
                    && saved.declarations.languages == inputs.declarations.languages))
        {
            saved.declarations = inputs.declarations;
            return Ok(Rc::clone(catalog));
        }
        let rows = bindings::with_session_services(inputs.declarations.rows.clone(), shell);
        let catalog = Rc::new(Catalog::compile(
            rows.into_iter()
                .chain(bindings::session_services(inputs.subagents)),
            |id| inputs.declarations.languages.get(id).copied(),
        )?);
        self.0 = Some((inputs, Rc::clone(&catalog)));
        Ok(catalog)
    }
}

impl Catalog {
    #[cfg(test)]
    pub(in crate::host) fn new(
        rows: impl IntoIterator<Item = ToolBinding>,
    ) -> Result<Self, ApiError> {
        Self::compile(rows, |_| None)
    }

    fn compile(
        rows: impl IntoIterator<Item = ToolBinding>,
        language: impl Fn(&str) -> Option<&'static str>,
    ) -> Result<Self, ApiError> {
        let mut ordinary = Vec::new();
        let mut project = BTreeMap::<String, BTreeMap<_, _>>::new();
        for row in rows {
            let tool = Tool::new(row)?;
            if let Some(language) = language(&tool.id) {
                let [_, method] = tool.path.as_slice() else {
                    return Err(invalid_catalog());
                };
                if tool.params.iter().any(|p| p.name == "language")
                    || project
                        .entry(method.clone())
                        .or_default()
                        .insert(language, tool)
                        .is_some()
                {
                    return Err(invalid_catalog());
                }
            } else {
                ordinary.push(tool);
            }
        }
        let mut tools = BTreeMap::new();
        let mut paths = BTreeSet::new();
        for tool in ordinary.into_iter().chain(
            project
                .into_iter()
                .map(|(method, variants)| Tool::project(method, variants)),
        ) {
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

    pub(in crate::host) fn tools(&self) -> Value {
        Value::Array(self.0.values().map(Tool::wire).collect())
    }

    pub(in crate::host) fn documented(&self) -> impl Iterator<Item = (&str, &str)> {
        self.0
            .values()
            .map(|tool| (tool.id.as_str(), tool.doc.as_str()))
    }

    pub(in crate::host) fn admit(&self, id: &str, args: &Object) -> Result<&str, ApiError> {
        let tool = self.0.get(id).ok_or_else(|| {
            ApiError::new(
                403,
                "permission-denied",
                "The tool is not configured in this session.",
            )
        })?;
        let project = !tool.variants.is_empty();
        let tool = if project {
            args.get("language")
                .and_then(Value::as_str)
                .and_then(|name| tool.variants.get(name))
                .ok_or_else(|| {
                    ApiError::new(
                        400,
                        "invalid-arguments",
                        format!(
                            "Choose language for {id} from {}.",
                            tool.variants.keys().copied().collect::<Vec<_>>().join(", ")
                        ),
                    )
                })?
        } else {
            tool
        };
        let open = tool.params.iter().any(|param| param.kind == "var_keyword");
        let mut faults: Vec<String> = tool
            .params
            .iter()
            .filter(|param| param.required && !args.contains_key(&param.name))
            .map(|param| format!("missing required \"{}\"", shown(&param.name)))
            .collect();
        for (key, value) in args {
            if project && key == "language" {
                continue;
            }
            match tool.params.iter().find(|param| param.name == *key) {
                Some(param) if param.kind == "var_positional" && !value.is_array() => {
                    faults.push(format!("\"{}\" takes a list", shown(key)));
                }
                None if !open => faults.push(format!("unknown \"{}\"", shown(key))),
                Some(_) | None => {}
            }
        }
        if faults.is_empty() {
            return Ok(&tool.id);
        }
        let takes: Vec<String> = tool.params.iter().map(|param| shown(&param.name)).collect();
        let takes = if takes.is_empty() {
            "It takes no arguments.".to_owned()
        } else {
            format!("It takes {}.", takes.join(", "))
        };
        Err(ApiError::new(
            400,
            "invalid-arguments",
            format!(
                "Invalid named tool arguments for {}: {}. {takes}",
                shown(id),
                faults.join(", ")
            ),
        ))
    }
}

/// A name as a fault names it: clipped, never a value that a caller wrote.
fn shown(text: &str) -> String {
    text.chars().take(64).collect()
}

impl Tool {
    fn project(method: String, variants: BTreeMap<&'static str, Self>) -> Self {
        let id = format!("lang.{method}");
        let mut params = vec![Param {
            name: "language".into(),
            kind: "positional_or_keyword",
            required: true,
        }];
        let mut doc = format!(
            "Choose language from {}.",
            variants.keys().copied().collect::<Vec<_>>().join(", ")
        );
        for (language, tool) in &variants {
            let mut signature = format!("{id}(language=\"{language}\"");
            for param in &tool.params {
                signature.push_str(", ");
                signature.push_str(&param.name);
                signature.push_str(if param.required { "=..." } else { "=None" });
                if !params.iter().any(|seen| seen.name == param.name) {
                    params.push(Param {
                        name: param.name.clone(),
                        kind: "keyword_only",
                        required: false,
                    });
                }
            }
            doc.push_str(&format!("\n\n{signature})\n{}", tool.doc));
        }
        doc.truncate(doc.floor_char_boundary(65_536));
        Self {
            id,
            path: vec!["lang".into(), method],
            params,
            doc,
            variants,
        }
    }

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
            variants: BTreeMap::new(),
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
