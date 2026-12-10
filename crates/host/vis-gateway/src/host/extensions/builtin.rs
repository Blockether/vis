//! Compiled extensions have declarations and handlers, not runtime workers.

use serde_json::Value;
use std::{path::PathBuf, rc::Rc};
use vis_core::{ApiError, services::ApiFuture};
use vis_guest::{CallId, native::CallbackCancel, runtime::Object};
use vis_tool_spel as spel;

pub(in crate::host) struct ExtensionScope {
    pub vis_home: PathBuf,
}

pub(in crate::host) struct CallContext<'a> {
    pub session: &'a str,
    pub call: &'a CallId,
    pub cancel: &'a CallbackCancel,
}

pub(in crate::host) trait BuiltinExtension {
    fn name(&self) -> &'static str;
    fn namespace(&self) -> &'static str;
    fn tools(&self) -> Box<dyn Iterator<Item = &'static Value>>;
    fn prompt(&self) -> vis_engine::prompt::Extension;
    fn open(&self, scope: &ExtensionScope) -> Rc<dyn BuiltinSession>;
}

pub(in crate::host) trait BuiltinSession {
    fn call<'a>(
        &'a self,
        target: &'a str,
        args: Object,
        cx: CallContext<'a>,
    ) -> ApiFuture<'a, Value>;

    fn type_error(&self, _target: &str, _name: &str) -> Option<ApiError> {
        None
    }
}

pub(in crate::host) fn registry() -> [&'static dyn BuiltinExtension; 1] {
    [&Spel]
}

pub(in crate::host) fn public_name(
    extension: &dyn BuiltinExtension,
    tool: &Value,
) -> Option<String> {
    let id = tool.get("id")?.as_str()?;
    Some(format!("{}.{id}", extension.namespace()).replace('-', "_"))
}

pub(super) fn with_symbols(mut symbols: Vec<String>) -> Vec<String> {
    for extension in registry() {
        symbols.extend(
            extension
                .tools()
                .filter_map(|tool| public_name(extension, tool)),
        );
    }
    symbols
}

/// One diagnostic per built-in for the lifetime of the gateway.
pub(in crate::host) fn shadowed(name: &'static str) {
    use std::{collections::BTreeSet, sync::Mutex};
    static REPORTED: Mutex<BTreeSet<&'static str>> = Mutex::new(BTreeSet::new());
    if REPORTED.lock().is_ok_and(|mut seen| seen.insert(name)) {
        glog!("Not binding built-in {name}; another extension has precedence.");
    }
}

struct Spel;
struct SpelSession(PathBuf);

impl BuiltinExtension for Spel {
    fn name(&self) -> &'static str {
        spel::NAME
    }

    fn namespace(&self) -> &'static str {
        spel::NAMESPACE
    }

    fn tools(&self) -> Box<dyn Iterator<Item = &'static Value>> {
        Box::new(spel::declared_tools().filter(|row| {
            row.get("id")
                .and_then(Value::as_str)
                .is_some_and(|id| spel::ACTIVE_TOOLS.contains(&id))
        }))
    }

    fn prompt(&self) -> vis_engine::prompt::Extension {
        vis_engine::prompt::Extension {
            name: self.name().into(),
            alias: Some(self.namespace().into()),
            builtin: true,
            common: Some(format!(
                "Built-in Spel binds only `spel.help`, `spel.spec` and `spel.installed`. Browser actions require the separate Spel extension.\n\n{}",
                spel::PROMPT,
            )),
            leader: None,
            subagent: None,
        }
    }

    fn open(&self, scope: &ExtensionScope) -> Rc<dyn BuiltinSession> {
        // The adapter gets exactly one state directory. It cannot take a path from tool arguments.
        let state =
            std::env::home_dir().map_or_else(|| scope.vis_home.clone(), |home| home.join(".vis"));
        Rc::new(SpelSession(state.join("spel")))
    }
}

impl BuiltinSession for SpelSession {
    fn call<'a>(
        &'a self,
        target: &'a str,
        args: Object,
        cx: CallContext<'a>,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let name = args.get("name").unwrap_or(&Value::Null);
            match target {
                "spel.help" => spel::help(name).map(Value::String).map_err(catalog_error),
                "spel.spec" => spel::spec(name).map_err(catalog_error),
                "spel.installed" => read_installation(self.0.clone(), &cx).await,
                _ => Err(ApiError::new(
                    404,
                    "extension-tool-unavailable",
                    "This extension tool is not available.",
                )),
            }
        })
    }

    fn type_error(&self, target: &str, name: &str) -> Option<ApiError> {
        match (target, name) {
            ("spel.help", "name") => Some(catalog_error(spel::CatalogError::Type(
                "Catalog name must be a string".into(),
            ))),
            ("spel.spec", "name") => Some(catalog_error(spel::CatalogError::Type(
                "Catalog name must be a string or None".into(),
            ))),
            _ => None,
        }
    }
}

async fn read_installation(home: PathBuf, cx: &CallContext<'_>) -> Result<Value, ApiError> {
    let cancel = cx.cancel.clone();
    crate::host::spawn_blocking(move || {
        if cancel.is_cancelled() {
            return Ok(Value::Null);
        }
        spel::installed(&home)
    })
    .await
    .map_err(|_| state_error(cx))?
    .map_err(|_| state_error(cx))
}

fn state_error(cx: &CallContext<'_>) -> ApiError {
    glog!(session = cx.session; "Cannot read managed Spel installation for {}.", cx.call.0);
    ApiError::new(
        502,
        "extension-call-failed",
        "Cannot read the managed Spel installation.",
    )
}

fn catalog_error(error: spel::CatalogError) -> ApiError {
    match error {
        spel::CatalogError::Type(message) => {
            ApiError::new(400, "invalid-extension-arguments", message)
        }
        spel::CatalogError::Value(message) => ApiError::new(502, "extension-call-failed", message),
    }
}
