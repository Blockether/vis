//! Browser ports for virtual workspaces and local site state.
use crate::sqlite::{SqliteStore, statement};
use serde_json::{Value, json};
use vis_core::{
    ApiError, Request, Response,
    services::{ApiFuture, FileCall, FileContent, FileHost, SessionHost, SiteHost},
    store::{NewSession, SessionFacts, Store, StoreError},
};

#[derive(Default)]
pub(crate) struct VirtualWorkspace {
    #[cfg(feature = "browser-turns")]
    pub(crate) runtime: Option<crate::turns::runtime::Config>,
    #[cfg(feature = "browser-turns")]
    pub(crate) remote: Option<crate::turns::Broker>,
    #[cfg(feature = "browser-turns")]
    pub(crate) prompt: Option<crate::turns::prompt::Inspector>,
}

impl SessionHost for VirtualWorkspace {
    #[cfg(feature = "browser-turns")]
    fn release_session(&self, id: String) -> vis_core::ports::LocalBoxFuture<'_, ()> {
        Box::pin(async move {
            if let Some(runtime) = &self.runtime {
                runtime.release_session(&id);
            }
        })
    }

    fn runtimes(&self) -> ApiFuture<'_, Vec<Value>> {
        Box::pin(async move {
            #[cfg(feature = "browser-turns")]
            if let Some(remote) = &self.remote {
                let mut response = remote
                    .call("workspace", json!({"op":"runtimes"}), runtime_unavailable)
                    .await?;
                return match response["runtimes"].take() {
                    Value::Array(runtimes) => Ok(runtimes),
                    _ => Err(runtime_unavailable()),
                };
            }
            #[cfg(feature = "browser-turns")]
            if let Some(card) = self.runtime.as_ref().and_then(|runtime| runtime.card()) {
                return Ok(vec![card]);
            }
            Ok(Vec::new())
        })
    }

    fn run_block(&self, session: SessionFacts, code: String) -> ApiFuture<'_, (String, bool)> {
        Box::pin(async move {
            let id = session.session.runtime_id;
            let pin = session.session.runtime_artifact_digest.as_deref();
            #[cfg(feature = "browser-turns")]
            if let Some(runtime) = &self.runtime
                && runtime.applies_to(&id, pin)
            {
                return runtime.run_block(session.session.id, code).await;
            }
            if let Some(pin) = pin {
                return Err(runtime_pin_unavailable(&id, pin));
            }
            let _ = code;
            Err(runtime_unavailable())
        })
    }

    #[cfg(feature = "browser-turns")]
    fn prompt(
        &self,
        id: String,
        opts: vis_core::services::PromptOptions,
    ) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            self.prompt
                .as_ref()
                .ok_or_else(runtime_unavailable)?
                .inspect(id, opts, self.runtime.as_ref())
                .await
        })
    }

    fn canonical_root(&self, root: String) -> ApiFuture<'_, String> {
        Box::pin(async move {
            if !root.starts_with('/') || root.bytes().any(|b| b.is_ascii_control()) {
                return Err(ApiError::new(
                    400,
                    "invalid-request",
                    "Use an absolute virtual workspace label.",
                ));
            }
            let mut parts = Vec::new();
            for part in root.split('/') {
                match part {
                    "" | "." => (),
                    ".." => {
                        parts.pop();
                    }
                    _ => parts.push(part),
                }
            }
            Ok(format!("/{}", parts.join("/")))
        })
    }

    fn workspace_git(&self, _root: String) -> ApiFuture<'_, Value> {
        Box::pin(async { Ok(json!({"is_workspace":false})) })
    }

    fn preview_setting(&self, id: String, _: String, value: String) -> ApiFuture<'_, bool> {
        Box::pin(async move {
            if id != "sound_presets" {
                return Err(
                    ApiError::new(404, "unknown-setting", "This setting has no preview")
                        .extra("id", id),
                );
            }
            let value = value.trim();
            if value.is_empty() || vis_config::settings::SOUND_BUILTINS.contains(&value) {
                Ok(false)
            } else {
                Err(ApiError::new(
                    400,
                    "invalid-preview",
                    format!("Sound file not found: {value}"),
                )
                .extra("id", id))
            }
        })
    }

    fn prepare(&self, session: NewSession) -> ApiFuture<'_, NewSession> {
        Box::pin(async move {
            if session
                .extensions
                .as_ref()
                .is_some_and(|ext| !ext.is_empty())
                || session.tools.is_some()
            {
                return Err(ApiError::new(
                    503,
                    "runtime-unavailable",
                    "The browser does not load local tools or extensions.",
                ));
            }
            #[cfg(feature = "browser-turns")]
            if let Some(runtime) = &self.runtime
                && let (Some(id), Some(pin)) = (runtime.language.as_deref(), runtime.pin())
                && session
                    .runtime_id
                    .as_deref()
                    .is_none_or(|requested| requested == id)
            {
                if let Some(actual) = session.runtime_artifact_digest.as_deref()
                    && actual != pin
                {
                    return Err(runtime_pin_unavailable(id, actual));
                }
                let mut session = session;
                session.runtime_id = Some(id.into());
                session.runtime_artifact_digest = Some(pin.into());
                return Ok(session);
            }
            Ok(session)
        })
    }
}

pub(crate) fn runtime_pin_unavailable(id: &str, pin: &str) -> ApiError {
    let digest = pin.rsplit_once('/').map_or(pin, |(version, digest)| {
        if (1..=80).contains(&version.chars().count())
            && digest.len() == 64
            && digest
                .bytes()
                .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
        {
            digest
        } else {
            pin
        }
    });
    let message = format!("Install runtime {id} with digest {digest} to use this session.");
    ApiError::new(409, "runtime-package-unavailable", &message)
        .public(message)
        .extra("runtime_id", id)
}

pub(crate) fn runtime_unavailable() -> ApiError {
    ApiError::new(
        503,
        "runtime-unavailable",
        "Select an available session runtime.",
    )
}

pub(crate) struct BrowserFiles {
    pub(crate) store: SqliteStore,
    #[cfg(feature = "browser-turns")]
    pub(crate) remote: Option<crate::turns::Broker>,
}

#[cfg(feature = "browser-turns")]
fn remote_read(call: vis_core::services::FileAction) -> Option<Value> {
    use vis_core::services::FileAction;
    let (op, path, encoding) = match call {
        FileAction::Read { path, encoding } => (
            if encoding.is_some() {
                "read_text"
            } else {
                "read"
            },
            path,
            encoding,
        ),
        FileAction::List(path) => ("list", path, None),
        FileAction::Stat(path) => ("stat", path, None),
        FileAction::Exists(path) => ("exists", path, None),
        _ => return None,
    };
    Some(json!({"op":op,"path":path,"encoding":encoding}))
}

fn workspace_unavailable() -> ApiError {
    ApiError::new(
        409,
        "workspace-unavailable",
        "Session workspace is unavailable.",
    )
}

fn sdk_workspace_unavailable() -> ApiError {
    ApiError::new(409, "workspace-unavailable", "SDK request refused")
}

impl FileHost for BrowserFiles {
    fn files<'a>(
        &'a self,
        _: &'a Request,
        sid: Option<String>,
        call: FileCall,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            match call {
                FileCall::Sdk(action) => {
                    let message = "No such session.";
                    let missing =
                        || ApiError::new(404, "session-not-found", message).public(message);
                    let sid = sid.ok_or_else(missing)?;
                    if self.store.session_get(sid.clone()).await?.is_none() {
                        return Err(missing());
                    }
                    #[cfg(feature = "browser-turns")]
                    if let Some((remote, mut request)) =
                        self.remote.as_ref().zip(remote_read(action))
                    {
                        request["session_id"] = json!(sid);
                        return remote
                            .call("workspace", request, sdk_workspace_unavailable)
                            .await;
                    }
                    #[cfg(not(feature = "browser-turns"))]
                    let _ = action;
                    Err(sdk_workspace_unavailable())
                }
                #[cfg(feature = "browser-turns")]
                FileCall::Suggest { query, limit, .. }
                    if self.remote.is_some() && sid.is_some() =>
                {
                    self.remote
                        .as_ref()
                        .ok_or_else(workspace_unavailable)?
                        .call(
                            "workspace",
                            json!({"op":"suggest","session_id":sid,"query":query,"limit":limit}),
                            workspace_unavailable,
                        )
                        .await
                }
                FileCall::Browse { .. } | FileCall::CreateFolder { .. } => Err(ApiError::new(
                    503,
                    "files-unavailable",
                    "The file service is not available.",
                )),
                _ => Err(workspace_unavailable()),
            }
        })
    }

    fn check_reference<'a>(&'a self, _: &'a Request, _: String, _: String) -> ApiFuture<'a, ()> {
        Box::pin(async { Err(workspace_unavailable()) })
    }

    fn content<'a>(&'a self, _: &'a Request, _: String, _: FileContent) -> ApiFuture<'a, Response> {
        Box::pin(async { Err(workspace_unavailable()) })
    }
}

pub(crate) struct BrowserSite {
    pub(crate) store: Option<SqliteStore>,
    pub(crate) manual: Option<js_sys::Function>,
}

impl SiteHost for BrowserSite {
    fn doc(&self, relative: String) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move {
            use wasm_bindgen::{JsCast, JsValue};
            let Some(load) = &self.manual else {
                return Ok(None);
            };
            let Ok(value) = load.call1(&JsValue::UNDEFINED, &relative.into()) else {
                return Ok(None);
            };
            let Ok(value) =
                wasm_bindgen_futures::JsFuture::from(js_sys::Promise::resolve(&value)).await
            else {
                return Ok(None);
            };
            Ok(value
                .dyn_into::<js_sys::Uint8Array>()
                .ok()
                .filter(|bytes| bytes.length() <= 32 * 1024 * 1024)
                .map(|bytes| bytes.to_vec()))
        })
    }

    fn brand(&self, replace: Option<Option<Value>>) -> ApiFuture<'_, Value> {
        Box::pin(async move {
            let Some(store) = &self.store else {
                return if replace.is_none() {
                    Ok(json!({}))
                } else {
                    Err(ApiError::new(
                        503,
                        "site-unavailable",
                        "The web brand store is unavailable.",
                    ))
                };
            };
            match replace {
                Some(Some(brand)) => {
                    store.sidecar(&[statement("INSERT INTO site_brand VALUES(1,?1) ON CONFLICT(id) DO UPDATE SET value=excluded.value", json!([brand.to_string()]))]).await?;
                    Ok(brand)
                }
                Some(None) => {
                    store
                        .sidecar(&[statement("DELETE FROM site_brand WHERE id=1", json!([]))])
                        .await?;
                    Ok(json!({}))
                }
                None => {
                    let rows = store
                        .sidecar(&[statement(
                            "SELECT value FROM site_brand WHERE id=1",
                            json!([]),
                        )])
                        .await?;
                    rows[0][0]["value"].as_str().map_or_else(
                        || Ok(json!({})),
                        |row| serde_json::from_str(row).map_err(|_| StoreError::Failed.into()),
                    )
                }
            }
        })
    }
}
