//! Manual AutoFill on the current desktop tab. Secrets are arguments to a fixed function.
use super::{
    PanelId, ProfileId,
    passwords::{CHANGED, FORM},
    vault,
};
use crate::proxy_browser::owns_profile;
use std::time::{Duration, SystemTime, UNIX_EPOCH};
use tauri::{Url, Webview, webview::PlatformWebview};
use tokio::{sync::oneshot, time::timeout};

const WORLD: &str = "Vis AutoFill";
const LIMIT: Duration = Duration::from_secs(5);

struct Target {
    panel: PanelId,
    profile: ProfileId,
    address: Url,
}

// Inspect the real child on its UI thread before each step, including after the
// confirmation dialog. A closed, hidden or repurposed tab drops the reply.
async fn request<T: Send + 'static>(
    view: &Webview,
    target: &Target,
    run: impl FnOnce(PlatformWebview, oneshot::Sender<T>) + Send + 'static,
) -> Option<T> {
    if view.label() != target.panel.label() || !view.window().is_focused().unwrap_or(false) {
        return None;
    }
    let panel = target.panel;
    let profile = target.profile;
    let address = target.address.clone();
    let (send, receive) = oneshot::channel();
    view.with_webview(move |platform| {
        if !send.is_closed() && owns_profile(panel, profile) && native::active(&platform, &address)
        {
            run(platform, send);
        }
    })
    .ok()?;
    receive.await.ok()
}

pub(super) async fn current(view: &Webview, panel: PanelId, profile: ProfileId, url: &Url) -> bool {
    let target = Target {
        panel,
        profile,
        address: url.clone(),
    };
    let check = request(view, &target, |_, send| {
        let _ = send.send(());
    });
    matches!(timeout(LIMIT, check).await, Ok(Some(())))
}

pub(super) async fn fill(
    view: &Webview,
    panel: PanelId,
    profile: ProfileId,
    address: Url,
    site: String,
    login: vault::Login,
) -> Result<(), String> {
    if vault::origin(&address).as_deref() != Some(&site) {
        return Err(CHANGED.into());
    }
    let target = Target {
        panel,
        profile,
        address,
    };
    let deadline = (SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_err(|_| CHANGED)?
        + LIMIT)
        .as_millis()
        .to_string();
    match timeout(
        LIMIT,
        native::fill_fields(view, &target, site, login, deadline),
    )
    .await
    {
        Ok(Some(true)) => Ok(()),
        Ok(Some(false)) => Err(FORM.into()),
        _ => Err(CHANGED.into()),
    }
}

#[cfg(target_os = "linux")]
mod native {
    use super::*;
    use gtk::{gio, glib, prelude::*};
    use javascriptcore::ValueExt;
    use webkit2gtk::WebViewExt;

    pub(super) fn active(platform: &PlatformWebview, expected: &Url) -> bool {
        let native = platform.inner();
        native.is_drawable()
            && native.is_visible()
            && !native.is_loading()
            && native
                .toplevel()
                .and_then(|widget| widget.downcast::<gtk::Window>().ok())
                .is_some_and(|window| window.is_active())
            && native.uri().as_deref() == Some(expected.as_str())
            && native
                .tls_info()
                .is_some_and(|(_, errors)| errors.is_empty())
    }

    pub(super) async fn fill_fields(
        view: &Webview,
        target: &Target,
        site: String,
        login: vault::Login,
        deadline: String,
    ) -> Option<bool> {
        let address = target.address.clone();
        request(view, target, move |platform, send| {
            let args = glib::VariantDict::new(None);
            args.insert("site", site.as_str());
            args.insert("address", address.as_str());
            args.insert("login", login.username.as_str());
            args.insert("secret", login.password.as_str());
            args.insert("deadline", deadline.as_str());
            platform.inner().call_async_javascript_function(
                concat!(
                    "if (!(Date.now() < Number(deadline)) || document.readyState !== 'complete') return false;\n",
                    include_str!("browser_autofill.js")
                ),
                Some(&args.end()), Some(WORLD), None, None::<&gio::Cancellable>,
                move |result| {
                    if let Ok(value) = result {
                        if value.is_boolean() {
                            let _ = send.send(value.to_boolean());
                        }
                    }
                },
            );
        }).await
    }
}

#[cfg(windows)]
mod native {
    use super::*;
    use serde::{Deserialize, Serialize, de::DeserializeOwned};
    use webview2_com::{CallDevToolsProtocolMethodCompletedHandler, take_pwstr};
    use windows_core::PCWSTR;
    use windows_sys::Win32::UI::WindowsAndMessaging::{GA_ROOT, GetAncestor, GetForegroundWindow};
    use zeroize::Zeroizing;

    pub(super) fn active(platform: &PlatformWebview, expected: &Url) -> bool {
        let controller = platform.controller();
        let mut visible = Default::default();
        let mut parent = Default::default();
        let mut source = Default::default();
        // SAFETY: Tauri supplies this tab's WebView2 controller on its UI thread.
        // The out parameters live through each call. take_pwstr frees the COM allocation.
        unsafe {
            let foreground = GetForegroundWindow();
            if foreground.is_null()
                || controller.IsVisible(&mut visible).is_err()
                || !visible.as_bool()
                || controller.ParentWindow(&mut parent).is_err()
                || parent.0.is_null()
                || GetAncestor(parent.0, GA_ROOT) != foreground
            {
                return false;
            }
            let Ok(core) = controller.CoreWebView2() else {
                return false;
            };
            core.Source(&mut source).is_ok() && take_pwstr(source) == expected.as_str()
        }
    }

    #[derive(Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Tree {
        frame_tree: Root,
    }
    #[derive(Deserialize)]
    struct Root {
        frame: Frame,
    }
    #[derive(Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Frame {
        id: String,
        url: String,
        #[serde(default)]
        url_fragment: String,
        security_origin: String,
        secure_context_type: String,
        unreachable_url: Option<String>,
    }

    impl Frame {
        fn matches(&self, address: &Url, site: &str) -> bool {
            !self.id.is_empty()
                && self.unreachable_url.is_none()
                && self.secure_context_type == "Secure"
                && self.security_origin == site
                && (self.url_fragment.is_empty() || self.url_fragment.starts_with('#'))
                && address.as_str().strip_prefix(&self.url) == Some(self.url_fragment.as_str())
        }
    }

    #[derive(Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct World {
        execution_context_id: u32,
    }

    #[derive(Deserialize)]
    struct Response {
        result: Outcome,
    }

    #[derive(Deserialize)]
    struct Outcome {
        value: bool,
    }

    #[derive(Serialize)]
    struct Argument<'a> {
        value: &'a str,
    }

    #[derive(Serialize)]
    #[serde(untagged, rename_all_fields = "camelCase")]
    enum Request<'a> {
        MainFrame {},
        Isolate {
            frame_id: &'a str,
            world_name: &'static str,
        },
        Fill {
            function_declaration: &'static str,
            execution_context_id: u32,
            arguments: [Argument<'a>; 5],
            return_by_value: bool,
            silent: bool,
        },
    }

    async fn call<T: DeserializeOwned>(
        view: &Webview,
        target: &Target,
        params: Request<'_>,
    ) -> Option<T> {
        let method = match params {
            Request::MainFrame {} => "Page.getFrameTree",
            Request::Isolate { .. } => "Page.createIsolatedWorld",
            Request::Fill { .. } => "Runtime.callFunctionOn",
        };
        let data = Zeroizing::new(serde_json::to_string(&params).ok()?);
        let reply = request(view, target, move |platform, send| {
            let mut args = Zeroizing::new(Vec::with_capacity(data.len() + 1));
            args.extend(data.encode_utf16().chain([0]));
            let complete = CallDevToolsProtocolMethodCompletedHandler::create(Box::new(
                move |status, reply| {
                    if status.is_ok() {
                        let _ = send.send(Zeroizing::new(reply));
                    }
                    Ok(())
                },
            ));
            let name = method.encode_utf16().chain([0]).collect::<Vec<_>>();
            // SAFETY: COM is invoked on the controller's UI thread. WebView2 copies the
            // NUL-terminated inputs before returning and retains the completion handler.
            unsafe {
                if let Ok(core) = platform.controller().CoreWebView2() {
                    let _ = core.CallDevToolsProtocolMethod(
                        PCWSTR::from_raw(name.as_ptr()),
                        PCWSTR::from_raw(args.as_ptr()),
                        &complete,
                    );
                }
            }
        })
        .await?;
        serde_json::from_str(&reply).ok()
    }

    pub(super) async fn fill_fields(
        view: &Webview,
        target: &Target,
        site: String,
        login: vault::Login,
        deadline: String,
    ) -> Option<bool> {
        let root: Tree = call(view, target, Request::MainFrame {}).await?;
        let frame = root.frame_tree.frame;
        if !frame.matches(&target.address, &site) {
            return None;
        }
        let world: World = call(
            view,
            target,
            Request::Isolate {
                frame_id: &frame.id,
                world_name: WORLD,
            },
        )
        .await?;
        if world.execution_context_id == 0 {
            return None;
        }
        let arguments = [
            site.as_str(),
            target.address.as_str(),
            &login.username,
            &login.password,
            &deadline,
        ]
        .map(|value| Argument { value });
        let reply: Response = call(view, target, Request::Fill {
            function_declaration: concat!(
                "function(site, address, login, secret, deadline) {\n",
                "if (!(Date.now() < Number(deadline)) || document.readyState !== 'complete') return false;\n",
                include_str!("browser_autofill.js"), "\n}"
            ),
            execution_context_id: world.execution_context_id,
            arguments,
            return_by_value: true,
            silent: true,
        }).await?;
        Some(reply.result.value)
    }
}
