//! Each browser tab owns a child webview under its address bar.
//! Only the owner receives page events. The page has no Vis command access.

use crate::proxy_browser::{
    PanelId, ProxyRouteOptions, close_panel_proxy, panel_proxy, proxy_browser_available,
    set_panel_route,
};
use tauri::{
    Manager, PhysicalPosition, PhysicalSize, Url, Webview, WebviewUrl, Wry,
    ipc::{Channel, Invoke},
    webview::{NewWindowResponse, PageLoadEvent, WebviewBuilder},
};

pub fn protect(
    handler: impl Fn(Invoke<Wry>) -> bool + Send + Sync + 'static,
) -> impl Fn(Invoke<Wry>) -> bool + Send + Sync + 'static {
    move |invoke| {
        if invoke.message.webview_ref().label() == "pake" {
            return handler(invoke);
        }
        invoke.resolver.reject("Vis commands are unavailable here.");
        true
    }
}

fn allowed(url: &Url) -> bool {
    matches!(url.scheme(), "http" | "https")
        && url.has_host()
        && url.username().is_empty()
        && url.password().is_none()
}

fn address(text: &str) -> Result<Url, String> {
    Url::parse(text)
        .ok()
        .filter(allowed)
        .ok_or_else(|| "Enter an HTTP or HTTPS address.".into())
}

#[derive(serde::Deserialize)]
pub struct Bounds {
    x: i32,
    y: i32,
    width: u32,
    height: u32,
}

impl Bounds {
    fn position(&self) -> PhysicalPosition<i32> {
        PhysicalPosition::new(self.x, self.y)
    }

    fn size(&self) -> PhysicalSize<u32> {
        PhysicalSize::new(self.width, self.height)
    }
}

#[derive(serde::Serialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum Page {
    Load {
        url: String,
        loading: bool,
    },
    Selection {
        label: String,
        path: String,
        url: String,
    },
    Cancel,
}

// Intercept the picker locally. Treat every value from the page as untrusted text.
// No page can submit a comment or issue a command.
fn selection(url: &Url, page: &Url) -> Option<Page> {
    if url.scheme() != "vis-pick" || url.as_str().len() > 4096 {
        return None;
    }
    match url.host_str()? {
        "cancel" => Some(Page::Cancel),
        "selection" => {
            let field = |key: &str, limit| {
                let (_, value) = url.query_pairs().find(|(name, _)| name == key)?;
                let text: String = value
                    .chars()
                    .filter(|c| !c.is_control())
                    .take(limit)
                    .collect();
                (!text.is_empty()).then_some(text)
            };
            Some(Page::Selection {
                url: page.to_string(),
                label: field("label", 80)?,
                path: field("path", 320)?,
            })
        }
        _ => None,
    }
}

#[derive(serde::Deserialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum Action {
    Navigate { url: String },
    Back,
    Forward,
    Reload,
    Annotate { active: bool },
    Route { route: Option<ProxyRouteOptions> },
    Zoom { factor: f64 },
    Place { bounds: Bounds },
    Hide,
    Close,
}

fn close(owner: &Webview, panel: PanelId) -> Result<(), String> {
    if let Some(view) = owner.get_webview(&panel.label()) {
        view.close().map_err(|error| error.to_string())?;
    }
    close_panel_proxy(panel);
    Ok(())
}

// Creating a child waits for the UI thread, so both commands run off that thread.
#[tauri::command]
pub async fn browser_panel_open(
    webview: Webview,
    panel: PanelId,
    url: String,
    bounds: Bounds,
    route: Option<ProxyRouteOptions>,
    user_agent: Option<String>,
    events: Channel<Page>,
) -> Result<(), String> {
    let page = address(&url)?;
    if webview.get_webview(&panel.label()).is_some() {
        return Err("Browser already open.".into());
    }
    let app = webview.app_handle().clone();
    let picks = events.clone();
    let source = app.clone();
    let mut builder = WebviewBuilder::new(panel.label(), WebviewUrl::External(page))
        .on_navigation(move |url| {
            if url.scheme() != "vis-pick" {
                return allowed(url);
            }
            // Read the current URL from the view, including client-side navigation.
            let page = source
                .get_webview(&panel.label())
                .and_then(|view| view.url().ok());
            if let Some(pick) = page.filter(allowed).and_then(|page| selection(url, &page)) {
                let _ = picks.send(pick);
            }
            false
        })
        .on_new_window(move |url, _| {
            if allowed(&url) {
                if let Some(view) = app.get_webview(&panel.label()) {
                    let _ = view.navigate(url);
                }
            }
            NewWindowResponse::Deny
        })
        .on_page_load(move |_, payload| {
            let started = matches!(payload.event(), PageLoadEvent::Started);
            // On macOS Wry emits Started at didCommitNavigation. The real page is already
            // available then. Waiting for third-party resources can take minutes.
            if !allowed(payload.url()) || (cfg!(target_os = "macos") && !started) {
                return;
            }
            let _ = events.send(Page::Load {
                url: payload.url().to_string(),
                loading: !cfg!(target_os = "macos") && started,
            });
        });

    // A named store is persistent and separate from Vis and the private-link window.
    #[cfg(target_os = "macos")]
    {
        if !objc2::available!(macos = 14.0) {
            return Err("The browser panel requires macOS 14 or later.".into());
        }
        builder = builder.data_store_identifier(panel.0);
    }
    #[cfg(not(target_os = "macos"))]
    {
        let root = webview
            .path()
            .app_local_data_dir()
            .map_err(|error| error.to_string())?;
        builder = builder.data_directory(root.join("browser").join(panel.label()));
    }
    if let Some(agent) = user_agent {
        if agent.len() > 512 || agent.chars().any(char::is_control) {
            return Err("Invalid user agent.".into());
        }
        builder = builder.user_agent(&agent);
    }
    if proxy_browser_available() {
        builder = builder.proxy_url(panel_proxy(panel, route)?);
    } else if route.is_some() {
        return Err("This build does not support a gateway proxy.".into());
    }
    if let Err(error) = webview
        .window()
        .add_child(builder, bounds.position(), bounds.size())
    {
        close_panel_proxy(panel);
        return Err(error.to_string());
    }
    Ok(())
}

#[tauri::command]
pub async fn browser_panel_update(
    webview: Webview,
    panel: PanelId,
    action: Action,
) -> Result<(), String> {
    if matches!(action, Action::Close) {
        return close(&webview, panel);
    }
    let view = webview
        .get_webview(&panel.label())
        .ok_or("Browser closed.")?;
    match action {
        Action::Navigate { url } => view.navigate(address(&url)?),
        Action::Back => view.eval("history.back()"),
        Action::Forward => view.eval("history.forward()"),
        Action::Reload => view.reload(),
        Action::Annotate { active: true } => view
            .set_focus()
            .and_then(|_| view.eval(include_str!("browser_selection.js"))),
        Action::Annotate { active: false } => view.eval("window.__visCancelPick?.()"),
        Action::Route { route } => return set_panel_route(panel, route),
        Action::Zoom { factor } => view.set_zoom(factor.clamp(0.025, 3.0)),
        Action::Place { bounds } => view
            .set_bounds(tauri::Rect {
                position: bounds.position().into(),
                size: bounds.size().into(),
            })
            .and_then(|_| view.show()),
        Action::Hide => view.hide(),
        Action::Close => unreachable!(),
    }
    .map_err(|error| error.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn selections_are_local_bounded_data() {
        let url = Url::parse("vis-pick://selection/?label=Save%0A&path=button%23save").unwrap();
        assert!(!allowed(&url));
        let page = address("https://site.test/details").unwrap();
        let Some(Page::Selection { label, path, .. }) = selection(&url, &page) else {
            panic!("missing pick")
        };
        assert_eq!((label.as_str(), path.as_str()), ("Save", "button#save"));
        assert!(
            selection(
                &Url::parse("vis-pick://selection/?path=button").unwrap(),
                &page
            )
            .is_none()
        );
        assert!(
            selection(
                &Url::parse("https://selection/?label=x&path=y").unwrap(),
                &page
            )
            .is_none()
        );
    }

    #[test]
    fn only_load_web_pages_without_embedded_credentials() {
        for url in [
            "https://vis.test/page",
            "http://localhost:3000",
            "http://[::1]:8000/",
        ] {
            assert!(address(url).is_ok());
        }
        for url in [
            "tauri://localhost",
            "file:///tmp/test",
            "javascript:void(0)",
            "https://name:password@vis.test/",
        ] {
            assert!(address(url).is_err());
        }
    }
}
