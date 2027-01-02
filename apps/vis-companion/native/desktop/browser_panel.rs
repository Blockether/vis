//! Each browser tab owns a child webview under its address bar.
//! Only the owner receives page events. The page has no Vis command access.

#[path = "browser_archive.rs"]
mod archive;
#[cfg(target_os = "macos")]
#[path = "browser_capture.rs"]
mod browser_capture;
#[path = "browser_downloads.rs"]
mod downloads;
#[cfg(target_os = "macos")]
#[path = "browser_exchange.rs"]
mod exchange;
#[cfg(not(target_os = "macos"))]
#[path = "browser_fill.rs"]
mod fill;
#[cfg(target_os = "macos")]
#[path = "browser_macos.rs"]
mod macos;
#[path = "browser_passwords.rs"]
mod passwords;
#[path = "browser_vault.rs"]
mod vault;

use crate::proxy_browser::{
    PanelId, ProfileId, ProxyRouteOptions, close_panel_proxy, panel_proxy, proxy_browser_available,
    set_panel_route,
};
use tauri::{
    Manager, PhysicalPosition, PhysicalSize, Url, Webview, WebviewUrl, Wry,
    ipc::{Channel, Invoke, JavaScriptChannelId},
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

// WebKit skips the document load callbacks for fragments, even on back and forward.
// The event is only a wake-up. Read the actual address from the native view.
#[cfg(target_os = "macos")]
fn fragment_load(current: &mut Option<Url>, seen: Url) -> Option<Page> {
    let previous = current.as_ref()?;
    if previous == &seen || previous.as_str().split('#').next() != seen.as_str().split('#').next() {
        return None;
    }
    let url = seen.to_string();
    *current = Some(seen);
    Some(Page::Load {
        url,
        loading: false,
    })
}

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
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

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
struct Pin {
    index: std::num::NonZeroU16,
    path: String,
    rect: Option<Bounds>,
}

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
struct PickerTheme {
    accent: String,
    ink: String,
    surface: String,
    font: String,
}

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "lowercase")]
enum ParentAction {
    Preview,
    Select,
}

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Picker {
    #[serde(skip_serializing_if = "Option::is_none")]
    current_pin: Option<std::num::NonZeroU16>,
    #[serde(skip_serializing_if = "Option::is_none")]
    parent_action: Option<ParentAction>,
    #[serde(default)]
    review: bool,
    #[serde(default)]
    multiple: bool,
    #[serde(default)]
    pins: Vec<Pin>,
    #[serde(skip_serializing_if = "Option::is_none")]
    theme: Option<PickerTheme>,
}

impl Picker {
    fn script(self) -> Result<String, String> {
        if self.pins.len() > 256 || self.pins.iter().any(|pin| pin.path.chars().count() > 320) {
            return Err("Invalid annotation.".into());
        }
        let options = serde_json::to_string(&self).map_err(|error| error.to_string())?;
        let install = include_str!("browser_selection.js");
        Ok(format!("({install})({options});"))
    }
}

#[derive(serde::Serialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum Page {
    Title {
        url: String,
        title: String,
    },
    Load {
        url: String,
        loading: bool,
    },
    Selection {
        label: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        target: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        parent: Option<bool>,
        path: String,
        url: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        rect: Option<Bounds>,
        #[serde(skip_serializing_if = "Option::is_none")]
        pin: Option<std::num::NonZeroU16>,
    },
    Browser {
        id: String,
        ok: bool,
        text: String,
        reset: bool,
    },
    Download {
        ok: bool,
    },
    Cancel,
}

#[derive(serde::Deserialize, serde::Serialize)]
pub enum Key {
    Enter,
    Escape,
    Tab,
    Space,
    ArrowUp,
    ArrowDown,
    ArrowLeft,
    ArrowRight,
    Backspace,
    Home,
    End,
    PageUp,
    PageDown,
}

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Direction {
    Up,
    Down,
    Left,
    Right,
}

#[derive(serde::Deserialize, serde::Serialize)]
#[serde(tag = "kind", rename_all = "camelCase", deny_unknown_fields)]
pub enum PageCommand {
    Snapshot {},
    Find {
        text: String,
    },
    Click {
        r#ref: String,
    },
    Fill {
        r#ref: String,
        text: String,
    },
    Press {
        key: Key,
    },
    Scroll {
        direction: Direction,
    },
    Wait {
        text: String,
    },
    Evaluate {
        expression: String,
    },
    Console {},
    #[serde(rename = "network.list")]
    NetworkList {
        #[serde(skip_serializing_if = "Option::is_none")]
        filter: Option<String>,
    },
    #[serde(rename = "network.wait")]
    NetworkWait {
        filter: String,
    },
    #[serde(rename = "network.get")]
    NetworkGet {
        id: String,
    },
    #[serde(rename = "trace.start")]
    TraceStart {},
    #[serde(rename = "trace.stop")]
    TraceStop {},
    #[serde(rename = "trace.analyze")]
    TraceAnalyze {},
    #[serde(rename = "heap.snapshot")]
    HeapSnapshot {},
    Detach {},
}

fn command_id(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= 100
        && value
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'-' | b'_'))
}

fn network_filter(value: &str) -> bool {
    let part = |text: &str, max| {
        (1..=max).contains(&text.len())
            && text
                .bytes()
                .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit())
    };
    match value.split_once('.') {
        Some((kind, extension)) => part(kind, 24) && part(extension, 8),
        None => part(value, 24),
    }
}

// A paused inspector can leave JS queued past the host timeout. Check in the
// document itself immediately before performing the action, even after a DOM wait.
const RUNNER: &str = concat!(
    "(() => { const run = ",
    include_str!("browser_control.js"),
    r#";
    return (command, deadline, done) => {
        if (command.kind === 'detach') return run(command, done);
        const perform = () => {
            if (Date.now() >= deadline) return done(false, 'Command expired. Check the page and try again.');
            run(command, done);
        };
        if ((command.kind === 'snapshot' || command.kind === 'find') &&
            document.readyState === 'loading' && Date.now() < deadline) {
            const ready = () => {
                clearTimeout(timer);
                document.removeEventListener('DOMContentLoaded', ready);
                perform();
            };
            const timer = setTimeout(() => {
                document.removeEventListener('DOMContentLoaded', ready);
                done(false, 'The page is loading. Try another snapshot.');
            }, deadline - Date.now());
            document.addEventListener('DOMContentLoaded', ready);
        } else perform();
    };
})()"#
);

fn browser_script(
    id: &str,
    command: &PageCommand,
    install: bool,
    deadline_ms: u64,
) -> Result<String, String> {
    let valid = match command {
        PageCommand::Click { r#ref } => command_id(r#ref),
        PageCommand::Fill { r#ref, text } => {
            command_id(r#ref) && text.len() <= 8192 && !text.contains('\0')
        }
        PageCommand::Find { text } | PageCommand::Wait { text } => {
            !text.is_empty() && text.len() <= 512 && !text.contains('\0')
        }
        PageCommand::Evaluate { expression } => {
            expression.len() <= 4096 && !expression.trim().is_empty() && !expression.contains('\0')
        }
        PageCommand::NetworkList { filter } => filter.as_deref().is_none_or(network_filter),
        PageCommand::NetworkWait { filter } => network_filter(filter),
        PageCommand::NetworkGet { id } => command_id(id),
        PageCommand::Snapshot {}
        | PageCommand::Press { .. }
        | PageCommand::Scroll { .. }
        | PageCommand::Console {}
        | PageCommand::TraceStart {}
        | PageCommand::TraceStop {}
        | PageCommand::TraceAnalyze {}
        | PageCommand::HeapSnapshot {}
        | PageCommand::Detach {} => true,
    };
    if !valid || !command_id(id) {
        return Err("Invalid Browser command.".into());
    }
    // Evaluation must never install a new runner on a replacement document.
    if install && matches!(command, PageCommand::Evaluate { .. }) {
        return Err("Take a snapshot of the visible tab first.".into());
    }
    let input = serde_json::to_string(command).map_err(|error| error.to_string())?;
    // The isolated WebKit client world lives for one document. Only the first
    // operation sends the full runner. Never reuse a function from page JS.
    if cfg!(target_os = "macos") {
        let runner = "globalThis[Symbol.for('vis.browser.run')]";
        if matches!(command, PageCommand::Detach {}) {
            return Ok(format!(
                "{runner}?.({input}, 0, () => {{}}); delete {runner};"
            ));
        }
        let install = if install {
            format!("{runner} ??= {RUNNER};")
        } else {
            String::new()
        };
        return Ok(format!(
            r#"{install}const run = {runner};
            return new Promise(resolve => run({input}, {deadline_ms}, (ok, text) =>
              resolve(JSON.stringify({{ ok, text: text.slice(0, 8192) }}))
            ));"#
        ));
    }
    if matches!(command, PageCommand::Detach {}) {
        return Ok(format!(
            "(() => {{ const run = {RUNNER}; run({input}, 0, () => {{}}); }})()"
        ));
    }
    Ok(format!(
        r#"(() => {{
        const run = {RUNNER};
        run({input}, {deadline_ms}, (ok, text) => {{
            location.href = 'vis-browser://reply/{id}?' + new URLSearchParams({{ ok: ok ? '1' : '0', text }});
        }});
    }})()"#
    ))
}

// Do not acknowledge a click by navigating the main frame. That cancels real link loads
// in WebKit. Keep refs and instrumentation in WebKit's isolated client world.
#[cfg(target_os = "macos")]
fn execute(
    view: &Webview,
    script: String,
    id: String,
    reply: Channel<Page>,
    detach: bool,
) -> tauri::Result<()> {
    use block2::RcBlock;
    use objc2::{MainThreadMarker, runtime::AnyObject};
    use objc2_foundation::{NSError, NSString};
    use objc2_web_kit::{WKContentWorld, WKWebView};

    #[derive(serde::Deserialize)]
    struct Answer {
        ok: bool,
        text: String,
    }
    view.with_webview(move |platform| {
        let Some(main) = MainThreadMarker::new() else {
            return;
        };
        let complete = RcBlock::new(move |value: *mut AnyObject, error: *mut NSError| {
            if detach {
                return;
            }
            // SAFETY: WebKit keeps the return value alive for this callback.
            let result = unsafe { value.as_ref() }
                .filter(|_| error.is_null())
                .and_then(|object| object.downcast_ref::<NSString>())
                .filter(|text| text.length() <= 100_000)
                .and_then(|text| serde_json::from_str::<Answer>(&text.to_string()).ok());
            // A rejected promise is still a reply from the installed runner.
            let reset = result.is_none();
            let answer = result.unwrap_or_else(|| Answer {
                ok: false,
                text: "The page changed. Take a new snapshot.".into(),
            });
            let _ = reply.send(Page::Browser {
                id: id.clone(),
                ok: answer.ok,
                text: answer.text,
                reset,
            });
        });
        // SAFETY: Tauri provides this tab's WKWebView on the main thread.
        // The script receives no argument dictionary. WebKit copies the completion block.
        unsafe {
            let native = &*platform.inner().cast::<WKWebView>();
            native.callAsyncJavaScript_arguments_inFrame_inContentWorld_completionHandler(
                &NSString::from_str(&script),
                None,
                None,
                &WKContentWorld::defaultClientWorld(main),
                Some(&complete),
            );
        }
    })
}

// The panel only accepts a reply to its own outstanding random request ID.
fn browser_reply(url: &Url) -> Option<Page> {
    if url.scheme() != "vis-browser" || url.host_str()? != "reply" || url.as_str().len() > 100_000 {
        return None;
    }
    let id = url.path().strip_prefix('/')?;
    if !command_id(id) {
        return None;
    }
    let mut fields = url.query_pairs();
    let (key, ok) = fields.next()?;
    let (field, text) = fields.next()?;
    if key != "ok"
        || field != "text"
        || fields.next().is_some()
        || !matches!(ok.as_ref(), "1" | "0")
    {
        return None;
    }
    Some(Page::Browser {
        id: id.into(),
        ok: ok == "1",
        reset: false,
        text: text.chars().take(8192).collect(),
    })
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct SelectionQuery {
    #[serde(default)]
    target: String,
    #[serde(default)]
    parent: String,
    label: String,
    path: String,
    #[serde(default)]
    rect: String,
    #[serde(default)]
    pin: String,
}

// Intercept the picker locally. Treat every value from the page as untrusted text.
// No page can submit a comment or issue a command.
fn selection(url: &Url, page: &Url) -> Option<Page> {
    if url.scheme() != "vis-pick" || url.as_str().len() > 8192 {
        return None;
    }
    match url.host_str()? {
        "cancel" => Some(Page::Cancel),
        "selection" => {
            use serde::{
                Deserialize,
                de::value::{Error, MapDeserializer},
            };
            let pairs = url
                .query_pairs()
                .map(|(key, value)| (key.into_owned(), value.into_owned()));
            let query =
                SelectionQuery::deserialize(MapDeserializer::<_, Error>::new(pairs)).ok()?;
            let text = |raw: String, limit| {
                raw.chars()
                    .filter(|c| !c.is_control())
                    .take(limit)
                    .collect::<String>()
            };
            let label = text(query.label, 80);
            let target = text(query.target, 80);
            let parent = (!query.parent.is_empty())
                .then(|| query.parent.parse())
                .transpose()
                .ok()?;
            let path = text(query.path, 320);
            let rect = (!query.rect.is_empty())
                .then(|| serde_json::from_str(&query.rect))
                .transpose()
                .ok()?;
            let pin = (!query.pin.is_empty())
                .then(|| query.pin.parse())
                .transpose()
                .ok()?;
            if label.trim().is_empty() || path.trim().is_empty() {
                return None;
            }
            Some(Page::Selection {
                url: page.to_string(),
                label,
                target: (!target.trim().is_empty()).then_some(target),
                parent,
                path,
                rect,
                pin,
            })
        }
        _ => None,
    }
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum WebsiteData {
    Sites,
    Cache,
    Both,
}

#[derive(serde::Deserialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum Action {
    #[cfg(target_os = "macos")]
    ReadX {
        id: String,
        query: String,
        reply: JavaScriptChannelId,
    },
    Navigate {
        url: String,
    },
    Back,
    Forward,
    Reload,
    Browser {
        id: String,
        command: PageCommand,
        install: bool,
        #[serde(rename = "deadlineMs")]
        deadline_ms: u64,
        reply: JavaScriptChannelId,
    },
    Screenshot,
    Devtools,
    FindInPage {
        text: String,
        backwards: bool,
    },
    StopFind,
    Print,
    SaveScreenshot,
    Downloads,
    RevealDownload {
        id: String,
    },
    OpenDownloads,
    ClearData {
        profile: ProfileId,
        data: WebsiteData,
        since: u64,
    },
    PasswordImportOptions,
    ReceivePasswords {
        profile: ProfileId,
    },
    ImportPasswords {
        profile: ProfileId,
        source: vault::Source,
    },
    ClearPasswords {
        profile: ProfileId,
    },
    Autofill {
        profile: ProfileId,
    },
    Passwords,
    AutofillSettings,
    Annotate {
        active: bool,
        #[serde(flatten)]
        picker: Picker,
    },
    Route {
        route: Option<ProxyRouteOptions>,
    },
    Zoom {
        factor: f64,
    },
    Place {
        bounds: Bounds,
    },
    Hide,
    Close,
}

// Only the owner can request the inspector. Use the tab's Webview, never the shell window.
async fn open_devtools(view: &Webview) -> Result<(), String> {
    const FAILED: &str = "Could not open DevTools. Focus this tab and try again.";
    view.set_focus().map_err(|_| FAILED)?;
    #[cfg(any(target_os = "macos", target_os = "linux"))]
    {
        view.open_devtools();
        // Opening is asynchronous, especially on the first launch.
        for delay in [20, 50, 100, 200, 400, 800] {
            tokio::time::sleep(std::time::Duration::from_millis(delay)).await;
            if view.is_devtools_open() {
                return Ok(());
            }
        }
        Err(FAILED.into())
    }
    #[cfg(target_os = "windows")]
    {
        // Wry cannot report whether the WebView2 inspector is open. Use its result directly.
        let (send, receive) = tokio::sync::oneshot::channel();
        view.with_webview(move |platform| {
            // SAFETY: Use the live WebView2 controller only on its UI thread.
            let result = unsafe {
                platform
                    .controller()
                    .CoreWebView2()
                    .and_then(|core| core.OpenDevToolsWindow())
            };
            let _ = send.send(result.is_ok());
        })
        .map_err(|_| FAILED)?;
        match tokio::time::timeout(std::time::Duration::from_secs(2), receive).await {
            Ok(Ok(true)) => Ok(()),
            _ => Err(FAILED.into()),
        }
    }
    #[cfg(not(any(target_os = "macos", target_os = "linux", target_os = "windows")))]
    Err("DevTools are unavailable on this platform.".into())
}

fn close(owner: &Webview, panel: PanelId) -> Result<(), String> {
    if let Some(view) = owner.get_webview(&panel.label()) {
        view.close().map_err(|error| error.to_string())?;
    }
    close_panel_proxy(panel);
    passwords::closed(panel);
    Ok(())
}

#[derive(serde::Deserialize)]
pub struct BrowserTab {
    panel: PanelId,
    profile: ProfileId,
}

// Creating a child waits for the UI thread, so both commands run off that thread.
#[tauri::command]
pub async fn browser_panel_open(
    webview: Webview,
    tab: BrowserTab,
    url: String,
    bounds: Bounds,
    route: Option<ProxyRouteOptions>,
    user_agent: Option<String>,
    events: Channel<Page>,
    background: Option<bool>,
) -> Result<(), String> {
    let background = background.unwrap_or(false);
    let BrowserTab { panel, profile } = tab;
    let page = address(&url)?;
    if background
        && (page.origin().ascii_serialization() != "https://x.com" || page.path() != "/search")
    {
        return Err("Invalid background page.".into());
    }
    if webview.get_webview(&panel.label()).is_some() {
        return Err("Browser already open.".into());
    }
    let app = webview.app_handle().clone();
    let picks = events.clone();
    let download_events = events.clone();
    let titles = events.clone();
    let source = app.clone();
    #[cfg(target_os = "macos")]
    let committed = std::sync::Arc::<std::sync::Mutex<Option<Url>>>::default();
    #[cfg(target_os = "macos")]
    let document = committed.clone();
    let mut builder = WebviewBuilder::new(panel.label(), WebviewUrl::External(page))
        .devtools(true)
        .focused(!background)
        .on_document_title_changed(move |view, title| {
            if let Some(url) = view.url().ok().filter(allowed) {
                let _ = titles.send(Page::Title {
                    url: url.to_string(),
                    title: title.chars().take(256).collect(),
                });
            }
        })
        .on_download(move |view, event| {
            !background && downloads::handle(view, event, &download_events)
        })
        .on_navigation(move |url| {
            if background {
                return allowed(url) && url.origin().ascii_serialization() == "https://x.com";
            }
            #[cfg(target_os = "macos")]
            if url.scheme() == "vis-browser" && url.host_str() == Some("fragment") {
                let change = source
                    .get_webview(&panel.label())
                    .and_then(|view| view.url().ok())
                    .filter(allowed)
                    .and_then(|seen| {
                        let mut current = document.lock().ok()?;
                        fragment_load(&mut current, seen)
                    });
                if let Some(change) = change {
                    let _ = picks.send(change);
                }
                return false;
            }
            if !cfg!(target_os = "macos") && url.scheme() == "vis-browser" {
                if let Some(reply) = browser_reply(url) {
                    let _ = picks.send(reply);
                }
                return false;
            }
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
            if !background && allowed(&url) {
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
            #[cfg(target_os = "macos")]
            if let Ok(mut current) = committed.lock() {
                *current = Some(payload.url().clone());
            }
            let _ = events.send(Page::Load {
                url: payload.url().to_string(),
                loading: !cfg!(target_os = "macos") && started,
            });
        });

    // Tabs in this Space use one named store, separate from Vis and private links.
    #[cfg(target_os = "macos")]
    {
        if !objc2::available!(macos = 14.0) {
            return Err("The browser panel requires macOS 14 or later.".into());
        }
        builder = builder.data_store_identifier(profile.0).initialization_script(
            r#"window.addEventListener('hashchange', event => {
                if (event.isTrusted && event.newURL === location.href) location.href = 'vis-browser://fragment';
            }, true);"#,
        );
    }
    #[cfg(not(target_os = "macos"))]
    {
        let root = webview
            .path()
            .app_local_data_dir()
            .map_err(|error| error.to_string())?;
        builder = builder.data_directory(
            root.join("browser")
                .join(format!("{:032x}", u128::from_be_bytes(profile.0))),
        );
    }
    if let Some(agent) = user_agent {
        if agent.len() > 512 || agent.chars().any(char::is_control) {
            return Err("Invalid user agent.".into());
        }
        builder = builder.user_agent(&agent);
    }
    if proxy_browser_available() {
        builder = builder.proxy_url(panel_proxy(panel, profile, route)?);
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

#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum Update {
    Image(String),
    Found(bool),
    PasswordImportOptions { exchange: bool },
    Imported(vault::Summary),
    Protected { error: Option<String> },
    Downloads(Vec<downloads::Download>),
    Saved(downloads::Download),
}

#[tauri::command]
pub async fn browser_panel_update(
    webview: Webview,
    panel: PanelId,
    action: Action,
) -> Result<Option<Update>, String> {
    // The start page has no child view. Its owner still manages the profile and downloads.
    let child = || webview.get_webview(&panel.label()).ok_or("Browser closed.");
    if matches!(
        &action,
        Action::Browser { .. }
            | Action::Screenshot
            | Action::Devtools
            | Action::Annotate { active: true, .. }
    ) {
        child()?;
        passwords::claim(panel, passwords::Mode::Tools)?;
    }
    match action {
        Action::Close => return close(&webview, panel).map(|()| None),
        Action::Navigate { url } => child()?.navigate(address(&url)?),
        Action::Back => child()?.eval("history.back()"),
        Action::Forward => child()?.eval("history.forward()"),
        Action::Reload => child()?.reload(),
        Action::Devtools => return open_devtools(&child()?).await.map(|()| None),
        Action::Downloads => {
            let folder = downloads::folder(&webview)?;
            return downloads::list(&folder).map(|rows| Some(Update::Downloads(rows)));
        }
        Action::RevealDownload { id } => return downloads::reveal(&webview, &id).map(|()| None),
        Action::OpenDownloads => return downloads::open(&webview).map(|()| None),
        #[cfg(target_os = "macos")]
        Action::Passwords => return macos::open(macos::SystemPanel::Passwords).map(|()| None),
        #[cfg(target_os = "macos")]
        Action::AutofillSettings => {
            return macos::open(macos::SystemPanel::Autofill).map(|()| None);
        }
        Action::PasswordImportOptions => {
            #[cfg(target_os = "macos")]
            let exchange = exchange::available();
            #[cfg(not(target_os = "macos"))]
            let exchange = false;
            return Ok(Some(Update::PasswordImportOptions { exchange }));
        }
        Action::ReceivePasswords { profile } => {
            #[cfg(target_os = "macos")]
            return passwords::receive(&webview, profile)
                .await
                .map(|summary| summary.map(Update::Imported));
            #[cfg(not(target_os = "macos"))]
            {
                let _ = profile;
                return Err("Direct transfer requires a supported Mac build.".into());
            }
        }
        Action::ImportPasswords { profile, source } => {
            return passwords::import(&webview, profile, source)
                .await
                .map(|summary| summary.map(Update::Imported));
        }
        Action::ClearPasswords { profile } => {
            return passwords::clear(&webview, profile).await.map(|()| None);
        }
        Action::Autofill { profile } => {
            return passwords::autofill(&child()?, panel, profile).await;
        }
        #[cfg(target_os = "macos")]
        Action::ClearData {
            profile,
            data,
            since,
        } => {
            return macos::clear_data(&webview, profile, data, since)
                .await
                .map(|()| None);
        }
        #[cfg(target_os = "macos")]
        Action::FindInPage { text, backwards } => {
            return macos::find(&child()?, macos::Search::Text { text, backwards })
                .await
                .map(|found| Some(Update::Found(found)));
        }
        #[cfg(target_os = "macos")]
        Action::StopFind => {
            return macos::find(&child()?, macos::Search::Stop)
                .await
                .map(|_| None);
        }
        #[cfg(target_os = "macos")]
        Action::Print => child()?.print(),
        #[cfg(target_os = "macos")]
        Action::SaveScreenshot => {
            let png = browser_capture::file_bytes(&child()?).await?;
            let folder = downloads::folder(&webview)?;
            return downloads::save(&folder, "Screenshot.png", &png)
                .map(|row| Some(Update::Saved(row)));
        }
        #[cfg(not(target_os = "macos"))]
        Action::Print => child()?.eval("window.print()"),
        #[cfg(not(target_os = "macos"))]
        Action::Passwords
        | Action::AutofillSettings
        | Action::ClearData { .. }
        | Action::FindInPage { .. }
        | Action::StopFind
        | Action::SaveScreenshot => return Err("This Browser action requires macOS.".into()),
        Action::Browser {
            id,
            command,
            reply,
            install,
            deadline_ms,
        } => {
            let view = child()?;
            let reply: Channel<Page> = reply.channel_on(webview);
            let script = browser_script(&id, &command, install, deadline_ms)?;
            #[cfg(target_os = "macos")]
            {
                execute(
                    &view,
                    script,
                    id,
                    reply,
                    matches!(command, PageCommand::Detach {}),
                )
            }
            #[cfg(not(target_os = "macos"))]
            {
                drop(reply);
                view.eval(script)
            }
        }
        #[cfg(target_os = "macos")]
        Action::ReadX { id, query, reply } => {
            child()?;
            passwords::claim(panel, passwords::Mode::Tools)?;
            if !command_id(&id) || query.len() > 512 {
                return Err("Invalid search request.".into());
            }
            let query = serde_json::to_string(&query).map_err(|error| error.to_string())?;
            let script = format!(
                r#"if (location.origin !== 'https://x.com') return JSON.stringify({{ok:false,text:'Unexpected X origin'}});
                if (/^\/(login|i\/flow\/login|i\/jf\/onboarding)(\/|$)/.test(location.pathname) ||
                    document.querySelector('[data-testid=loginButton],input[autocomplete=username]'))
                    return JSON.stringify({{ok:false,text:'X sign-in required'}});
                if (location.pathname !== '/search' || new URL(location.href).searchParams.get('q') !== {query})
                    return JSON.stringify({{ok:true,text:'[]'}});
                const rows = {};
                if (rows.length) window.scrollBy(0,720);
                return JSON.stringify({{ok:true,text:JSON.stringify(rows)}});"#,
                include_str!("browser_x.js")
            );
            execute(&child()?, script, id, reply.channel_on(webview), false)
        }
        Action::Screenshot => {
            #[cfg(target_os = "macos")]
            return browser_capture::screenshot(&child()?)
                .await
                .map(|data| Some(Update::Image(data)));
            #[cfg(not(target_os = "macos"))]
            return Err("Browser screenshots require macOS.".into());
        }
        Action::Annotate {
            active: true,
            picker,
        } => {
            let view = child()?;
            if !picker.review {
                view.set_focus().map_err(|error| error.to_string())?;
            }
            view.eval(picker.script()?)
        }
        Action::Annotate { active: false, .. } => child()?.eval("window.__visCancelPick?.()"),
        Action::Route { route } => return set_panel_route(panel, route).map(|()| None),
        Action::Zoom { factor } => child()?.set_zoom(factor.clamp(0.025, 3.0)),
        Action::Place { bounds } => {
            let view = child()?;
            view.set_bounds(tauri::Rect {
                position: bounds.position().into(),
                size: bounds.size().into(),
            })
            .and_then(|_| view.show())
        }
        Action::Hide => child()?.hide(),
    }
    .map(|()| None)
    .map_err(|error| error.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn packaged_runner_is_an_expression_even_after_typescript_erasure() {
        let script = include_str!("browser_control.js").trim_start();
        // The script is the right hand side of `const run =` in the native client.
        assert!(!script.is_empty() && !script.starts_with(';'));
    }

    #[test]
    fn only_a_manual_panel_action_can_open_the_inspector() {
        let action = r#"{"kind":"devtools"}"#;
        assert!(serde_json::from_str::<Action>(action).is_ok());
        assert!(serde_json::from_str::<PageCommand>(action).is_err());
    }

    #[test]
    fn browser_menu_actions_are_owner_only() {
        for action in [
            r#"{"kind":"findInPage","text":"Warszawa","backwards":true}"#,
            r#"{"kind":"stopFind"}"#,
            r#"{"kind":"print"}"#,
            r#"{"kind":"saveScreenshot"}"#,
            r#"{"kind":"downloads"}"#,
            r#"{"kind":"revealDownload","id":"abc"}"#,
            r#"{"kind":"openDownloads"}"#,
            r#"{"kind":"clearData","data":"cache","since":1740000000000,"profile":[0,1,2,3,4,5,64,7,128,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"clearPasswords","profile":[0,1,2,3,4,5,64,7,128,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"passwordImportOptions"}"#,
            r#"{"kind":"receivePasswords","profile":[0,1,2,3,4,5,64,7,128,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"importPasswords","source":"chrome","profile":[0,1,2,3,4,5,64,7,128,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"passwords"}"#,
            r#"{"kind":"autofillSettings"}"#,
        ] {
            assert!(serde_json::from_str::<Action>(action).is_ok(), "{action}");
            assert!(serde_json::from_str::<PageCommand>(action).is_err());
        }
        for action in [
            r#"{"kind":"findInPage","text":"Warszawa"}"#,
            r#"{"kind":"revealDownload","path":"/tmp/other"}"#,
            r#"{"kind":"clearData","profile":[0,1,2,3,4,5,64,7,128,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"clearData","data":"everything","since":0,"profile":[0,1,2,3,4,5,64,7,128,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"clearData"}"#,
            r#"{"kind":"clearData","since":0,"data":"both","profile":[1,2,3]}"#,
            r#"{"kind":"clearData","since":0,"data":"both","profile":[0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0]}"#,
            r#"{"kind":"clearData","since":0,"data":"both","profile":[0,1,2,3,4,5,64,7,0,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"clearData","since":0,"data":"both","profile":[0,1,2,3,4,5,32,7,128,9,10,11,12,13,14,15]}"#,
            r#"{"kind":"openPassword","name":"example"}"#,
        ] {
            assert!(serde_json::from_str::<Action>(action).is_err());
        }
    }

    #[test]
    fn native_commands_expire_in_the_document_and_wait_for_its_first_body() {
        let cold = browser_script("a", &PageCommand::Snapshot {}, true, 123456789).unwrap();
        assert!(cold.contains("123456789"));
        assert!(cold.contains("Date.now() >= deadline"));
        assert!(cold.contains("document.addEventListener('DOMContentLoaded', ready)"));
        assert!(cold.contains("document.removeEventListener('DOMContentLoaded', ready)"));
        assert!(cold.contains("command.kind === 'find'"));
    }

    #[test]
    #[cfg(target_os = "macos")]
    fn warm_commands_do_not_copy_the_browser_script() {
        let command = PageCommand::Snapshot {};
        let code = browser_script("a", &command, false, 123456789).unwrap();
        assert!(code.len() < 512);
        assert!(code.contains("vis.browser.run"));
        assert!(!code.contains(include_str!("browser_control.js")));
        let first = browser_script("b", &command, true, 123456789).unwrap();
        assert!(first.contains(include_str!("browser_control.js")));
        let detach = browser_script("c", &PageCommand::Detach {}, true, 0).unwrap();
        assert!(detach.contains("delete globalThis"));
        assert!(detach.len() < 512);
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn hashchanges_complete_only_for_the_current_document() {
        let start = address("https://site.test/a?q=1").unwrap();
        let one = address("https://site.test/a?q=1#one").unwrap();
        let two = address("https://site.test/a?q=1#two").unwrap();
        let mut current = None;
        assert!(fragment_load(&mut current, one.clone()).is_none());
        current = Some(start.clone());
        for seen in [one.clone(), two, one.clone(), start] {
            let Some(Page::Load {
                url,
                loading: false,
            }) = fragment_load(&mut current, seen.clone())
            else {
                panic!("missing fragment navigation")
            };
            assert_eq!(url, seen.as_str());
            assert!(fragment_load(&mut current, seen).is_none());
        }
        for unrelated in [
            "https://other.test/a?q=1#one",
            "https://site.test/b?q=1#one",
            "https://site.test/a?q=2#one",
        ] {
            assert!(fragment_load(&mut current, address(unrelated).unwrap()).is_none());
        }
    }

    #[test]
    fn accepts_the_web_commands_but_never_captures_with_page_script() {
        for input in [
            r#"{"kind":"snapshot"}"#,
            r#"{"kind":"find","text":"City"}"#,
            r#"{"kind":"click","ref":"a-2"}"#,
            r#"{"kind":"fill","ref":"a-2","text":"Łódź"}"#,
            r#"{"kind":"press","key":"Enter"}"#,
            r#"{"kind":"scroll","direction":"down"}"#,
            r#"{"kind":"wait","text":"Done"}"#,
            r#"{"kind":"evaluate","expression":"document.title"}"#,
            r#"{"kind":"network.list"}"#,
            r#"{"kind":"network.list","filter":"fetch.json"}"#,
            r#"{"kind":"network.wait","filter":"script"}"#,
            r#"{"kind":"network.get","id":"n-1"}"#,
            r#"{"kind":"trace.start"}"#,
            r#"{"kind":"trace.stop"}"#,
            r#"{"kind":"trace.analyze"}"#,
            r#"{"kind":"console"}"#,
            r#"{"kind":"heap.snapshot"}"#,
            r#"{"kind":"detach"}"#,
        ] {
            let command: PageCommand = serde_json::from_str(input).unwrap();
            assert_eq!(serde_json::to_string(&command).unwrap(), input);
        }
        for input in [
            r#"{"kind":"screenshot"}"#,
            r#"{"kind":"press","key":"Cmd+Q"}"#,
            r#"{"kind":"click","target":"a-1"}"#,
            r#"{"kind":"scroll","direction":"any"}"#,
            r#"{"kind":"snapshot","script":"anything"}"#,
            r#"{"kind":"evaluate","script":"document.title"}"#,
            r#"{"kind":"evaluate","expression":"document.title","install":true}"#,
            r#"{"kind":"network.wait"}"#,
        ] {
            assert!(serde_json::from_str::<PageCommand>(input).is_err());
        }
    }

    #[test]
    fn evaluate_is_bounded_data_for_an_attached_document_only() {
        let input =
            r##"{"kind":"evaluate","expression":"document.querySelector(\"#title\").innerText"}"##;
        let command = serde_json::from_str::<PageCommand>(input).unwrap();
        assert!(browser_script("a", &command, true, 123456789).is_err());
        let script = browser_script("a", &command, false, 123456789).unwrap();
        assert!(script.contains(&format!("run({input}, 123456789,")));
        assert!(!script.contains(r##"document.querySelector("#title").innerText"##));
        if cfg!(target_os = "macos") {
            assert!(!script.contains(include_str!("browser_control.js")));
        }
        let check = |expression: &str| {
            let command = PageCommand::Evaluate {
                expression: expression.into(),
            };
            browser_script("b", &command, false, 123456789)
        };
        assert!(check(&"ą".repeat(2048)).is_ok());
        for expression in ["", "\t \n", "a\0b", &"ą".repeat(2049)] {
            assert!(check(expression).is_err());
        }
    }

    #[test]
    fn network_filters_are_short_normalized_types_and_extensions() {
        let check = |filter: &str, valid| {
            for command in [
                PageCommand::NetworkList {
                    filter: Some(filter.into()),
                },
                PageCommand::NetworkWait {
                    filter: filter.into(),
                },
            ] {
                assert_eq!(
                    browser_script("a", &command, true, 123456789).is_ok(),
                    valid,
                    "{filter}"
                );
            }
        };
        for filter in [
            "fetch",
            "fetch.json",
            "font.woff2",
            "123456789012345678901234.12345678",
        ] {
            check(filter, true);
        }
        for filter in [
            "",
            ".",
            ".json",
            "fetch.",
            "Fetch",
            "fetch.a.b",
            "fetch.js?token",
            "https://example.test/",
            "xhr.123456789",
            "1234567890123456789012345",
            "script ",
            "ł",
        ] {
            check(filter, false);
        }
    }

    #[test]
    #[cfg(target_os = "macos")]
    fn link_click_acknowledgement_cannot_replace_the_destination() {
        let code = browser_script(
            "a",
            &PageCommand::Click {
                r#ref: "t-1".into(),
            },
            false,
            999,
        )
        .unwrap();
        assert!(code.contains("return new Promise"));
        assert!(!code.contains("vis-browser://reply"));
    }

    #[test]
    fn detach_releases_page_listeners_without_an_extra_reply() {
        let code = browser_script("a", &PageCommand::Detach {}, false, 0).unwrap();
        assert!(!code.contains("vis-browser://reply"));
        assert!(
            browser_script(
                "a",
                &PageCommand::Find {
                    text: "x".repeat(513)
                },
                false,
                999,
            )
            .is_err()
        );
    }

    #[test]
    fn browser_only_accepts_typed_actions_and_bounded_replies() {
        let reply = Url::parse("vis-browser://reply/abc-2?ok=1&text=Hello+%26+hi").unwrap();
        assert!(!allowed(&reply));
        let Some(Page::Browser { id, ok, text, .. }) = browser_reply(&reply) else {
            panic!("missing reply")
        };
        assert!(ok);
        assert_eq!((id.as_str(), text.as_str()), ("abc-2", "Hello & hi"));
        assert!(
            browser_reply(&Url::parse("https://reply/abc-2?ok=1&text=test").unwrap()).is_none()
        );
        assert!(browser_script("bad'id", &PageCommand::Snapshot {}, false, 0).is_err());
        assert!(serde_json::from_str::<PageCommand>(r#"{"kind":"eval"}"#).is_err());
        let command = PageCommand::Fill {
            r#ref: "t-1".into(),
            text: "a \"quote\"".into(),
        };
        assert!(
            browser_script("id", &command, false, 999)
                .unwrap()
                .contains(&serde_json::to_string(&command).unwrap())
        );
    }

    #[test]
    fn annotation_script_passes_only_typed_display_data() {
        let options = r##"{"kind":"annotate","active":true,"review":true,"multiple":true,"currentPin":1,"parentAction":"preview","pins":[{"index":1,"path":"button#save"}]}"##;
        let Action::Annotate { picker, .. } = serde_json::from_str(options).unwrap() else {
            panic!("missing picker")
        };
        assert!(picker.multiple);
        let script = picker.script().unwrap();
        assert!(script.contains(r#""path":"button#save""#));
        assert!(script.contains(r#""currentPin":1"#));
        assert!(script.contains(r#""parentAction":"preview""#));
        assert!(serde_json::from_str::<Action>(&options.replace("preview", "select")).is_ok());
        assert!(serde_json::from_str::<Action>(&options.replace("preview", "execute")).is_err());
        assert!(
            serde_json::from_str::<Action>(
                &options.replace(r#""currentPin":1"#, r#""currentPin":0"#)
            )
            .is_err()
        );
        assert!(serde_json::from_str::<Action>(&options.replace("path", "changes")).is_err());
        assert!(serde_json::from_str::<Action>(r#"{"kind":"annotate","active":false}"#).is_ok());
    }

    #[test]
    fn selection_describes_the_target_and_parent_availability() {
        let page = address("https://site.test/").unwrap();
        for parent in [true, false] {
            let url = Url::parse(&format!(
                "vis-pick://selection/?label=Save&path=button&target=button.primary%0A&parent={parent}"
            ))
            .unwrap();
            let data = serde_json::to_string(&selection(&url, &page).unwrap()).unwrap();
            assert!(data.contains(r#""target":"button.primary""#));
            assert!(data.contains(&format!(r#""parent":{parent}"#)));
        }
    }

    #[test]
    fn annotation_target_includes_only_known_fields() {
        let page = address("https://site.test/").unwrap();
        let mut pick = Url::parse("vis-pick://selection/?label=Save&path=button&pin=2").unwrap();
        pick.query_pairs_mut()
            .append_pair("rect", r#"{"x":5,"y":1,"width":46,"height":22}"#);
        let selected = selection(&pick, &page).unwrap();
        let data = serde_json::to_string(&selected).unwrap();
        assert!(data.contains(r#""pin":2"#));
        assert!(!data.contains("styles"));
        assert!(data.contains(r#""width":46"#));
        for invalid in [
            "parent=1",
            "parent=true&parent=false",
            "pin=0",
            "pin=-1",
            "pin=2&pin=3",
            "rect=[]",
            "styles=%7B%22html%22:1%7D",
        ] {
            let url = Url::parse(&format!(
                "vis-pick://selection/?label=Save&path=button&{invalid}"
            ))
            .unwrap();
            assert!(selection(&url, &page).is_none());
        }
    }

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
