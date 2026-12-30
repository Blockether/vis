//! User actions in the desktop shell. No file paths or login data cross the Vis bridge.
use super::{PanelId, ProfileId, vault};
#[cfg(target_os = "macos")]
use block2::RcBlock;
#[cfg(target_os = "macos")]
use objc2::{MainThreadMarker, runtime::AnyObject};
#[cfg(target_os = "macos")]
use objc2_foundation::{NSDictionary, NSError, NSNumber, NSString};
#[cfg(target_os = "macos")]
use objc2_web_kit::{WKContentWorld, WKWebView};
use rfd::{AsyncFileDialog, AsyncMessageDialog, MessageButtons, MessageDialogResult};
#[cfg(target_os = "macos")]
use std::time::Duration;
use std::{
    collections::HashMap,
    path::PathBuf,
    sync::{LazyLock, Mutex},
};
#[cfg(target_os = "macos")]
use tauri::Url;
use tauri::{Manager, Webview};
#[cfg(target_os = "macos")]
use tokio::sync::mpsc;

const UNAVAILABLE: &str = "Browser password storage is unavailable.";
pub(super) const CHANGED: &str = "Focus the original secure HTTPS page and try again.";
pub(super) const FORM: &str = "AutoFill needs one visible login form with a username and empty password that posts to this site.";
const PRIVATE: &str = "Agent tools and AutoFill need separate pages. Choose New page first.";

// A view can retain scripts and forms even through back/forward navigation.
// Do not mix the two modes until the native child has been destroyed.
#[derive(Clone, Copy, PartialEq)]
pub(super) enum Mode {
    Tools,
    Login,
}
static MODES: LazyLock<Mutex<HashMap<PanelId, Mode>>> = LazyLock::new(Mutex::default);

pub(super) fn claim(panel: PanelId, mode: Mode) -> Result<(), String> {
    let mut modes = MODES.lock().map_err(|_| PRIVATE)?;
    if *modes.entry(panel).or_insert(mode) != mode {
        return Err(PRIVATE.into());
    }
    Ok(())
}

pub(super) fn closed(panel: PanelId) {
    if let Ok(mut modes) = MODES.lock() {
        modes.remove(&panel);
    }
}

fn root(owner: &Webview) -> Result<PathBuf, String> {
    Ok(owner
        .path()
        .app_local_data_dir()
        .map_err(|_| UNAVAILABLE)?
        .join("Browser Passwords"))
}

async fn blocking<T: Send + 'static>(
    f: impl FnOnce() -> Result<T, &'static str> + Send + 'static,
) -> Result<T, String> {
    tauri::async_runtime::spawn_blocking(f)
        .await
        .map_err(|_| UNAVAILABLE)?
        .map_err(String::from)
}

pub(super) async fn import(
    owner: &Webview,
    profile: ProfileId,
    source: vault::Source,
) -> Result<Option<vault::Summary>, String> {
    let root = root(owner)?;
    let extensions: &[&str] = match source {
        vault::Source::Chrome => &["csv"],
        vault::Source::Safari => &["csv", "zip"],
    };
    let Some(file) = AsyncFileDialog::new()
        .set_parent(&owner.window())
        .set_title("Import passwords into this Space on this device")
        .add_filter("Password exports", extensions)
        .pick_file()
        .await
    else {
        return Ok(None);
    };
    blocking(move || vault::import(&root, profile, file.path(), source))
        .await
        .map(Some)
}

#[cfg(target_os = "macos")]
pub(super) async fn receive(
    owner: &Webview,
    profile: ProfileId,
) -> Result<Option<vault::Summary>, String> {
    let root = root(owner)?;
    let Some(transfer) = super::exchange::receive(owner).await? else {
        return Ok(None);
    };
    blocking(move || vault::exchange(&root, profile, transfer.logins, transfer.skipped))
        .await
        .map(Some)
}

// RFD's GTK3 async dialog and Windows fallback return standard button IDs
// even when custom labels were requested.
const STANDARD_RESPONSES: bool = cfg!(any(windows, target_os = "linux"));

pub(super) async fn clear(owner: &Webview, profile: ProfileId) -> Result<bool, String> {
    let result = AsyncMessageDialog::new().set_parent(&owner.window())
        .set_title("Remove imported passwords from this Space?")
        .set_description("This removes all logins imported into this Browser profile on this device. Safari and Chrome are unchanged.")
        .set_buttons(MessageButtons::OkCancelCustom("Remove passwords".into(), "Cancel".into())).show().await;
    let confirmed = matches!(&result, MessageDialogResult::Custom(text) if text == "Remove passwords")
        || (STANDARD_RESPONSES && result == MessageDialogResult::Ok);
    if !confirmed {
        return Ok(false);
    }
    let root = root(owner)?;
    blocking(move || vault::clear(&root, profile))
        .await
        .map(|()| true)
}

enum Choice {
    Fill,
    Next,
    Cancel,
}

fn prompt_choice(result: &MessageDialogResult, more: bool, standard: bool) -> Choice {
    match result {
        MessageDialogResult::Custom(text) if text == "Fill login" => Choice::Fill,
        MessageDialogResult::Custom(text) if text == "Next account" && more => Choice::Next,
        MessageDialogResult::Ok if standard && !more => Choice::Fill,
        MessageDialogResult::Yes if standard && more => Choice::Fill,
        MessageDialogResult::No if standard && more => Choice::Next,
        _ => Choice::Cancel,
    }
}

pub(super) async fn autofill(
    view: &Webview,
    panel: PanelId,
    profile: ProfileId,
) -> Result<Option<super::Update>, String> {
    if MODES.lock().map_err(|_| PRIVATE)?.get(&panel) == Some(&Mode::Tools) {
        return Err(PRIVATE.into());
    }
    let url = view.url().map_err(|_| CHANGED)?;
    let origin = vault::origin(&url).ok_or(CHANGED)?;
    // Verify the live Browser profile before unlocking its vault. Verify again
    // after confirmation because the tab may have navigated in the meantime.
    #[cfg(not(target_os = "macos"))]
    if !super::fill::current(view, panel, profile, &url).await {
        return Err(CHANGED.into());
    }
    #[cfg(target_os = "macos")]
    {
        let (send, mut receive) = mpsc::channel(1);
        let expected = url.clone();
        view.with_webview(move |platform| {
            // SAFETY: Tauri provides this tab’s live WKWebView on the main thread.
            let native = unsafe { &*platform.inner().cast::<WKWebView>() };
            let _ = send.try_send(current(native, profile, &expected));
        })
        .map_err(|_| CHANGED)?;
        if !matches!(
            tokio::time::timeout(Duration::from_secs(5), receive.recv()).await,
            Ok(Some(true))
        ) {
            return Err(CHANGED.into());
        }
    }
    let site = origin.clone();
    let root = root(view)?;
    let entries = blocking(move || vault::matches(&root, profile, &site)).await?;
    let count = entries.len();
    for (index, login) in entries.into_iter().enumerate() {
        let more = index + 1 < count;
        let buttons = if !more {
            MessageButtons::OkCancelCustom("Fill login".into(), "Cancel".into())
        } else {
            MessageButtons::YesNoCancelCustom(
                "Fill login".into(),
                "Next account".into(),
                "Cancel".into(),
            )
        };
        let help = if cfg!(windows) && more {
            "\n\nChoose Yes to fill this account, No for the next account or Cancel to stop."
        } else {
            ""
        };
        let result = AsyncMessageDialog::new().set_parent(&view.window())
            .set_title(format!("Fill login on {origin}?"))
            .set_description(format!("Account: {}\n\nThis website will receive your login. Vis will not submit the form.{help}", login.username))
            .set_buttons(buttons).show().await;
        match prompt_choice(&result, more, STANDARD_RESPONSES) {
            Choice::Fill => {
                claim(panel, Mode::Login)?;
                // Keep the tab private even if the native callback times out after filling.
                #[cfg(target_os = "macos")]
                let error = fill(view, profile, url, origin, login).await.err();
                #[cfg(not(target_os = "macos"))]
                let error = super::fill::fill(view, panel, profile, url, origin, login)
                    .await
                    .err();
                return Ok(Some(super::Update::Protected { error }));
            }
            Choice::Next => continue,
            Choice::Cancel => break,
        }
    }
    Ok(None)
}

#[cfg(target_os = "macos")]
fn current(view: &WKWebView, profile: ProfileId, url: &Url) -> bool {
    if !objc2::available!(macos = 14.0) {
        return false;
    }
    // SAFETY: Called on the main thread with the live child WebKit view.
    unsafe {
        !view.isLoading()
            && view.hasOnlySecureContent()
            && !view.isHiddenOrHasHiddenAncestor()
            && view.window().is_some_and(|window| window.isKeyWindow())
            && view
                .configuration()
                .websiteDataStore()
                .identifier()
                .is_some_and(|id| id.as_bytes() == profile.0)
            && view
                .URL()
                .and_then(|u| u.absoluteString())
                .is_some_and(|address| address.to_string() == url.as_str())
    }
}

#[cfg(target_os = "macos")]
async fn fill(
    view: &Webview,
    profile: ProfileId,
    url: Url,
    origin: String,
    login: vault::Login,
) -> Result<(), String> {
    let (send, mut receive) = mpsc::channel(1);
    view.with_webview(move |platform| {
        let Some(main) = MainThreadMarker::new() else {
            return;
        };
        // SAFETY: Tauri supplies this tab's WKWebView for this main-thread callback.
        let native = unsafe { &*platform.inner().cast::<WKWebView>() };
        if !current(native, profile, &url) {
            return;
        }
        let complete = RcBlock::new(move |value: *mut AnyObject, error: *mut NSError| {
            // SAFETY: WebKit owns the callback value. Only accept a boolean result.
            let ok = error.is_null()
                && unsafe { value.as_ref() }
                    .and_then(|object| object.downcast_ref::<NSNumber>())
                    .is_some_and(|number| number.boolValue());
            let _ = send.try_send(ok);
        });
        let keys = ["site", "address", "login", "secret"].map(NSString::from_str);
        let values = [
            origin.as_str(),
            url.as_str(),
            &login.username,
            &login.password,
        ]
        .map(NSString::from_str);
        let args = NSDictionary::<NSString, AnyObject>::from_slices(
            &keys.each_ref().map(|key| &**key),
            &values.each_ref().map(|value| (**value).as_ref()),
        );
        // SAFETY: The static body runs in a separate main-frame world. WebKit copies
        // the block and the string arguments. No credentials in executable source.
        unsafe {
            let world = WKContentWorld::worldWithName(&NSString::from_str("Vis AutoFill"), main);
            native.callAsyncJavaScript_arguments_inFrame_inContentWorld_completionHandler(
                &NSString::from_str(include_str!("browser_autofill.js")),
                Some(&args),
                None,
                &world,
                Some(&complete),
            );
        }
    })
    .map_err(|_| CHANGED)?;
    match tokio::time::timeout(Duration::from_secs(5), receive.recv()).await {
        Ok(Some(true)) => Ok(()),
        Ok(Some(false)) => Err(FORM.into()),
        _ => Err(CHANGED.into()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn windows_and_gtk_prompts_require_the_expected_positive_button() {
        use MessageDialogResult::{Cancel, Custom, No, Ok, Yes};
        assert!(matches!(prompt_choice(&Ok, false, true), Choice::Fill));
        assert!(matches!(prompt_choice(&Yes, true, true), Choice::Fill));
        assert!(matches!(prompt_choice(&No, true, true), Choice::Next));
        assert!(matches!(prompt_choice(&Ok, false, false), Choice::Cancel));
        for (result, more) in [
            (Cancel, true),
            (Cancel, false),
            (Custom("Cancel".into()), true),
            (Ok, true),
            (Yes, false),
            (No, false),
        ] {
            assert!(matches!(prompt_choice(&result, more, true), Choice::Cancel));
        }
    }

    #[test]
    fn login_and_agent_are_exclusive_until_the_view_is_destroyed() {
        let tab = PanelId([123; 16]);
        let other = PanelId([124; 16]);
        claim(tab, Mode::Tools).unwrap();
        assert!(claim(tab, Mode::Login).is_err());
        claim(other, Mode::Login).unwrap();
        assert!(claim(other, Mode::Tools).is_err());
        closed(tab);
        claim(tab, Mode::Login).unwrap();
        closed(tab);
        closed(other);
    }
}
