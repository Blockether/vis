//! Browser menu operations in WebKit. Only the shell can request them.
use super::PanelId;
use block2::RcBlock;
use objc2::{MainThreadMarker, rc::Retained};
use objc2_foundation::{NSDate, NSString, NSUUID};
use objc2_web_kit::{WKFindConfiguration, WKFindResult, WKWebView, WKWebsiteDataStore};
use std::{path::Path, process::Command, ptr::NonNull, time::Duration};
use tauri::Webview;
use tokio::sync::mpsc;

fn valid_query(text: &str) -> bool {
    !text.is_empty() && text.len() <= 4096 && !text.contains('\0')
}

pub(super) enum Search {
    Text { text: String, backwards: bool },
    Stop,
}

impl Search {
    fn query(&self) -> Retained<NSString> {
        match self {
            Self::Text { text, .. } => NSString::from_str(text),
            // WebKit ignores empty queries. Clearing the DOM selection leaves its yellow
            // marker in snapshots. A fresh no-match search clears both without scrolling.
            Self::Stop => NSUUID::UUID().UUIDString(),
        }
    }

    fn wraps(&self) -> bool {
        matches!(self, Self::Text { .. })
    }
}

pub(super) async fn find(view: &Webview, search: Search) -> Result<bool, String> {
    if matches!(&search, Search::Text { text, .. } if !valid_query(text)) {
        return Err("Enter a shorter search term.".into());
    }
    let (send, mut receive) = mpsc::channel(1);
    view.with_webview(move |platform| {
        let Some(main) = MainThreadMarker::new() else {
            return;
        };
        let found = RcBlock::new(move |result: NonNull<WKFindResult>| {
            // SAFETY: WebKit owns this result throughout the completion callback.
            let _ = send.try_send(unsafe { result.as_ref().matchFound() });
        });
        // SAFETY: Tauri supplies this tab's WKWebView on the main thread.
        // WebKit copies the completion block. The query stays a literal NSString.
        unsafe {
            let native = &*platform.inner().cast::<WKWebView>();
            let config = WKFindConfiguration::new(main);
            config.setBackwards(matches!(
                search,
                Search::Text {
                    backwards: true,
                    ..
                }
            ));
            config.setWraps(search.wraps());
            config.setCaseSensitive(false);
            native.findString_withConfiguration_completionHandler(
                &search.query(),
                Some(&config),
                &found,
            );
        }
    })
    .map_err(|error| error.to_string())?;
    tokio::time::timeout(Duration::from_secs(5), receive.recv())
        .await
        .map_err(|_| "Search timed out.")?
        .ok_or_else(|| "Browser closed.".into())
}

// DesktopPage assigns every Browser tab a UUID v4. Its webview may be detached
// while showing the start page. Never fall back to the shell's default store.
fn profile_id(panel: PanelId) -> Result<Retained<NSUUID>, &'static str> {
    if panel.0[6] & 0xf0 != 0x40 || panel.0[8] & 0xc0 != 0x80 {
        return Err("Select a Browser tab first.");
    }
    Ok(NSUUID::from_bytes(panel.0))
}

pub(super) async fn clear_data(owner: &Webview, panel: PanelId) -> Result<(), String> {
    if !objc2::available!(macos = 14.0) {
        return Err("Clearing Browser data requires macOS 14 or later.".into());
    }
    let (send, mut receive) = mpsc::channel(1);
    owner
        .run_on_main_thread(move || {
            let Some(main) = MainThreadMarker::new() else {
                return;
            };
            let id = match profile_id(panel) {
                Ok(id) => id,
                Err(message) => {
                    let _ = send.try_send(Err(message));
                    return;
                }
            };
            let complete = RcBlock::new(move || {
                let _ = send.try_send(Ok(()));
            });
            // SAFETY: macOS 14+, main thread, nonzero named store matching data_store_identifier.
            // The API copies the completion block and never returns site data to Vis.
            unsafe {
                let store = WKWebsiteDataStore::dataStoreForIdentifier(&id, main);
                let types = WKWebsiteDataStore::allWebsiteDataTypes(main);
                store.removeDataOfTypes_modifiedSince_completionHandler(
                    &types,
                    &NSDate::distantPast(),
                    &complete,
                );
            }
        })
        .map_err(|error| error.to_string())?;
    tokio::time::timeout(Duration::from_secs(20), receive.recv())
        .await
        .map_err(|_| "Clearing Browser data timed out.")?
        .ok_or("Browser closed.")?
        .map_err(str::to_owned)
}

pub(super) enum SystemPanel {
    Passwords,
    Autofill,
}

pub(super) fn open(panel: SystemPanel) -> Result<(), String> {
    const PASSWORDS: &str = "/System/Applications/Passwords.app";
    // macOS 14 keeps passwords in System Settings. Later releases have a separate app.
    let target = match panel {
        SystemPanel::Passwords if Path::new(PASSWORDS).is_dir() => PASSWORDS,
        SystemPanel::Autofill | SystemPanel::Passwords => {
            "x-apple.systempreferences:com.apple.Passwords-Settings.extension"
        }
    };
    if Command::new("/usr/bin/open")
        .arg(target)
        .status()
        .is_ok_and(|status| status.success())
    {
        return Ok(());
    }
    Err("Open AutoFill & Passwords in System Settings.".into())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn clearing_data_requires_a_specific_browser_profile() {
        assert!(profile_id(PanelId([0; 16])).is_err());
        assert!(profile_id(PanelId([1; 16])).is_err());
        let mut bytes = [1; 16];
        bytes[6] = 0x43;
        bytes[8] = 0x81;
        let id = profile_id(PanelId(bytes)).unwrap();
        assert_eq!(id.as_bytes(), bytes);
    }

    #[test]
    fn find_requires_a_short_literal_query() {
        assert!(valid_query("Å ä \" ⌘"));
        assert!(!valid_query(""));
        assert!(!valid_query("a\0b"));
        assert!(!valid_query(&"a".repeat(4097)));
    }

    #[test]
    fn stopping_find_always_issues_a_fresh_nonempty_query() {
        let first = Search::Stop.query();
        let second = Search::Stop.query();
        assert_ne!(first, second);
        assert!(first.length() > 0);
        assert!(!Search::Stop.wraps());
        assert!(
            Search::Text {
                text: "Warehouse".into(),
                backwards: true
            }
            .wraps()
        );
    }
}
