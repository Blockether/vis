//! Incoming, user-authorized Apple Credential Exchange. The token stays in Swift.
use super::vault::Incoming;
use block2::RcBlock;
use objc2::{
    msg_send,
    runtime::{AnyClass, AnyObject, Bool},
};
use objc2_foundation::{NSBundle, NSData, NSString};
use std::time::Duration;
use tauri::Webview;
use tokio::sync::mpsc;
use zeroize::Zeroizing;

const UNAVAILABLE: &str = "Direct transfer needs macOS 26 and a signed Vis credential provider.";
const FAILED: &str = "Could not receive passwords. Start a new transfer in Vis.";
const LIMIT: usize = 16 * 1024 * 1024;

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Transfer {
    pub logins: Vec<Incoming>,
    pub skipped: usize,
}

// A plain desktop build never looks for plug-ins. The signed, hardened host
// loads only the Swift receiver sealed inside its own application bundle.
fn receiver() -> Option<&'static AnyClass> {
    if option_env!("VIS_EXCHANGE_BUILT") != Some("yes") || !objc2::available!(macos = 26.0) {
        return None;
    }
    let dir = NSBundle::mainBundle().builtInPlugInsPath()?;
    let bundle =
        NSBundle::bundleWithPath(&NSString::from_str(&format!("{dir}/VisExchange.bundle")))?;
    let class = bundle.principalClass()?;
    if class.name().to_bytes() != b"VisCredentialReceiver" {
        return None;
    }
    // SAFETY: This selector is defined by the signed VisCredentialReceiver class.
    let ready: Bool = unsafe { msg_send![class, isAvailable] };
    ready.as_bool().then_some(class)
}

pub(super) fn available() -> bool {
    receiver().is_some()
}

fn decode(bytes: &[u8]) -> Result<Transfer, &'static str> {
    if bytes.len() > LIMIT {
        return Err(FAILED);
    }
    serde_json::from_slice(bytes).map_err(|_| FAILED)
}

pub(super) async fn receive(owner: &Webview) -> Result<Option<Transfer>, String> {
    let (send, mut receive) = mpsc::channel(1);
    // Focus can change between the user's click and the main-thread callback.
    let window = owner.window();
    owner
        .run_on_main_thread(move || {
            let Some(class) = receiver() else {
                let _ = send.try_send(Err(UNAVAILABLE));
                return;
            };
            let Ok(parent) = window.ns_window() else {
                let _ = send.try_send(Err(FAILED));
                return;
            };
            let complete = RcBlock::new(move |data: *mut NSData, status: isize| {
                let result = match status {
                    0 => Ok(None),
                    // SAFETY: The Swift receiver retains its immutable NSData during the callback.
                    1 => unsafe { data.as_ref() }
                        .filter(|data| data.len() <= LIMIT)
                        .map(|data| Some(Zeroizing::new(data.to_vec())))
                        .ok_or(FAILED),
                    _ => Err(FAILED),
                };
                let _ = send.try_send(result);
            });
            // SAFETY: Tauri returns the owner's NSWindow on the main thread.
            // The receiver retains it and copies the (NSData?, NSInteger) block.
            unsafe {
                let _: () = msg_send![class, receiveInWindow: parent.cast::<AnyObject>(), completion: &*complete];
            }
        })
        .map_err(|_| UNAVAILABLE)?;
    let data = tokio::time::timeout(Duration::from_secs(130), receive.recv())
        .await
        .map_err(|_| FAILED)?
        .ok_or(FAILED)??;
    data.map(|bytes| decode(&bytes))
        .transpose()
        .map_err(String::from)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn rejects_other_payloads_without_echoing_data() {
        for data in [
            br#"{"logins":[{"password":"placeholder"}],"skipped":0}"#.as_slice(),
            br#"{"logins":[],"skipped":0,"notes":"placeholder"}"#,
        ] {
            assert_eq!(decode(data).err(), Some(FAILED));
        }
        let transfer = decode(br#"{"logins":[{"url":"https://test.invalid","username":"u","password":"placeholder"}],"skipped":2}"#).unwrap();
        assert_eq!((transfer.logins.len(), transfer.skipped), (1, 2));
    }
}
