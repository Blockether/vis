//! Capture a single WKWebView. Neither the host window nor another tab is in the image.
use block2::RcBlock;
use objc2::{AnyThread, MainThreadMarker};
use objc2_app_kit::{NSBitmapImageFileType, NSBitmapImageRep, NSImage};
use objc2_foundation::{NSData, NSDataBase64EncodingOptions, NSDictionary, NSError, NSNumber};
use objc2_web_kit::{WKSnapshotConfiguration, WKWebView};
use std::time::Duration;
use tokio::sync::mpsc;

const LIMIT: usize = 2 * 1024 * 1024;
const MAX_EDGE: f64 = 1440.0;
const UNAVAILABLE: &str = "The Browser tab is not visible.";
const FAILED: &str = "Could not capture the Browser tab.";

// WebKit takes the requested width in points, but returns pixels at screen scale.
fn snapshot_width(width: f64, height: f64, scale: f64) -> Option<f64> {
    if [width, height, scale]
        .iter()
        .any(|v| !v.is_finite() || *v <= 0.0)
    {
        return None;
    }
    let factor = (MAX_EDGE / scale / width.max(height)).min(1.0);
    Some(width * factor)
}

fn encode(png: &NSData) -> Result<String, &'static str> {
    if png.length() == 0 {
        return Err(FAILED);
    }
    if png.length() > LIMIT {
        return Err("The screenshot exceeds 2 MiB. Reduce the viewport and try again.");
    }
    let data = png.base64EncodedStringWithOptions(NSDataBase64EncodingOptions::empty());
    Ok(format!("data:image/png;base64,{data}"))
}

type Output<T> = fn(&NSData) -> Result<T, &'static str>;

fn png<T>(image: &NSImage, output: Output<T>) -> Result<T, &'static str> {
    // A WKWebView snapshot can have a non-bitmap image representation.
    // SAFETY: No custom drawing rectangle, context or hints are provided.
    let cg_image =
        unsafe { image.CGImageForProposedRect_context_hints(std::ptr::null_mut(), None, None) }
            .ok_or(FAILED)?;
    let bitmap = NSBitmapImageRep::initWithCGImage(NSBitmapImageRep::alloc(), &cg_image);
    // SAFETY: An empty dictionary contains no invalid format-specific properties.
    let bytes = unsafe {
        bitmap.representationUsingType_properties(NSBitmapImageFileType::PNG, &NSDictionary::new())
    };
    output(
        bytes
            .as_deref()
            .filter(|data| data.length() > 0)
            .ok_or(FAILED)?,
    )
}

fn capture<T: Send + 'static>(
    view: &WKWebView,
    main: MainThreadMarker,
    reply: mpsc::Sender<Result<T, &'static str>>,
    output: Output<T>,
) -> Result<(), &'static str> {
    let window = view.window().ok_or(UNAVAILABLE)?;
    if view.isHiddenOrHasHiddenAncestor() || !window.isVisible() || window.isMiniaturized() {
        return Err(UNAVAILABLE);
    }
    let size = view.bounds().size;
    let width =
        snapshot_width(size.width, size.height, window.backingScaleFactor()).ok_or(UNAVAILABLE)?;
    let complete = RcBlock::new(move |image: *mut NSImage, error: *mut NSError| {
        if reply.is_closed() {
            return;
        }
        // SAFETY: WebKit keeps both arguments alive through its completion callback.
        let result = if error.is_null() {
            unsafe { image.as_ref() }
                .ok_or(FAILED)
                .and_then(|image| png(image, output))
        } else {
            Err(FAILED)
        };
        let _ = reply.try_send(result);
    });
    // SAFETY: The view and configuration live on the main thread. WebKit copies the block.
    unsafe {
        let config = WKSnapshotConfiguration::new(main);
        config.setSnapshotWidth(Some(&NSNumber::new_f64(width)));
        view.takeSnapshotWithConfiguration_completionHandler(Some(&config), &complete);
    }
    Ok(())
}

async fn snapshot<T: Send + 'static>(
    view: &tauri::Webview,
    output: Output<T>,
) -> Result<T, String> {
    let (reply, mut answer) = mpsc::channel(1);
    view.with_webview(move |platform| {
        let result = MainThreadMarker::new().ok_or(FAILED).and_then(|main| {
            // SAFETY: Tauri supplies this tab's WKWebView for the duration of this main-thread call.
            let native = unsafe { &*platform.inner().cast::<WKWebView>() };
            capture(native, main, reply.clone(), output)
        });
        if let Err(message) = result {
            let _ = reply.try_send(Err(message));
        }
    })
    .map_err(|error| error.to_string())?;
    tokio::time::timeout(Duration::from_secs(4), answer.recv())
        .await
        .map_err(|_| "The screenshot timed out.")?
        .ok_or(FAILED)?
        .map_err(str::to_owned)
}

pub(super) async fn screenshot(view: &tauri::Webview) -> Result<String, String> {
    snapshot(view, encode).await
}

// Keep PNG bytes native for a manual save. Only the download metadata goes to the shell.
pub(super) async fn file_bytes(view: &tauri::Webview) -> Result<Vec<u8>, String> {
    snapshot(view, |data| Ok(data.to_vec())).await
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn both_pixel_dimensions_are_capped() {
        assert_eq!(snapshot_width(480.0, 650.0, 2.0), Some(480.0));
        assert_eq!(snapshot_width(2000.0, 1200.0, 2.0), Some(720.0));
        assert_eq!(snapshot_width(500.0, 2000.0, 2.0), Some(180.0));
        assert_eq!(snapshot_width(0.0, 1200.0, 2.0), None);
    }

    #[test]
    fn only_a_bounded_image_is_delivered() {
        assert!(encode(&NSData::new()).is_err());
        assert!(encode(&NSData::with_bytes(&vec![0; LIMIT + 1])).is_err());
        assert_eq!(
            encode(&NSData::with_bytes(b"PNG")).unwrap(),
            "data:image/png;base64,UE5H"
        );
    }
}
