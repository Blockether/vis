//! Select the native session wire after package review, before any worker starts.

use super::Package;
use std::{io, path::Path};
use vis_contract::{
    package::{Descriptor, Role},
    session_peer::PROTOCOL,
};

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
pub(super) mod live;

pub(super) fn available(descriptor: &Descriptor) -> bool {
    cfg!(any(target_os = "macos", target_os = "linux", windows))
        && descriptor.descriptor_version == 3
        && descriptor.protocol_for(Role::Session) == Some(PROTOCOL)
        && vis_contract::package::Target::host().is_some_and(|target| {
            !descriptor
                .platforms
                .as_ref()
                .and_then(|platforms| platforms.get(target.wire()))
                .and_then(|platform| platform.unavailable.as_ref())
                .is_some_and(|ops| ops.contains(&vis_contract::package::PackageOperation::Session))
        })
}

pub(super) fn review(package: &Package, store: &Path) -> io::Result<()> {
    let descriptor = package.descriptor();
    if !available(descriptor) {
        return Err(io::Error::new(
            io::ErrorKind::Unsupported,
            "The session protocol is not supported on this platform.",
        ));
    }
    package.review(store)?;
    Ok(())
}

/// Check both the JSON shape and the byte limits of a decoded session frame.
#[cfg(test)]
fn validate_frame(definition: Option<&str>, frame: &serde_json::Value) -> Result<(), String> {
    const SCHEMA: &str = "runtime-session";
    if let Some(definition) = definition {
        vis_testkit::validate_schema(SCHEMA, definition, frame)?;
    } else {
        vis_testkit::validate_root_schema(SCHEMA, frame)?;
    }
    let text = frame.get("text").and_then(serde_json::Value::as_str);
    let most = vis_contract::session_peer::Limits::MAX.output_event_bytes;
    if text.is_some_and(|text| text.len() > most) {
        return Err("The text of the output is too long.".into());
    }
    Ok(())
}

#[cfg(test)]
mod tests;
