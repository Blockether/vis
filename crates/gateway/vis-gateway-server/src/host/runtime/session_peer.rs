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
        && vis_tools::worker::host::Target::host().is_some_and(|target| {
            !descriptor
                .platforms
                .as_ref()
                .and_then(|platforms| platforms.get(target.tag()))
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

/// Check the hello negotiation independently of the transport.
#[cfg(test)]
fn negotiate(
    descriptor: &Descriptor,
    offer: &serde_json::Value,
    peer: impl FnOnce(&serde_json::Value) -> serde_json::Value,
) -> Result<serde_json::Value, String> {
    use vis_contract::package::State;

    let session = descriptor.session.as_ref().ok_or("Missing session role.")?;
    let State::Stored {
        format_id,
        format_version,
        ..
    } = &session.state
    else {
        return Err("Missing reviewed codec.".into());
    };
    validate_frame(Some("hello"), offer)?;
    let reply = peer(offer);
    if reply["id"] != offer["id"] {
        return Err("The session peer hello reply ID does not match the offer.".into());
    }
    if let Some(error) = reply.get("error") {
        validate_frame(Some("error_reply"), &reply)?;
        let code = error["code"].as_str().ok_or("Missing refusal code.")?;
        let message = error["message"]
            .as_str()
            .ok_or("Missing refusal message.")?;
        return Err(format!("Session peer hello refused ({code}): {message}"));
    }
    validate_frame(Some("hello_reply"), &reply)?;
    let selected = &reply["value"];
    let features = selected["features"].as_array().ok_or("Missing features.")?;
    let offered = offer["features"]
        .as_array()
        .ok_or("Missing offered features.")?;
    let limits = selected["limits"].as_object().ok_or("Missing limits.")?;
    if selected["codec"]["id"] != format_id.as_str()
        || selected["codec"]["version"] != *format_version
        || !features.iter().all(|feature| offered.contains(feature))
        || !session
            .required_features
            .iter()
            .flatten()
            .all(|feature| features.iter().any(|value| value == feature.as_str()))
        || !limits.iter().all(|(name, limit)| {
            limit
                .as_u64()
                .zip(offer["limits"][name].as_u64())
                .is_some_and(|(selected, offered)| selected <= offered)
        })
    {
        return Err("The session peer hello does not match the reviewed package or offer.".into());
    }
    Ok(selected.clone())
}

#[cfg(test)]
mod tests;
