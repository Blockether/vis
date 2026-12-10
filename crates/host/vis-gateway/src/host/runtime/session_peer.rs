//! Select the native session wire after package review, before any worker starts.

use super::{Package, admit_pin};
use std::{io, path::Path};
use vis_guest::runtime::{Descriptor, PROTOCOL_VERSION, Role};

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
pub(super) mod live;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Wire {
    Worker,
    Peer,
}

pub(super) const PEER_PROTOCOL: u8 = 2;

pub(super) const fn supports_protocol(protocol: u8) -> bool {
    protocol == PROTOCOL_VERSION
        || (protocol == PEER_PROTOCOL
            && cfg!(any(target_os = "macos", target_os = "linux", windows)))
}

fn wire(descriptor: &Descriptor) -> io::Result<Wire> {
    match descriptor.protocol_for(Role::Session) {
        Some(PROTOCOL_VERSION) => Ok(Wire::Worker),
        Some(protocol @ PEER_PROTOCOL)
            if descriptor.descriptor_version == 3
                && supports_protocol(protocol)
                && !unqualified_interpreter(descriptor) =>
        {
            Ok(Wire::Peer)
        }
        _ => Err(io::Error::new(
            io::ErrorKind::Unsupported,
            "The session protocol is not supported on this platform.",
        )),
    }
}

fn unqualified_interpreter(descriptor: &Descriptor) -> bool {
    // This Windows build of the system interpreter is x64 only.
    cfg!(all(windows, not(target_arch = "x86_64")))
        && descriptor
            .interpreter
            .as_ref()
            .is_some_and(|spec| spec.token == super::interpreter::BB_TOKEN)
}

pub(super) fn available(descriptor: &Descriptor) -> bool {
    wire(descriptor).is_ok()
}

pub(super) fn reviewed_wire(
    package: &Package,
    store: &Path,
    pin: Option<&str>,
    migrate: bool,
) -> io::Result<Wire> {
    let descriptor = package.descriptor();
    let selected = wire(descriptor)?;
    if selected == Wire::Peer {
        if migrate {
            return Err(io::Error::other(
                "Session peer state requires an approved conversion.",
            ));
        }
        let digest = package.reviewed_digest(store)?;
        let expected = (descriptor.version.as_str(), digest.as_str());
        if pin.is_some_and(|pin| pin.split_once('/') != Some(expected)) {
            return Err(io::Error::other(
                "The session pin does not match the reviewed release.",
            ));
        }
    } else if let Some(pin) = pin {
        admit_pin(package, store, pin, migrate)?;
    } else {
        package.review(store)?;
    }
    Ok(selected)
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
    vis_guest::runtime::session_peer::validate_frame_limits(frame).map_err(str::to_owned)
}

/// Admit an already decoded hello reply. Phase 1 will own framing and the real transport.
#[cfg(test)]
fn negotiate(
    descriptor: &Descriptor,
    offer: &serde_json::Value,
    peer: impl FnOnce(&serde_json::Value) -> serde_json::Value,
) -> Result<serde_json::Value, String> {
    use vis_guest::runtime::package::State;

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
