//! Select the native session wire after package review, before any worker starts.

use super::{Package, admit_pin};
use std::{io, path::Path};
use vis_guest::runtime::{Descriptor, PROTOCOL_VERSION, Role};

#[derive(Clone, Copy)]
pub(super) enum Gate {
    Off,
    #[cfg(test)]
    FakePeer,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Wire {
    V1,
    #[cfg(test)]
    V2,
}

impl Wire {
    pub(super) fn require_v1(self) -> io::Result<()> {
        if self == Self::V1 {
            Ok(())
        } else {
            Err(disabled())
        }
    }
}

/// The production host only advertises native session v1 in this phase.
pub(super) fn available(descriptor: &Descriptor) -> bool {
    descriptor.protocol_for(Role::Session) == Some(PROTOCOL_VERSION)
}

pub(super) fn reviewed_wire(
    package: &Package,
    store: &Path,
    pin: Option<&str>,
    migrate: bool,
    gate: Gate,
) -> io::Result<Wire> {
    let descriptor = package.descriptor();
    match (descriptor.protocol_for(Role::Session), gate) {
        (Some(PROTOCOL_VERSION), _) => {
            if let Some(pin) = pin {
                admit_pin(package, store, pin, migrate)?;
            } else {
                package.review(store)?;
            }
            Ok(Wire::V1)
        }
        #[cfg(test)]
        (Some(2), Gate::FakePeer) => {
            let digest = package.reviewed_digest(store)?;
            let expected = (descriptor.version.as_str(), digest.as_str());
            if pin.is_some_and(|pin| pin.split_once('/') != Some(expected)) {
                return Err(io::Error::other(
                    "Session v2 pin does not match the reviewed release.",
                ));
            }
            Ok(Wire::V2)
        }
        _ => Err(disabled()),
    }
}

fn disabled() -> io::Error {
    io::Error::new(
        io::ErrorKind::Unsupported,
        "The session worker wire is not enabled.",
    )
}

/// Check both the JSON shape and the byte limits of a decoded v2 frame.
#[cfg(test)]
fn validate_frame(definition: Option<&str>, frame: &serde_json::Value) -> Result<(), String> {
    const SCHEMA: &str = "runtime-session-v2";
    if let Some(definition) = definition {
        vis_testkit::validate_schema(SCHEMA, definition, frame)?;
    } else {
        vis_testkit::validate_root_schema(SCHEMA, frame)?;
    }
    vis_guest::runtime::session_v2::validate_frame_limits(frame).map_err(str::to_owned)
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
        return Err("The session v2 hello reply ID does not match the offer.".into());
    }
    if let Some(error) = reply.get("error") {
        validate_frame(Some("error_reply"), &reply)?;
        let code = error["code"].as_str().ok_or("Missing refusal code.")?;
        let message = error["message"]
            .as_str()
            .ok_or("Missing refusal message.")?;
        return Err(format!("Session v2 hello refused ({code}): {message}"));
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
        return Err("The session v2 hello does not match the reviewed package or offer.".into());
    }
    Ok(selected.clone())
}

#[cfg(test)]
mod tests;
