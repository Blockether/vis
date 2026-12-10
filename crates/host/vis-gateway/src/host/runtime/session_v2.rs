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
    // Review checks the digest of the package including the descriptor read by
    // Package::read_at. A failed pin never falls back to another wire or role.
    if let Some(pin) = pin {
        admit_pin(package, store, pin, migrate)?;
    } else {
        package.review(store)?;
    }
    match (package.descriptor().protocol_for(Role::Session), gate) {
        (Some(PROTOCOL_VERSION), _) => Ok(Wire::V1),
        #[cfg(test)]
        (Some(2), Gate::FakePeer) => Ok(Wire::V2),
        _ => Err(disabled()),
    }
}

fn disabled() -> io::Error {
    io::Error::new(
        io::ErrorKind::Unsupported,
        "The session worker wire is not enabled.",
    )
}

/// Admit an already decoded hello reply. Phase 1 will own framing and the real transport.
#[cfg(test)]
fn negotiate(
    descriptor: &Descriptor,
    offer: &serde_json::Value,
    peer: impl FnOnce(&serde_json::Value) -> serde_json::Value,
) -> Result<serde_json::Value, String> {
    use vis_guest::runtime::package::State;
    use vis_testkit::validate_schema;

    let session = descriptor.session.as_ref().ok_or("Missing session role.")?;
    let State::Stored {
        format_id,
        format_version,
        ..
    } = &session.state
    else {
        return Err("Missing reviewed codec.".into());
    };
    validate_schema("runtime-session-v2", "hello", offer)?;
    let reply = peer(offer);
    validate_schema("runtime-session-v2", "hello_reply", &reply)?;
    let selected = &reply["value"];
    let features = selected["features"].as_array().ok_or("Missing features.")?;
    let offered = offer["features"]
        .as_array()
        .ok_or("Missing offered features.")?;
    let limits = selected["limits"].as_object().ok_or("Missing limits.")?;
    if reply["id"] != offer["id"]
        || selected["codec"]["id"] != format_id.as_str()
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
