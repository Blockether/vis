//! The record of the parts of a dev bundle: the commit that built the gateway
//! and the terminal client, and the wire protocol of each. `update --only`
//! reads it to keep one part and build the other.
use crate::{
    track::{self, Part, Protocol},
    ui::fail,
};
use serde_json::{Map, Value, json};
use std::{fs, io, path::Path};

/// The record in a dev bundle.
pub(crate) const FILE: &str = "parts.json";

/// One built part.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Built {
    pub(crate) commit: String,
    pub(crate) protocol: Protocol,
}

/// The protocol of `part` in the source checkout at `source`, from its contract.
/// None for a source without the contract.
pub(crate) fn from_source(source: &Path, part: Part) -> Option<Protocol> {
    let text = fs::read_to_string(source.join("contract/schema/gateway.json")).ok()?;
    let row: Value = serde_json::from_str(&text).ok()?;
    let handshake = row.get("$defs")?.get("handshake")?.get("properties")?;
    let constant = |key: &str| handshake.get(key)?.get("const")?.as_u64();
    let oldest_peer = match part {
        Part::Gateway => constant("min_client")?,
        Part::Tui => constant("min_gateway")?,
    };
    Some(Protocol {
        protocol: constant("protocol")?,
        oldest_peer,
    })
}

/// The recorded `part` of the bundle at `bundle`, or None.
pub(crate) fn read(bundle: &Path, part: Part) -> Option<Built> {
    let text = fs::read_to_string(bundle.join(FILE)).ok()?;
    let row: Value = serde_json::from_str(&text).ok()?;
    let row = row.get(part.name())?;
    let number = |key: &str| row.get(key)?.as_u64();
    Some(Built {
        commit: row.get("commit")?.as_str()?.to_owned(),
        protocol: Protocol {
            protocol: number("protocol")?,
            oldest_peer: number("oldest_peer")?,
        },
    })
}

/// Record the parts of the bundle at `bundle`. A part without a known protocol is left out.
pub(crate) fn write(bundle: &Path, gateway: Option<&Built>, tui: Option<&Built>) -> io::Result<()> {
    let mut out = Map::new();
    for (part, built) in [(Part::Gateway, gateway), (Part::Tui, tui)] {
        if let Some(built) = built {
            out.insert(
                part.name().to_owned(),
                json!({"commit": built.commit, "protocol": built.protocol.protocol,
                       "oldest_peer": built.protocol.oldest_peer}),
            );
        }
    }
    fs::write(
        bundle.join(FILE),
        serde_json::to_vec_pretty(&Value::Object(out))?,
    )
}

/// Stop before a build when the gateway and the terminal client could not talk.
pub(crate) fn check(gateway: Option<Protocol>, tui: Option<Protocol>) -> io::Result<()> {
    match (gateway, tui) {
        (Some(gateway), Some(tui)) if track::compatible(gateway, tui) => Ok(()),
        (Some(gateway), Some(tui)) => Err(fail(&[
            format!(
                "the gateway speaks protocol {} and needs a client of {} or newer; \
                 the terminal client speaks {} and needs a gateway of {} or newer",
                gateway.protocol, gateway.oldest_peer, tui.protocol, tui.oldest_peer
            ),
            "Build both parts: vis-agent update dev. The installation is unchanged.".to_owned(),
        ])),
        _ => Err(fail(&[
            "the protocol of a part is unknown, so --only cannot check that the parts can talk"
                .to_owned(),
            "Build both parts once: vis-agent update dev. The installation is unchanged."
                .to_owned(),
        ])),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn temp(name: &str) -> std::path::PathBuf {
        let dir = std::env::temp_dir().join(format!(
            "vis-parts-{name}-{}",
            crate::install::random_suffix()
        ));
        fs::create_dir_all(&dir).unwrap();
        dir
    }

    #[test]
    fn a_source_contract_gives_the_protocol_of_each_part() {
        let source = temp("source");
        fs::create_dir_all(source.join("contract/schema")).unwrap();
        fs::write(
            source.join("contract/schema/gateway.json"),
            r#"{"$defs":{"handshake":{"properties":{"protocol":{"const":25},
                "min_client":{"const":24},"min_gateway":{"const":23}}}}}"#,
        )
        .unwrap();
        let gateway = from_source(&source, Part::Gateway).unwrap();
        let tui = from_source(&source, Part::Tui).unwrap();
        assert_eq!((gateway.protocol, gateway.oldest_peer), (25, 24));
        assert_eq!((tui.protocol, tui.oldest_peer), (25, 23));
        assert!(from_source(&source.join("none"), Part::Gateway).is_none());
        fs::remove_dir_all(&source).unwrap();
    }

    #[test]
    fn a_bundle_record_round_trips_and_a_missing_part_reads_none() {
        let bundle = temp("bundle");
        let gateway = Built {
            commit: "a".repeat(40),
            protocol: Protocol {
                protocol: 24,
                oldest_peer: 24,
            },
        };
        write(&bundle, Some(&gateway), None).unwrap();
        assert_eq!(read(&bundle, Part::Gateway), Some(gateway));
        assert_eq!(read(&bundle, Part::Tui), None);
        fs::remove_dir_all(&bundle).unwrap();
    }

    #[test]
    fn only_a_known_matching_pair_passes() {
        let at = |protocol, oldest_peer| Protocol {
            protocol,
            oldest_peer,
        };
        assert!(check(Some(at(24, 24)), Some(at(24, 24))).is_ok());
        assert!(check(Some(at(25, 25)), Some(at(24, 24))).is_err());
        assert!(check(None, Some(at(24, 24))).is_err());
        assert!(check(Some(at(24, 24)), None).is_err());
    }
}
