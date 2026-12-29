//! Explicit host opt-in. A listed sender still needs a live Send grant.
mod disk;
#[cfg(test)]
mod tests;

use super::Invalid;
use hyper::http::uri::Authority;
use serde::{Deserialize, Deserializer, de};
use std::{
    collections::BTreeSet,
    marker::PhantomData,
    net::{Ipv4Addr, Ipv6Addr},
    path::Path,
};
use vis_codec::id::SharedSpaceId;

const MAX_BYTES: usize = 128 * 1024;
const MAX_ASSIGNMENTS: usize = 128;
const MAX_SEND: usize = 256;

pub(crate) struct Config {
    pub(crate) origin: String,
    pub(crate) assignments: Vec<Assignment>,
}

pub(crate) struct Assignment {
    pub(crate) session: String,
    pub(crate) alias: String,
    pub(crate) provider: String,
    pub(crate) model: String,
    pub(crate) send: Vec<Sender>,
}

pub(crate) struct Sender {
    pub(crate) space: SharedSpaceId,
    pub(crate) human: [u8; 32],
}

impl Config {
    /// A missing file in a valid private root is the only absent configuration.
    pub(crate) fn load(root: &Path) -> Result<Option<Self>, Invalid> {
        disk::read(root)?.as_deref().map(Self::parse).transpose()
    }

    fn parse(bytes: &[u8]) -> Result<Self, Invalid> {
        let Object(Raw {
            origin,
            assignments,
        }) = serde_json::from_slice(bytes).map_err(|_| Invalid)?;
        if !canonical_origin(&origin) || assignments.len() > MAX_ASSIGNMENTS {
            return Err(Invalid);
        }
        let mut sessions = BTreeSet::new();
        let mut aliases = BTreeSet::new();
        let assignments = assignments
            .into_iter()
            .map(|Object(row)| {
                let assignment = row.validate()?;
                if !sessions.insert(assignment.session.clone())
                    || assignment
                        .send
                        .iter()
                        .map(|s| s.space.to_bytes())
                        .collect::<BTreeSet<_>>()
                        .into_iter()
                        .any(|room| !aliases.insert((room, assignment.alias.to_ascii_lowercase())))
                {
                    return Err(Invalid);
                }
                Ok(assignment)
            })
            .collect::<Result<_, _>>()?;
        Ok(Self {
            origin,
            assignments,
        })
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Raw {
    origin: String,
    assignments: Vec<Object<RawAssignment>>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawAssignment {
    session: String,
    alias: String,
    provider: String,
    model: String,
    send: Vec<Object<RawSender>>,
}

impl RawAssignment {
    fn validate(self) -> Result<Assignment, Invalid> {
        let Self {
            session,
            alias,
            provider,
            model,
            send,
        } = self;
        if !identifier(&session, 128, b"-_.:")
            || !identifier(&alias, 48, b"-_")
            || !identifier(&provider, 64, b"-_.")
            || !identifier(&model, 256, b"-_.:/@+")
            || send.len() > MAX_SEND
        {
            return Err(Invalid);
        }
        let mut pairs = BTreeSet::new();
        let send = send
            .into_iter()
            .map(|Object(row)| {
                let space = SharedSpaceId::parse(&row.space).ok_or(Invalid)?;
                let human = human_id(&row.human).ok_or(Invalid)?;
                if !pairs.insert((space.to_bytes(), human)) {
                    return Err(Invalid);
                }
                Ok(Sender { space, human })
            })
            .collect::<Result<_, _>>()?;
        Ok(Assignment {
            session,
            alias,
            provider,
            model,
            send,
        })
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawSender {
    space: String,
    human: String,
}

// Serde's derived struct decoder also accepts positional arrays. Only admit maps.
struct Object<T>(T);

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Object<T> {
    fn deserialize<D: Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        struct Map<T>(PhantomData<T>);
        impl<'de, T: Deserialize<'de>> de::Visitor<'de> for Map<T> {
            type Value = Object<T>;

            fn expecting(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                out.write_str("a config object")
            }

            fn visit_map<A: de::MapAccess<'de>>(self, map: A) -> Result<Self::Value, A::Error> {
                T::deserialize(de::value::MapAccessDeserializer::new(map)).map(Object)
            }
        }
        input.deserialize_map(Map(PhantomData))
    }
}

fn identifier(text: &str, max: usize, punctuation: &[u8]) -> bool {
    (1..=max).contains(&text.len())
        && text
            .bytes()
            .enumerate()
            .all(|(i, b)| b.is_ascii_alphanumeric() || i > 0 && punctuation.contains(&b))
}

fn human_id(text: &str) -> Option<[u8; 32]> {
    fn digit(b: u8) -> Option<u8> {
        match b {
            b'0'..=b'9' => Some(b - b'0'),
            b'a'..=b'f' => Some(b - b'a' + 10),
            _ => None,
        }
    }
    let mut id = [0; 32];
    if text.len() != 2 * id.len() {
        return None;
    }
    for (out, [hi, lo]) in id.iter_mut().zip(text.as_bytes().as_chunks::<2>().0) {
        *out = digit(*hi)? << 4 | digit(*lo)?;
    }
    Some(id)
}

pub(super) fn canonical_origin(text: &str) -> bool {
    let Some(address) = text.strip_prefix("https://").filter(|s| s.len() <= 261) else {
        return false;
    };
    let Ok(authority) = address.parse::<Authority>() else {
        return false;
    };
    let host = authority.host();
    let Some(port) = address.strip_prefix(host) else {
        return false;
    };
    let canonical_port = port.is_empty()
        || authority
            .port_u16()
            .is_some_and(|number| number != 0 && number != 443 && port == format!(":{number}"));
    canonical_port && canonical_host(host)
}

fn canonical_host(host: &str) -> bool {
    if let Some(ip) = host.strip_prefix('[').and_then(|s| s.strip_suffix(']')) {
        return ip.parse::<Ipv6Addr>().is_ok_and(|addr| {
            // Browser origins serialize mapped IPv4 addresses with hexadecimal segments.
            let canonical = addr.to_ipv4_mapped().map_or_else(
                || addr.to_string(),
                |_| {
                    let [.., hi, lo] = addr.segments();
                    format!("::ffff:{hi:x}:{lo:x}")
                },
            );
            ip == canonical
        });
    }
    if let Ok(ip) = host.parse::<Ipv4Addr>() {
        return host == ip.to_string();
    }
    let Some(last) = host.rsplit('.').next() else {
        return false;
    };
    // Browsers interpret numeric final labels as IPv4, including short and hex forms.
    host.len() <= 253
        && !last.bytes().all(|b| b.is_ascii_digit())
        && !last
            .strip_prefix("0x")
            .is_some_and(|s| s.bytes().all(|b| b.is_ascii_hexdigit()))
        && host.split('.').all(|label| {
            (1..=63).contains(&label.len())
                && !label.starts_with('-')
                && !label.ends_with('-')
                && label
                    .bytes()
                    .all(|b| matches!(b, b'a'..=b'z' | b'0'..=b'9' | b'-'))
        })
}
