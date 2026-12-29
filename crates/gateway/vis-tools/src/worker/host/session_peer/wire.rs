//! Strict NDJSON for one native session generation.

use serde::{
    Deserialize, Serialize,
    de::{self, DeserializeSeed, MapAccess, SeqAccess, Visitor},
};
use serde_json::{Map, Value, map::Entry};
use std::{
    fmt,
    io::{self, BufRead},
};
use vis_contract::session_peer::{Limits, Numbered, Request, is_id};

pub(super) fn invalid(reason: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, reason)
}

/// The frame has another shape than the contract says.
pub(super) fn violation() -> io::Error {
    invalid("session frame violates the wire contract")
}

/// Give the next line to `decode`, with the heap that it can take.
pub(super) fn read<T>(
    input: &mut impl BufRead,
    limits: Limits,
    decode: impl FnOnce(&[u8], usize) -> io::Result<T>,
) -> io::Result<T> {
    let mut line = Vec::new();
    let cap = limits.frame_bytes.min(limits.inbound_work_bytes / 2);
    loop {
        let chunk = input.fill_buf()?;
        if chunk.is_empty() {
            return if line.is_empty() {
                Err(io::Error::new(
                    io::ErrorKind::UnexpectedEof,
                    "session peer closed",
                ))
            } else {
                Err(invalid("incomplete session frame"))
            };
        }
        let lf = memchr::memchr(b'\n', chunk);
        let take = lf.map_or(chunk.len(), |at| at + 1);
        if line.len() + take > cap {
            return Err(invalid("session frame too large"));
        }
        let part = &chunk[..take];
        if line.is_empty() && lf.is_some() {
            // Mirror the small Vec allocation charge even when borrowing the line.
            let remaining = limits.inbound_work_bytes.saturating_sub(take.max(8) + take);
            let frame = decode(part, remaining);
            input.consume(take);
            return frame;
        }
        line.extend_from_slice(part);
        input.consume(take);
        if lf.is_some() {
            break;
        }
    }
    // Vec may reserve up to twice its length. JSON's scratch buffer can also
    // reach the encoded line size (e.g. one long escaped string).
    let remaining = limits
        .inbound_work_bytes
        .saturating_sub(line.capacity() + line.len());
    decode(&line, remaining)
}

/// The tree of a JSON text, and the heap that it can take.
pub(super) fn decode(
    bytes: &[u8],
    depth: usize,
    mut remaining: usize,
) -> io::Result<(Value, usize)> {
    let budget = remaining;
    let mut json = serde_json::Deserializer::from_slice(bytes);
    let frame = Strict {
        depth,
        remaining: &mut remaining,
    }
    .deserialize(&mut json)?;
    json.end()?;
    Ok((frame, budget - remaining))
}

/// The heap of one value: BTreeMap nodes, Vec spare capacity and scalar Value storage.
pub(super) const VALUE: usize = 160;

/// The reader of an open value: each object has a key once, the lists and objects nest at most
/// `depth` times, and the tree takes at most `remaining` bytes of the heap.
pub(super) struct Strict<'a> {
    pub(super) depth: usize,
    pub(super) remaining: &'a mut usize,
}

impl Strict<'_> {
    pub(super) fn spend<E: de::Error>(&mut self, n: usize) -> Result<(), E> {
        *self.remaining = self
            .remaining
            .checked_sub(n)
            .ok_or_else(|| E::custom("session decode budget exceeded"))?;
        Ok(())
    }

    pub(super) fn text<E: de::Error>(&mut self, text: String) -> Result<String, E> {
        self.spend(text.len()).map(|()| text)
    }

    pub(super) fn child(&mut self) -> Strict<'_> {
        Strict {
            depth: self.depth - 1,
            remaining: self.remaining,
        }
    }
}

impl<'de> DeserializeSeed<'de> for Strict<'_> {
    type Value = Value;
    fn deserialize<D: de::Deserializer<'de>>(mut self, deserializer: D) -> Result<Value, D::Error> {
        self.spend(VALUE)?;
        deserializer.deserialize_any(self)
    }
}

// serde_json represents arbitrary-precision numbers as a synthetic map.
// Real JSON keys enter visit_some, even if they spell the number marker.
struct Key(Option<String>);

impl<'de> Deserialize<'de> for Key {
    fn deserialize<D: de::Deserializer<'de>>(decoder: D) -> Result<Self, D::Error> {
        struct Field;
        impl<'de> Visitor<'de> for Field {
            type Value = Key;
            fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
                out.write_str("a JSON key or number marker")
            }
            fn visit_some<D: de::Deserializer<'de>>(self, d: D) -> Result<Key, D::Error> {
                String::deserialize(d).map(|key| Key(Some(key)))
            }
            fn visit_borrowed_str<E: de::Error>(self, _: &'de str) -> Result<Key, E> {
                Ok(Key(None))
            }
        }
        decoder.deserialize_option(Field)
    }
}

impl<'de> Visitor<'de> for Strict<'_> {
    type Value = Value;
    fn expecting(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("bounded JSON without duplicate keys")
    }
    fn visit_unit<E: de::Error>(self) -> Result<Value, E> {
        Ok(Value::Null)
    }
    fn visit_bool<E: de::Error>(self, v: bool) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_u64<E: de::Error>(self, v: u64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_i64<E: de::Error>(self, v: i64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_f64<E: de::Error>(self, v: f64) -> Result<Value, E> {
        Ok(v.into())
    }
    fn visit_str<E: de::Error>(mut self, v: &str) -> Result<Value, E> {
        self.spend(v.len())?;
        Ok(v.into())
    }
    fn visit_seq<A: SeqAccess<'de>>(mut self, mut values: A) -> Result<Value, A::Error> {
        if self.depth == 0 {
            return Err(de::Error::custom("session depth exceeded"));
        }
        let mut items = Vec::new();
        while let Some(value) = values.next_element_seed(self.child())? {
            items.push(value);
        }
        Ok(Value::Array(items))
    }
    fn visit_map<A: MapAccess<'de>>(mut self, mut values: A) -> Result<Value, A::Error> {
        if self.depth == 0 {
            return Err(de::Error::custom("session depth exceeded"));
        }
        let mut items = Map::new();
        while let Some(Key(key)) = values.next_key()? {
            let Some(key) = key else {
                let digits: String = values.next_value()?;
                self.spend(digits.len())?;
                return digits.parse().map(Value::Number).map_err(de::Error::custom);
            };
            self.spend(160 + key.len())?;
            let Entry::Vacant(place) = items.entry(key) else {
                return Err(de::Error::custom("duplicate session key"));
            };
            place.insert(values.next_value_seed(self.child())?);
        }
        Ok(Value::Object(items))
    }
}

/// Whether the JSON text of `value` has at most `most` bytes. The peer sent it in `sent` bytes or
/// less. Our text of it is not longer, but for the sign of an exponent: `1e5` is `1e+5`.
pub(super) fn fits(value: &impl Serialize, sent: usize, most: usize) -> bool {
    sent.saturating_add(sent / 3) <= most || vis_codec::wire::json_len(value) <= most
}

/// The line of a frame.
pub(super) fn encode(frame: &impl Serialize, limits: Limits) -> io::Result<Vec<u8>> {
    let (mut bytes, deepest) = vis_codec::json::nested(frame)?;
    if deepest > limits.depth {
        return Err(invalid("session depth exceeded"));
    }
    // Only frame_bytes counts the LF.
    if bytes.len() >= limits.frame_bytes {
        return Err(invalid("session byte limit exceeded"));
    }
    bytes.push(b'\n');
    Ok(bytes)
}

/// The line of a request that the contract allows.
pub(super) fn encode_request(
    id: u64,
    request: &Request<'_>,
    mut limits: Limits,
) -> io::Result<Vec<u8>> {
    if matches!(request, Request::Configure { .. }) {
        // `configure_bytes` covers the JSON envelope of the request, not the LF.
        let most = limits.configure_bytes.saturating_add(1);
        limits.frame_bytes = limits.frame_bytes.min(most);
    }
    let bytes = encode(&Numbered { id, body: request }, limits)?;
    if is_id(id) && request.is_valid() {
        Ok(bytes)
    } else {
        Err(violation())
    }
}
