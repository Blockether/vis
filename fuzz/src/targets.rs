//! One entry point per existing vis-codec decoder.

use vis_codec::{attachment, base64, compression, etag, id, sse, wire};

use crate::budget::{MAX_DECODED_BYTES, MAX_DEPTH};

/// Largest payload the encoder is asked to compress.
const MAX_ROUND_TRIP_BYTES: usize = 1024;
/// Largest chunk a streamed decoder is fed at once.
const MAX_CHUNK_BYTES: usize = 256;
/// Largest resume cursor taken from the input.
const MAX_CURSOR_BYTES: usize = 64;
/// Largest attachment codec name taken from the input.
const MAX_CODEC_NAME_BYTES: usize = 32;

/// Parse JSON and normalize what the parser accepted.
pub fn wire_json(data: &[u8]) {
    let text = String::from_utf8_lossy(data);
    let parsed = wire::parse_json(&text);
    if nesting(text.as_bytes()) >= MAX_DEPTH {
        assert!(
            parsed.is_none(),
            "JSON nested past the depth budget was accepted"
        );
        return;
    }
    let Some(value) = parsed else {
        return;
    };
    let canonical = wire::canonical_json_str(&value);
    assert!(
        canonical.len() <= MAX_DECODED_BYTES,
        "canonical JSON passed the size budget"
    );
    assert!(
        wire::parse_json(&canonical).is_some(),
        "canonical JSON does not parse"
    );
    let _ = vis_contract::content::Block::read_all(value.clone());
    let engine = wire::EngineValue::from(value);
    for json in [
        wire::json_str(&engine),
        wire::ordered_engine_json_str(&engine),
    ]
    .into_iter()
    .flatten()
    {
        assert!(
            json.len() <= MAX_DECODED_BYTES,
            "wire JSON passed the size budget"
        );
    }
    let _ = etag::weak_etag(&engine);
}

/// The deepest nesting of arrays and objects in JSON text. Brackets in strings do not count.
fn nesting(text: &[u8]) -> usize {
    let mut depth = 0usize;
    let mut deepest = 0usize;
    let mut in_string = false;
    let mut escaped = false;
    for &byte in text {
        if in_string {
            match byte {
                _ if escaped => escaped = false,
                b'\\' => escaped = true,
                b'"' => in_string = false,
                _ => {}
            }
        } else {
            match byte {
                b'"' => in_string = true,
                b'[' | b'{' => {
                    depth += 1;
                    deepest = deepest.max(depth);
                }
                b']' | b'}' => depth = depth.saturating_sub(1),
                _ => {}
            }
        }
    }
    deepest
}

/// Decode SSE bytes as one chunk, as a stream of chunks and under a frame limit
/// scaled to the input.
pub fn sse_decoder(data: &[u8]) {
    let mut whole = sse::Decoder::new(sse::MAX_FRAME_BYTES);
    feed(&mut whole, data, 0);

    // The first byte picks the chunk size and the frame limit; the rest is the stream.
    let (head, rest) = match data.split_first() {
        Some((head, rest)) => (usize::from(*head), rest),
        None => (0, &[][..]),
    };
    let chunk = 1 + head % MAX_CHUNK_BYTES;
    let mut streamed = sse::Decoder::new(sse::MAX_FRAME_BYTES);
    let mut read = 0usize;
    for part in rest.chunks(chunk) {
        feed(&mut streamed, part, read);
        read += part.len();
    }
    // A reconnect carries the cursor of the stream it continues.
    let cursor = String::from_utf8_lossy(rest.get(..MAX_CURSOR_BYTES).unwrap_or(rest));
    streamed.resume_from(&cursor);
    let _ = streamed.push(rest);
    let _ = streamed.last_id();

    // No input inside the length budget reaches the production frame limit, so
    // the limit logic also runs against a limit the stream can exceed.
    let mut bounded = sse::Decoder::new(1 + (head << 4));
    feed(&mut bounded, rest, 0);
}

/// Feed one chunk that follows `read` bytes and check the item budgets. Every
/// item needs a blank line. Its text and its id come from bytes the decoder
/// read: invalid UTF-8 becomes U+FFFD (three bytes), and an event without a
/// name gets the seven bytes of `message`. A frame that names its id once and
/// then dispatches many events therefore grows with `items * read`.
fn feed(decoder: &mut sse::Decoder, bytes: &[u8], read: usize) {
    let consumed = read + bytes.len();
    match decoder.push(bytes) {
        Ok(items) => {
            assert!(
                items.len() <= consumed / 2,
                "the decoder dispatched more items than the input has blank lines"
            );
            for item in &items {
                assert!(
                    item_bytes(item) <= 7 * consumed + 7,
                    "an item holds more text than the input it came from"
                );
            }
            let _ = decoder.last_id();
        }
        Err(_) => {
            // A refused chunk is not fatal: the caller reconnects or stops.
            let _ = decoder.push(b"\n");
            let _ = decoder.last_id();
        }
    }
}

fn item_bytes(item: &sse::Item) -> usize {
    match item {
        sse::Item::Event(event) => event.event.len() + event.id.len() + event.data.len(),
        sse::Item::Retry(_) => 0,
        sse::Item::Comment(text) => text.len(),
    }
}

/// Reject malformed frames and round-trip the frames the encoder produces.
pub fn zstd_frame(data: &[u8]) {
    if data.len() <= MAX_ROUND_TRIP_BYTES
        && let Ok(frame) = compression::compress(data)
    {
        let back = compression::decompress(&frame, MAX_DECODED_BYTES)
            .unwrap_or_else(|error| panic!("a frame the encoder produced was rejected: {error}"));
        assert!(
            back == data,
            "a frame the encoder produced decoded to other bytes"
        );
    }
    let Ok(decoded) = compression::decompress(data, MAX_DECODED_BYTES) else {
        return;
    };
    assert!(
        decoded.len() <= MAX_DECODED_BYTES,
        "a frame decoded past the size budget"
    );
}

/// Unpack a stored attachment under a codec picked from the input.
pub fn attachment_unpack(data: &[u8]) {
    // The first byte is the tag; the rest is the stored attachment.
    let (tag, payload) = match data.split_first() {
        Some((tag, payload)) => (*tag, payload),
        None => (0, &[][..]),
    };
    let name = String::from_utf8_lossy(payload.get(..MAX_CODEC_NAME_BYTES).unwrap_or(payload));
    let codec = match tag % 4 {
        0 => None,
        1 => Some(attachment::RAW),
        2 => Some(attachment::ZSTD),
        _ => Some(name.as_ref()),
    };
    let stored = if tag & 0x80 == 0 { Some(payload) } else { None };
    match attachment::unpack(stored, codec, MAX_DECODED_BYTES) {
        Ok(Some(bytes)) => {
            assert!(
                bytes.len() <= MAX_DECODED_BYTES,
                "an attachment unpacked past the size budget"
            );
            assert!(stored.is_some(), "an absent attachment became bytes");
        }
        Ok(None) => assert!(stored.is_none(), "a stored attachment became absent"),
        Err(_) => {}
    }
}

/// Decode base64 text and check the encoder against the decoder.
pub fn base64_text(data: &[u8]) {
    let text = String::from_utf8_lossy(data);
    let Some(decoded) = base64::base64_decode(&text) else {
        return;
    };
    assert!(
        decoded.len() <= text.len(),
        "base64 decoded to more bytes than it had"
    );
    let encoded = base64::base64_encode(&decoded);
    assert!(
        base64::base64_decode(&encoded).as_deref() == Some(decoded.as_slice()),
        "base64 did not round-trip"
    );
}

/// Parse identifiers and check their byte form.
pub fn space_id(data: &[u8]) {
    let text = String::from_utf8_lossy(data);
    let _ = id::is_uuid(&text);
    let Some(space) = id::SharedSpaceId::parse(&text) else {
        return;
    };
    assert!(
        id::SharedSpaceId::from_bytes(space.to_bytes()).as_str() == space.as_str(),
        "a parsed space id changed its bytes"
    );
}
