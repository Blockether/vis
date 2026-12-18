//! UTF-8 JSON Lines for Unix workers. Length-prefixed records are opt-in;
//! neither pinned Unix worker uses them.

use serde::{Serialize, de::DeserializeOwned};

#[derive(Clone, Copy, Debug, Default)]
pub enum Framing {
    #[default]
    Lines,
    /// A four-byte unsigned big-endian byte count, then JSON without a newline.
    Length,
}

#[derive(Debug)]
pub enum Error {
    Json(serde_json::Error),
    TooLong,
    Truncated,
}

pub fn encode(frame: &impl Serialize, framing: Framing) -> Result<Vec<u8>, Error> {
    let mut bytes = Vec::new();
    if matches!(framing, Framing::Length) {
        bytes.extend([0; 4]);
    }
    serde_json::to_writer(&mut bytes, frame).map_err(Error::Json)?;
    match framing {
        Framing::Lines => bytes.push(b'\n'),
        Framing::Length => {
            let length = u32::try_from(bytes.len() - 4).map_err(|_| Error::TooLong)?;
            if let Some(prefix) = bytes.first_chunk_mut::<4>() {
                *prefix = length.to_be_bytes();
            }
        }
    }
    Ok(bytes)
}

#[derive(Debug, Default)]
pub struct Decoder {
    framing: Framing,
    buffer: Vec<u8>,
    limit: Option<usize>,
}

impl Decoder {
    pub fn new(framing: Framing, limit: Option<usize>) -> Self {
        Self {
            framing,
            limit,
            ..Self::default()
        }
    }

    /// Drain frames in order; an incomplete frame remains for the next chunk.
    /// A framing or JSON error ends the stream.
    pub fn push<T: DeserializeOwned>(
        &mut self,
        bytes: &[u8],
        mut emit: impl FnMut(T),
    ) -> Result<(), Error> {
        if matches!(self.framing, Framing::Lines) {
            return self.lines(
                bytes,
                |line| serde_json::from_slice(line).map_err(Error::Json),
                emit,
            );
        }
        self.buffer.extend_from_slice(bytes);
        let mut start = 0;
        let mut available = self.buffer.as_slice();
        while let Some(prefix) = available.first_chunk::<4>() {
            let size = u32::from_be_bytes(*prefix) as usize;
            self.check(size)?;
            let consumed = size.checked_add(4).ok_or(Error::TooLong)?;
            let Some(payload) = available.get(4..consumed) else {
                break;
            };
            emit(serde_json::from_slice(payload).map_err(Error::Json)?);
            start += consumed;
            available = available.get(consumed..).unwrap_or_default();
        }
        self.buffer.drain(..start);
        Ok(())
    }

    pub(crate) fn lines<T>(
        &mut self,
        mut bytes: &[u8],
        decode: impl Fn(&[u8]) -> Result<T, Error>,
        mut emit: impl FnMut(T),
    ) -> Result<(), Error> {
        use std::io::BufRead;

        while !bytes.is_empty() {
            let chunk = bytes;
            // A slice reader skips to the delimiter without copying the line.
            let count = bytes
                .skip_until(b'\n')
                .map_err(serde_json::Error::io)
                .map_err(Error::Json)?;
            let part = chunk.get(..count).unwrap_or_default();
            let Some(line) = part.strip_suffix(b"\n") else {
                self.check(self.buffer.len() + part.len())?;
                self.buffer.extend_from_slice(part);
                break;
            };
            self.check(self.buffer.len() + line.len())?;
            let payload = if self.buffer.is_empty() {
                line
            } else {
                self.buffer.extend_from_slice(line);
                self.buffer.as_slice()
            };
            if !blank(payload) {
                emit(decode(payload)?);
            }
            // Keep up to four pump reads, not the largest reply of the session.
            if self.buffer.capacity() > 64 * 1024 {
                self.buffer = Vec::new();
            } else {
                self.buffer.clear();
            }
        }
        Ok(())
    }

    fn check(&self, size: usize) -> Result<(), Error> {
        if self.limit.is_some_and(|limit| size > limit) {
            Err(Error::TooLong)
        } else {
            Ok(())
        }
    }

    /// Match the line reader: the last JSON line need not end in a newline.
    pub fn finish<T: DeserializeOwned>(self) -> Result<Option<T>, Error> {
        if self.buffer.is_empty() {
            return Ok(None);
        }
        match self.framing {
            Framing::Lines if blank(&self.buffer) => Ok(None),
            Framing::Lines => serde_json::from_slice(&self.buffer)
                .map(Some)
                .map_err(Error::Json),
            Framing::Length => Err(Error::Truncated),
        }
    }
}

fn blank(bytes: &[u8]) -> bool {
    if bytes
        .first()
        .is_some_and(|b| b.is_ascii() && !b.is_ascii_whitespace())
    {
        return false;
    }
    str::from_utf8(bytes).is_ok_and(|s| s.chars().all(char::is_whitespace))
}

#[cfg(test)]
mod tests {
    use crate::{HostArguments, HostResult, codec};
    use serde::{Serialize, de::DeserializeOwned};
    use serde_json::{Value, json};

    fn replay<T: DeserializeOwned + Serialize>(expected: &Value, framing: codec::Framing) {
        let mut bytes = codec::encode(expected, framing).unwrap();
        if matches!(framing, codec::Framing::Lines) {
            bytes.splice(..0, *b"  \r\n");
        }
        let mut decoder = codec::Decoder::new(framing, None);
        let mut frames = Vec::new();
        for chunk in bytes.chunks(3) {
            decoder
                .push(chunk, |frame: T| {
                    frames.push(serde_json::to_value(frame).unwrap())
                })
                .unwrap();
        }
        assert!(decoder.finish::<T>().unwrap().is_none());
        assert_eq!(frames, std::slice::from_ref(expected));
    }

    #[test]
    fn lines_only_buffer_fragments_and_release_large_replies() {
        let mut decoder = codec::Decoder::default();
        decoder.push::<u8>(b"1\n2\n", |_| {}).unwrap();
        assert_eq!(decoder.buffer.capacity(), 0);
        decoder
            .push::<u8>(&vec![b' '; 1024 * 1024], |_| panic!())
            .unwrap();
        let mut frames = Vec::new();
        decoder.push::<u8>(b"3\n4\n5", |n| frames.push(n)).unwrap();
        assert_eq!(frames, [3, 4]);
        assert!(decoder.buffer.capacity() <= 65536);
        assert_eq!(decoder.finish::<u8>().unwrap(), Some(5));
    }

    #[test]
    fn line_limit_excludes_newline_but_counts_prior_chunks() {
        let mut decoder = codec::Decoder::new(codec::Framing::Lines, Some(2));
        decoder.push::<u8>(b"1", |_| panic!()).unwrap();
        decoder.push::<u8>(b"2\n34", |n| assert_eq!(n, 12)).unwrap();
        assert!(matches!(
            decoder.push::<u8>(b"5\n", |_| panic!()),
            Err(codec::Error::TooLong)
        ));
    }

    #[test]
    fn host_frames_survive_chunked_reads() {
        for framing in [codec::Framing::Lines, codec::Framing::Length] {
            replay::<HostArguments>(
                &json!({"session":"main","args":["ł🚀"],"kwargs":null}),
                framing,
            );
            replay::<HostResult>(&json!({"value":42}), framing);
            replay::<HostResult>(
                &json!({"error":"stopped","error_data":{"code":3},"cancelled":true}),
                framing,
            );
        }
        assert!(serde_json::from_value::<HostResult>(json!({"value":0,"error":"bad"})).is_err());
    }

    #[test]
    fn file_and_shell_fixture_rows_replay() {
        let files: Value = serde_json::from_str(include_str!(
            "../../../../contract/fixtures/file-verbs.json"
        ))
        .unwrap();
        let primitives: Value = serde_json::from_str(include_str!(
            "../../../../contract/fixtures/file-primitives.json"
        ))
        .unwrap();
        let shell: Value = serde_json::from_str(include_str!(
            "../../../../contract/fixtures/shell-handle.json"
        ))
        .unwrap();
        for fixture in [&files, &primitives, &shell] {
            for case in fixture["cases"].as_array().unwrap() {
                replay::<Value>(case, codec::Framing::Lines);
            }
        }
    }

    #[test]
    fn decoder_reports_end_of_stream_and_length_errors() {
        let mut decoder = codec::Decoder::default();
        decoder.push::<Value>(b"{}", |_| panic!()).unwrap();
        assert_eq!(decoder.finish::<Value>().unwrap(), Some(json!({})));
        let mut decoder = codec::Decoder::new(codec::Framing::Length, Some(1));
        assert!(matches!(
            decoder.push::<Value>(&[0, 0, 0, 2], |_| panic!()),
            Err(codec::Error::TooLong)
        ));
        let mut decoder = codec::Decoder::new(codec::Framing::Length, None);
        decoder
            .push::<Value>(&[0, 0, 0, 2, b'{'], |_| panic!())
            .unwrap();
        assert!(matches!(
            decoder.finish::<Value>(),
            Err(codec::Error::Truncated)
        ));
    }
}
