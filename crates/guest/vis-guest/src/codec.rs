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
    scanned: usize,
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
        self.buffer.extend_from_slice(bytes);
        let mut start = 0;
        loop {
            let available = self.buffer.get(start..).unwrap_or_default();
            let (prefix, size, consumed) = match self.framing {
                Framing::Lines => {
                    let Some(end) = available
                        .get(self.scanned..)
                        .unwrap_or_default()
                        .iter()
                        .position(|&b| b == b'\n')
                    else {
                        self.scanned = available.len();
                        self.check(self.scanned)?;
                        break;
                    };
                    let size = self.scanned + end;
                    (0, size, size + 1)
                }
                Framing::Length => {
                    let Some(prefix) = available.first_chunk::<4>() else {
                        break;
                    };
                    let size = u32::from_be_bytes(*prefix) as usize;
                    (4, size, size.checked_add(4).ok_or(Error::TooLong)?)
                }
            };
            self.check(size)?;
            let Some(payload) = available.get(prefix..prefix + size) else {
                break;
            };
            if !matches!(self.framing, Framing::Lines) || !blank(payload) {
                emit(serde_json::from_slice(payload).map_err(Error::Json)?);
            }
            start += consumed;
            self.scanned = 0;
        }
        self.buffer.drain(..start);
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
    str::from_utf8(bytes).is_ok_and(|s| s.chars().all(char::is_whitespace))
}
