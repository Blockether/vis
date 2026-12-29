//! Bounded WebSocket frames for the native voice route.

use hyper::{Method, Request, Version, body::Incoming};
use ring::digest::{SHA1_FOR_LEGACY_USE_ONLY, digest};
use std::io;
use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt};
use vis_contract::{
    base64::{base64_decode, base64_encode},
    header::Header,
};

const MAX_FRAME: usize = 8192;

pub(super) fn accept(request: &Request<Incoming>) -> Option<String> {
    if request.method() != Method::GET || request.version() != Version::HTTP_11 {
        return None;
    }
    let headers = request.headers();
    let key = headers.get(Header::WebSocketKey.name())?.to_str().ok()?;
    if headers
        .get(Header::WebSocketVersion.name())?
        .to_str()
        .ok()?
        != "13"
        || headers.get_all(Header::WebSocketKey.name()).iter().count() != 1
        || headers
            .get_all(Header::WebSocketVersion.name())
            .iter()
            .count()
            != 1
        || key.len() != 24
        || base64_decode(key)?.len() != 16
    {
        return None;
    }
    let input = format!("{key}258EAFA5-E914-47DA-95CA-C5AB0DC85B11");
    Some(base64_encode(
        digest(&SHA1_FOR_LEGACY_USE_ONLY, input.as_bytes()).as_ref(),
    ))
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum Message {
    Text(Vec<u8>),
    Audio(Vec<u8>),
    Ping(Vec<u8>),
    Pong,
    Close(Vec<u8>),
}

#[derive(Default)]
pub(super) struct Frames {
    wire: Vec<u8>,
    fragment: Option<(u8, Vec<u8>)>,
}

fn invalid() -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, "Invalid voice media frame")
}

impl Frames {
    pub(super) async fn next(
        &mut self,
        read: &mut (impl AsyncRead + Unpin),
    ) -> io::Result<Message> {
        loop {
            match self.parse()? {
                Some(Some(message)) => return Ok(message),
                Some(None) => continue,
                None => (),
            }
            // A cancelled poll keeps all bytes already read in `wire`.
            let mut chunk = [0; 2048];
            let size = read.read(&mut chunk).await?;
            if size == 0 {
                return Err(io::ErrorKind::UnexpectedEof.into());
            }
            self.wire
                .extend_from_slice(chunk.get(..size).ok_or(io::ErrorKind::InvalidData)?);
        }
    }

    fn parse(&mut self) -> io::Result<Option<Option<Message>>> {
        let Some(&[first, second]) = self.wire.first_chunk::<2>() else {
            return Ok(None);
        };
        let opcode = first & 15;
        let last = first & 128 != 0;
        let control = opcode >= 8;
        let size_tag = second & 127;
        if first & 112 != 0
            || second & 128 == 0
            || !matches!(opcode, 0..=2 | 8..=10)
            || (control && (!last || size_tag > 125))
        {
            return Err(invalid());
        }
        let (header, size) = match size_tag {
            127 => return Err(invalid()),
            126 => {
                let Some(&[a, b]) = self.wire.get(2..4).and_then(|bytes| bytes.first_chunk())
                else {
                    return Ok(None);
                };
                let size = u16::from_be_bytes([a, b]) as usize;
                if !(126..=MAX_FRAME).contains(&size) {
                    return Err(invalid());
                }
                (4, size)
            }
            n => (2, n as usize),
        };
        let begin = header + 4;
        let end = begin + size;
        let (Some(mask), Some(data)) = (self.wire.get(header..begin), self.wire.get(begin..end))
        else {
            return Ok(None);
        };
        let payload = data
            .iter()
            .zip(mask.iter().cycle())
            .map(|(a, b)| a ^ b)
            .collect();
        self.wire.drain(..end);
        let message = match opcode {
            8 if size != 1 => Some(Message::Close(payload)),
            9 => Some(Message::Ping(payload)),
            10 => Some(Message::Pong),
            0 => {
                let (_, data) = self.fragment.as_mut().ok_or_else(invalid)?;
                if data.len() + size > MAX_FRAME {
                    return Err(invalid());
                }
                data.extend(payload);
                if last {
                    self.fragment
                        .take()
                        .map(|(kind, data)| data_message(kind, data))
                } else {
                    None
                }
            }
            1 | 2 if self.fragment.is_none() => {
                if last {
                    Some(data_message(opcode, payload))
                } else {
                    self.fragment = Some((opcode, payload));
                    None
                }
            }
            _ => return Err(invalid()),
        };
        Ok(Some(message))
    }
}

fn data_message(opcode: u8, data: Vec<u8>) -> Message {
    if opcode == 1 {
        Message::Text(data)
    } else {
        Message::Audio(data)
    }
}

pub(super) async fn send(
    write: &mut (impl AsyncWrite + Unpin),
    opcode: u8,
    bytes: &[u8],
) -> io::Result<()> {
    let size = u16::try_from(bytes.len()).map_err(|_| invalid())?;
    let [hi, lo] = size.to_be_bytes();
    let head = if size < 126 {
        [128 | opcode, lo, 0, 0]
    } else {
        [128 | opcode, 126, hi, lo]
    };
    let width = if size < 126 { 2 } else { 4 };
    tokio::time::timeout(std::time::Duration::from_secs(2), async {
        write.write_all(head.get(..width).unwrap_or(&head)).await?;
        write.write_all(bytes).await?;
        write.flush().await
    })
    .await?
}

#[cfg(test)]
mod tests {
    use super::*;

    fn frame(first: u8, payload: &[u8]) -> Vec<u8> {
        let mut bytes = vec![first, 128 | payload.len() as u8, 1, 2, 3, 4];
        bytes.extend(
            payload
                .iter()
                .zip([1, 2, 3, 4].into_iter().cycle())
                .map(|(a, b)| a ^ b),
        );
        bytes
    }

    #[test]
    fn bounds_and_fragments() {
        let mut frames = Frames::default();
        frames.wire.extend(frame(1, b"hel"));
        frames.wire.extend(frame(137, b"ping"));
        frames.wire.extend(frame(128, b"lo"));
        assert_eq!(frames.parse().unwrap(), Some(None));
        assert_eq!(
            frames.parse().unwrap(),
            Some(Some(Message::Ping(b"ping".to_vec())))
        );
        assert_eq!(
            frames.parse().unwrap(),
            Some(Some(Message::Text(b"hello".to_vec())))
        );
        frames.wire.extend([130, 254, 0x20, 1]);
        assert!(frames.parse().is_err());
    }

    #[test]
    fn requires_client_mask_and_continuation_owner() {
        let mut frames = Frames {
            wire: vec![130, 0],
            ..Frames::default()
        };
        assert!(frames.parse().is_err());
        frames.wire = frame(128, b"no start");
        assert!(frames.parse().is_err());
    }
}
