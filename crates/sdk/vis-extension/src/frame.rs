//! The inherited-pipe codec. Extension RPC currently defines only control operations.

use std::io;

use serde::Serialize;
use serde_json::Value;
use tokio::io::{AsyncBufReadExt, AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt, BufReader};

mod stream;
pub use stream::{ChunkStream, chunks};

pub const CONTROL_BYTES: usize = 20 * 1024 * 1024;
pub const CHUNK_BYTES: usize = 64 * 1024;
pub(crate) const INVALID_JSON: &str = "Invalid control JSON.";
pub(crate) const NO_OBJECT: &str = "A control frame must be a JSON object.";

#[derive(Debug, PartialEq)]
pub enum Frame {
    Control(Value),
    /// An empty payload ends this stream. EOF does not.
    Chunk {
        stream: u64,
        bytes: Vec<u8>,
    },
}

/// A frame whose JSON is not read yet.
pub(crate) enum Raw {
    Control(Vec<u8>),
    Chunk { stream: u64, bytes: Vec<u8> },
}

#[derive(Debug)]
pub struct Reader<R>(BufReader<R>);

impl<R: AsyncRead + Unpin> Reader<R> {
    pub fn new(input: R) -> Self {
        Self(BufReader::new(input))
    }

    /// Read one complete frame. Do not cancel a read and then reuse the reader.
    pub async fn read(&mut self) -> io::Result<Option<Frame>> {
        let line = match self.next().await? {
            None => return Ok(None),
            Some(Raw::Chunk { stream, bytes }) => return Ok(Some(Frame::Chunk { stream, bytes })),
            Some(Raw::Control(line)) => line,
        };
        let value: Value = serde_json::from_slice(&line).map_err(|_| invalid(INVALID_JSON))?;
        if !value.is_object() {
            return Err(invalid(NO_OBJECT));
        }
        Ok(Some(Frame::Control(value)))
    }

    pub(crate) async fn next(&mut self) -> io::Result<Option<Raw>> {
        let prefix = self.0.fill_buf().await?.first().copied();
        match prefix {
            None => Ok(None),
            Some(0) => self.chunk().await.map(Some),
            Some(_) => self.control().await.map(Raw::Control).map(Some),
        }
    }

    async fn chunk(&mut self) -> io::Result<Raw> {
        self.0.consume(1);
        let stream = self.0.read_u64().await?;
        let size = usize::try_from(self.0.read_u32().await?)
            .map_err(|_| invalid("Invalid bulk chunk length."))?;
        if size > CHUNK_BYTES {
            return Err(invalid("The bulk chunk exceeds the pipe limit."));
        }
        let mut bytes = vec![0; size];
        self.0.read_exact(&mut bytes).await?;
        Ok(Raw::Chunk { stream, bytes })
    }

    async fn control(&mut self) -> io::Result<Vec<u8>> {
        let mut line = Vec::new();
        let limit =
            u64::try_from(CONTROL_BYTES).map_err(|_| invalid("Invalid control frame limit."))?;
        (&mut self.0)
            .take(limit)
            .read_until(b'\n', &mut line)
            .await?;
        if line.pop() != Some(b'\n') {
            return Err(invalid(
                "The control frame exceeds the pipe limit or is incomplete.",
            ));
        }
        Ok(line)
    }
}

#[derive(Debug)]
pub struct Writer<W>(W);

impl<W: AsyncWrite + Unpin> Writer<W> {
    pub fn new(output: W) -> Self {
        Self(output)
    }

    pub async fn write(&mut self, frame: &Frame) -> io::Result<()> {
        match frame {
            Frame::Control(value) => self.control(&encode(value)?).await?,
            Frame::Chunk { stream, bytes } => {
                let size = u32::try_from(bytes.len())
                    .ok()
                    .filter(|_| bytes.len() <= CHUNK_BYTES)
                    .ok_or_else(|| invalid("The bulk chunk exceeds the pipe limit."))?;
                self.0.write_u8(0).await?;
                self.0.write_u64(*stream).await?;
                self.0.write_u32(size).await?;
                self.0.write_all(bytes).await?;
                self.0.flush().await?;
            }
        }
        Ok(())
    }

    pub(crate) async fn control(&mut self, bytes: &[u8]) -> io::Result<()> {
        self.0.write_all(bytes).await?;
        self.0.flush().await
    }
}

pub(crate) fn encode(frame: &impl Serialize) -> io::Result<Vec<u8>> {
    finish(serde_json::to_vec(frame)?)
}

/// Make a control frame of its JSON.
pub(crate) fn finish(mut bytes: Vec<u8>) -> io::Result<Vec<u8>> {
    if bytes.first() != Some(&b'{') {
        return Err(invalid(NO_OBJECT));
    }
    if bytes.len() >= CONTROL_BYTES {
        return Err(invalid("The control frame exceeds the pipe limit."));
    }
    bytes.push(b'\n');
    Ok(bytes)
}

pub(crate) fn invalid(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}
