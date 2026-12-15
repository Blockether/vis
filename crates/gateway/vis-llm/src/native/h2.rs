//! One bounded HTTP/2 POST on a fresh connection (RFC 9113).

use http::{HeaderName, HeaderValue, Uri};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use vis_llm_providers::ports::{HttpRequest, Method, PortError};

use crate::native::wire::Stream;
mod hpack;
use hpack::LIMIT;

const DATA: u8 = 0;
const HEADERS: u8 = 1;
const PRIORITY: u8 = 2;
const SETTINGS: u8 = 4;
const PING: u8 = 6;
const GOAWAY: u8 = 7;
const WINDOW: u8 = 8;
const CONTINUATION: u8 = 9;
const ACK: u8 = 1;
const END_STREAM: u8 = 1;
const END_HEADERS: u8 = 4;
const PADDED: u8 = 8;
const HEAD_PRIORITY: u8 = 32;
const STREAM: u32 = 1;
const DEFAULT_WINDOW: i64 = 65_535;
const MAX_WINDOW: u32 = 0x7fff_ffff;
const MAX_FRAMES: usize = 256;

pub(super) fn request_head(request: &HttpRequest, uri: &Uri) -> Result<Vec<u8>, PortError> {
    if request.method != Method::Post || request.body.len() > LIMIT {
        return Err(PortError::Unavailable);
    }
    let (Some(scheme), Some(authority)) = (uri.scheme_str(), uri.authority()) else {
        return Err(PortError::Unavailable);
    };
    let path = uri.path_and_query().map_or("/", |p| p.as_str());
    let mut list_size =
        32 * 4 + 7 + 4 + 7 + scheme.len() + 10 + authority.as_str().len() + 5 + path.len();
    let mut out = vec![0x83, if scheme == "https" { 0x87 } else { 0x86 }];
    hpack::put_field(&mut out, ":authority", authority.as_str());
    hpack::put_field(&mut out, ":path", path);
    let length = request.body.len().to_string();
    list_size += 32 + "content-length".len() + length.len();
    hpack::put_field(&mut out, "content-length", &length);
    for (name, value) in &request.headers {
        let name = HeaderName::from_bytes(name.as_bytes()).map_err(|_| PortError::Unavailable)?;
        let value = value.trim_matches([' ', '\t']);
        if hpack::connection_field(name.as_ref())
            || matches!(
                name.as_str(),
                "host" | "content-length" | "proxy-authorization" | "expect"
            )
        {
            continue;
        }
        HeaderValue::from_bytes(value.as_bytes()).map_err(|_| PortError::Unavailable)?;
        list_size += 32 + name.as_str().len() + value.len();
        if list_size > LIMIT {
            return Err(PortError::LimitExceeded);
        }
        hpack::put_field(&mut out, name.as_str(), value);
    }
    if list_size > LIMIT || out.len() > LIMIT {
        return Err(PortError::LimitExceeded);
    }
    Ok(out)
}

struct Flow {
    initial: i64,
    stream: i64,
    connection: i64,
    concurrent: u32,
}

impl Default for Flow {
    fn default() -> Self {
        Self {
            initial: DEFAULT_WINDOW,
            stream: DEFAULT_WINDOW,
            connection: DEFAULT_WINDOW,
            concurrent: u32::MAX,
        }
    }
}

impl Flow {
    fn settings(&mut self, data: &[u8]) -> Result<(), PortError> {
        let (entries, rest) = data.as_chunks::<6>();
        if !rest.is_empty() {
            return Err(PortError::Transport);
        }
        for entry in entries {
            let id = u16::from_be_bytes([entry[0], entry[1]]);
            let n = word(&entry[2..]);
            match id {
                // Some servers send ENABLE_PUSH=0. It cannot grant push permission.
                2 if n != 0 => return Err(PortError::Transport),
                3 => self.concurrent = n,
                4 if n <= MAX_WINDOW => {
                    let n = i64::from(n);
                    self.stream += n - self.initial;
                    self.initial = n;
                    if self.stream > i64::from(MAX_WINDOW) {
                        return Err(PortError::Transport);
                    }
                }
                4 => return Err(PortError::Transport),
                5 if !(16_384..=16_777_215).contains(&n) => return Err(PortError::Transport),
                // The writer uses only default-size frames and no dynamic table.
                _ => {}
            }
        }
        Ok(())
    }

    fn update(&mut self, stream: u32, data: &[u8], opened: bool) -> Result<(), PortError> {
        if data.len() != 4 {
            return Err(PortError::Transport);
        }
        let credit = match stream {
            0 => &mut self.connection,
            STREAM if opened => &mut self.stream,
            _ => return Err(PortError::Transport),
        };
        let n = word(data) & MAX_WINDOW;
        *credit += i64::from(n);
        if n == 0 || *credit > i64::from(MAX_WINDOW) {
            return Err(PortError::Transport);
        }
        Ok(())
    }

    fn send_size(&mut self, remaining: usize) -> usize {
        let n = self
            .connection
            .min(self.stream)
            .max(0)
            .min(remaining as i64) as usize;
        self.connection -= n as i64;
        self.stream -= n as i64;
        n
    }
}

struct Frame {
    kind: u8,
    flags: u8,
    stream: u32,
}

fn word(bytes: &[u8]) -> u32 {
    // Each caller checks the length first.
    bytes.first_chunk().map_or(0, |b| u32::from_be_bytes(*b))
}

async fn read(io: &mut dyn Stream, data: &mut Vec<u8>) -> Result<Frame, PortError> {
    let mut bytes = [0; 9];
    io.read_exact(&mut bytes)
        .await
        .map_err(|_| PortError::Transport)?;
    let n = word(&[0, bytes[0], bytes[1], bytes[2]]) as usize;
    if n > LIMIT {
        return Err(PortError::LimitExceeded);
    }
    data.resize(n, 0);
    io.read_exact(data)
        .await
        .map_err(|_| PortError::Transport)?;
    Ok(Frame {
        kind: bytes[3],
        flags: bytes[4],
        stream: word(&bytes[5..]) & MAX_WINDOW,
    })
}

async fn write(
    io: &mut dyn Stream,
    kind: u8,
    flags: u8,
    stream: u8,
    data: &[u8],
) -> Result<(), PortError> {
    let n = data.len();
    let header = [0, (n >> 8) as u8, n as u8, kind, flags, 0, 0, 0, stream];
    io.write_all(&header)
        .await
        .map_err(|_| PortError::Transport)?;
    io.write_all(data).await.map_err(|_| PortError::Transport)
}

fn unpad(flags: u8, data: &[u8]) -> Result<&[u8], PortError> {
    if flags & PADDED == 0 {
        return Ok(data);
    }
    let (&padding, data) = data.split_first().ok_or(PortError::Transport)?;
    let end = data
        .len()
        .checked_sub(usize::from(padding))
        .ok_or(PortError::Transport)?;
    data.get(..end).ok_or(PortError::Transport)
}

struct Reply {
    status: u16,
    length: Option<u64>,
    body: Vec<u8>,
    // Padding counts against the receive window too. This client never increases
    // that window: the response limit is much smaller than the initial credit.
    remaining: usize,
    block: Vec<u8>,
    continuation: Option<bool>,
}

impl Reply {
    fn accept(&mut self, frame: Frame, data: &[u8]) -> Result<bool, PortError> {
        let end = frame.flags & END_STREAM != 0;
        match (frame.kind, self.continuation) {
            (CONTINUATION, Some(end)) => self.headers(frame.flags, data, end),
            (_, Some(_)) | (CONTINUATION, None) => Err(PortError::Transport),
            (HEADERS, None) => {
                let mut data = unpad(frame.flags, data)?;
                if frame.flags & HEAD_PRIORITY != 0 {
                    let (priority, block) = data.split_at_checked(5).ok_or(PortError::Transport)?;
                    if word(priority) & MAX_WINDOW == STREAM {
                        return Err(PortError::Transport);
                    }
                    data = block;
                }
                self.headers(frame.flags, data, end)
            }
            (DATA, None) if self.status != 0 => {
                self.remaining = self
                    .remaining
                    .checked_sub(data.len())
                    .ok_or(PortError::Transport)?;
                let data = unpad(frame.flags, data)?;
                if self.body.len() + data.len() > LIMIT {
                    return Err(PortError::LimitExceeded);
                }
                self.body.extend_from_slice(data);
                Ok(end)
            }
            _ => Err(PortError::Transport),
        }
    }

    fn headers(&mut self, flags: u8, data: &[u8], end: bool) -> Result<bool, PortError> {
        if self.block.len() + data.len() > LIMIT {
            return Err(PortError::LimitExceeded);
        }
        self.block.extend_from_slice(data);
        if flags & END_HEADERS == 0 {
            self.continuation = Some(end);
            return Ok(false);
        }
        self.continuation = None;
        let head = hpack::response(&self.block, self.status != 0).ok_or(PortError::Transport)?;
        self.block.clear();
        match head.status {
            Some(101) => return Err(PortError::Transport),
            Some(100..=199) if end || head.length.is_some() => return Err(PortError::Transport),
            Some(100..=199) => {}
            Some(status) => {
                self.status = status;
                self.length = head.length;
                if status == 204 && self.length.is_some() {
                    return Err(PortError::Transport);
                }
            }
            None if !end => return Err(PortError::Transport),
            None => {}
        }
        Ok(end)
    }

    fn finish(self) -> Result<(u16, Vec<u8>), PortError> {
        let valid = match self.status {
            0 => false,
            204 | 304 => self.body.is_empty(),
            _ => self.length.is_none_or(|n| n == self.body.len() as u64),
        };
        if !valid {
            return Err(PortError::Transport);
        }
        Ok((self.status, self.body))
    }
}

pub(super) async fn post(
    io: &mut dyn Stream,
    head: Vec<u8>,
    body: Vec<u8>,
) -> Result<(u16, Vec<u8>), PortError> {
    io.write_all(b"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n")
        .await
        .map_err(|_| PortError::Transport)?;
    // HEADER_TABLE_SIZE=0, ENABLE_PUSH=0, MAX_HEADER_LIST_SIZE=16384.
    write(
        io,
        SETTINGS,
        0,
        0,
        &[0, 1, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 6, 0, 0, 64, 0],
    )
    .await?;
    let mut flow = Flow::default();
    let mut reply = Reply {
        status: 0,
        length: None,
        body: vec![],
        remaining: DEFAULT_WINDOW as usize,
        block: vec![],
        continuation: None,
    };
    let mut opened = false;
    let mut sent = 0;
    let mut data = Vec::new();
    let mut acked = false;
    for index in 0..MAX_FRAMES {
        io.flush().await.map_err(|_| PortError::Transport)?;
        let frame = read(io, &mut data).await?;
        if index == 0 && (frame.kind != SETTINGS || frame.flags & ACK != 0) {
            return Err(PortError::Transport);
        }
        if reply.continuation.is_some() && (frame.kind != CONTINUATION || frame.stream != STREAM) {
            return Err(PortError::Transport);
        }
        match (frame.kind, frame.stream) {
            (SETTINGS, 0) if frame.flags & ACK != 0 => {
                if !data.is_empty() || acked {
                    return Err(PortError::Transport);
                }
                acked = true;
            }
            (SETTINGS, 0) => {
                flow.settings(&data)?;
                write(io, SETTINGS, ACK, 0, &[]).await?;
            }
            (WINDOW, stream) => flow.update(stream, &data, opened)?,
            (PING, 0) if data.len() == 8 => {
                if frame.flags & ACK == 0 {
                    write(io, PING, ACK, 0, &data).await?;
                }
            }
            (PRIORITY, stream)
                if stream != 0 && data.len() == 5 && word(&data) & MAX_WINDOW != stream => {}
            (GOAWAY, 0)
                if opened
                    && data.len() >= 8
                    && word(&data) & MAX_WINDOW >= STREAM
                    && word(data.get(4..).unwrap_or_default()) == 0 => {}
            (DATA | HEADERS | CONTINUATION, STREAM) if opened => {
                if reply.accept(frame, &data)? {
                    return reply.finish();
                }
            }
            // A reset of our stream, server push and malformed known frames end this call.
            (DATA..=CONTINUATION, _) => return Err(PortError::Transport),
            // The RFC requires ignoring unknown extension frames.
            _ => {}
        }
        if !opened && flow.concurrent > 0 {
            let flags = END_HEADERS | if body.is_empty() { END_STREAM } else { 0 };
            write(io, HEADERS, flags, STREAM as u8, &head).await?;
            opened = true;
        }
        if opened && sent != body.len() {
            let n = flow.send_size(body.len() - sent);
            if n > 0 {
                let end = sent + n;
                let flags = if end == body.len() { END_STREAM } else { 0 };
                let chunk = body.get(sent..end).ok_or(PortError::Transport)?;
                write(io, DATA, flags, STREAM as u8, chunk).await?;
                sent = end;
            }
        }
    }
    Err(PortError::LimitExceeded)
}

#[cfg(test)]
mod tests;
