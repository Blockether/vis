//! One binary request or reply per frame. IDs let a timed-out caller discard late replies.
use std::io::{self, Read, Write};

const MAX_FRAME: usize = 16 * 1024 * 1024;

#[derive(Debug, PartialEq)]
pub enum Request {
    Ping,
    Eval(String),
    Interrupt,
}

#[derive(Debug, Default, PartialEq)]
pub struct Reply {
    pub value: String,
    pub out: String,
    pub err: String,
    pub error: String,
}

fn invalid() -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, "Invalid Rust IPC frame")
}

fn frame(mut stream: impl Write, id: u64, op: u8, fields: &[&str]) -> io::Result<()> {
    let size = 9 + fields.iter().map(|s| 4 + s.len()).sum::<usize>();
    if size > MAX_FRAME {
        return Err(invalid());
    }
    let mut buf = Vec::with_capacity(4 + size);
    buf.extend((size as u32).to_le_bytes());
    buf.extend(id.to_le_bytes());
    buf.push(op);
    for field in fields {
        buf.extend((field.len() as u32).to_le_bytes());
        buf.extend(field.as_bytes());
    }
    stream.write_all(&buf)
}

fn number(mut stream: impl Read) -> io::Result<usize> {
    let mut n = [0; 4];
    stream.read_exact(&mut n)?;
    Ok(u32::from_le_bytes(n) as usize)
}

fn receive(mut stream: impl Read) -> io::Result<(u64, u8, Vec<String>)> {
    let size = number(&mut stream)?;
    if !(9..=MAX_FRAME).contains(&size) {
        return Err(invalid());
    }
    let mut buf = vec![0; size];
    stream.read_exact(&mut buf)?;
    let (id, rest) = buf.split_first_chunk().ok_or_else(invalid)?;
    let (&op, mut rest) = rest.split_first().ok_or_else(invalid)?;
    let mut fields = Vec::new();
    while !rest.is_empty() {
        if fields.len() == 4 {
            return Err(invalid());
        }
        let len = number(&mut rest)?;
        let (field, tail) = rest.split_at_checked(len).ok_or_else(invalid)?;
        fields.push(String::from_utf8(field.to_vec()).map_err(|_| invalid())?);
        rest = tail;
    }
    Ok((u64::from_le_bytes(*id), op, fields))
}

impl Request {
    pub fn send(&self, stream: impl Write, id: u64) -> io::Result<()> {
        match self {
            Self::Ping => frame(stream, id, 0, &[]),
            Self::Eval(code) => frame(stream, id, 1, &[code]),
            Self::Interrupt => frame(stream, id, 2, &[]),
        }
    }
    pub fn read(stream: impl Read) -> io::Result<(u64, Self)> {
        let (id, op, mut fields) = receive(stream)?;
        let request = match (op, fields.len()) {
            (0, 0) => Self::Ping,
            (1, 1) => Self::Eval(fields.pop().unwrap_or_default()),
            (2, 0) => Self::Interrupt,
            _ => return Err(invalid()),
        };
        Ok((id, request))
    }
}

impl Reply {
    pub fn failed(error: String) -> Self {
        Self {
            error,
            ..Self::default()
        }
    }
    pub fn send(&self, stream: impl Write, id: u64) -> io::Result<()> {
        frame(
            stream,
            id,
            3,
            &[&self.value, &self.out, &self.err, &self.error],
        )
    }
    pub fn read(stream: impl Read) -> io::Result<(u64, Self)> {
        let (id, op, fields) = receive(stream)?;
        if op != 3 {
            return Err(invalid());
        }
        let [value, out, err, error] = fields.try_into().map_err(|_| invalid())?;
        Ok((
            id,
            Self {
                value,
                out,
                err,
                error,
            },
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn binary_frames_preserve_boundaries() {
        let mut bytes = Vec::new();
        let eval = Request::Eval("a\n\0🦀".into());
        eval.send(&mut bytes, 42).unwrap();
        Request::Ping.send(&mut bytes, 43).unwrap();
        let mut input = bytes.as_slice();
        assert_eq!(Request::read(&mut input).unwrap(), (42, eval));
        assert_eq!(Request::read(&mut input).unwrap(), (43, Request::Ping));
        assert!(input.is_empty());
        let error = Reply::failed("bad input".into());
        let mut reply = Vec::new();
        error.send(&mut reply, 42).unwrap();
        assert_eq!(Reply::read(&reply[..]).unwrap(), (42, error));
        assert!(Request::read(&u32::MAX.to_le_bytes()[..]).is_err());
        assert!(Request::read(&bytes[..10]).is_err());
    }
}
