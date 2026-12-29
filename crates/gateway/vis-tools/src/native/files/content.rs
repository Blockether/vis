use super::*;
use std::{
    io::{Seek, SeekFrom},
    sync::Condvar,
};
use vis_gateway_core::{Body, Header, byte_range};

pub(super) fn media(data: &[u8]) -> Option<&'static str> {
    let at = |i: usize, s: &[u8]| data.get(i..).is_some_and(|tail| tail.starts_with(s));
    let bmff = data.get(8..12).filter(|_| at(4, b"ftyp"));
    Some(if at(0, b"ID3") {
        "audio/mpeg"
    } else if matches!(data, [0xff, b, ..] if b & 0xf6 == 0xf0) {
        "audio/aac"
    } else if matches!(data, [0xff, b, c, _, ..] if b & 0xe0 == 0xe0 && b & 0x18 != 8
        && matches!(b & 6, 2 | 4) && c & 0xf0 != 0xf0 && c & 0x0c != 0x0c)
    {
        "audio/mpeg"
    } else if at(0, b"RIFF") && at(8, b"WAVE") {
        "audio/wav"
    } else if at(0, b"FORM") && (at(8, b"AIFF") || at(8, b"AIFC")) {
        "audio/aiff"
    } else if at(0, b"caff") {
        "audio/x-caf"
    } else if at(0, b"#!AMR") {
        "audio/amr"
    } else if at(0, b"OggS") {
        "audio/ogg"
    } else if at(0, b"fLaC") {
        "audio/flac"
    } else if let Some(brand) = bmff {
        match brand.to_ascii_lowercase().as_slice() {
            b"m4a " | b"m4b " | b"m4p " | b"m4r " | b"f4a " | b"f4b " | b"aac " => "audio/mp4",
            b"heic" | b"heix" | b"heim" | b"heis" | b"hevc" | b"hevx" | b"mif1" | b"msf1"
            | b"avif" | b"avis" => return None,
            b"qt  " => "video/quicktime",
            _ => "video/mp4",
        }
    } else if at(0, b"\x1aE\xdf\xa3") {
        if data.windows(4).any(|s| s == b"webm") {
            "video/webm"
        } else {
            "video/x-matroska"
        }
    } else {
        return None;
    })
}

pub(super) struct Answer {
    file: File,
    status: u16,
    media: String,
    cache: &'static str,
    disposition: Option<String>,
    range: Option<String>,
    length: u64,
}

impl FileGrant {
    pub(super) fn open_content(&self, path: &str, exact: bool) -> Result<(File, Stat), ApiError> {
        let resolved = self.path(path, Access::Read, false)?;
        // A ticket names a plain absolute path; a symlinked folder in it may resolve.
        if exact
            && (!Path::new(path).is_absolute()
                || lexical(Path::new(path)).as_os_str() != OsStr::new(path))
        {
            return Err(ApiError::new(
                401,
                "invalid-ticket",
                "missing or invalid content ticket",
            ));
        }
        self.read(&resolved)
    }

    pub(super) fn open_answer(
        &self,
        call: FileContent,
        range: Option<&str>,
        download: bool,
    ) -> Result<Answer, ApiError> {
        let (mut file, stat, media, cache, disposition) = match call {
            FileContent::Preview { path } => {
                let (mut file, stat) = self.open_content(&path, true)?;
                let mut head = Vec::new();
                (&mut file)
                    .take(4096)
                    .read_to_end(&mut head)
                    .map_err(io_error)?;
                let media = media(&head).ok_or_else(|| {
                    ApiError::new(
                        415,
                        "unsupported-media-type",
                        "that file is not audio or video",
                    )
                    .detail(|error| error.path = Some(path))
                })?;
                (file, stat, media.into(), "private", None)
            }
            FileContent::Reference {
                path,
                media_type,
                filename,
            } => {
                let (file, stat) = self.open_content(&path, false)?;
                let media = if media_type.trim().is_empty()
                    || media_type.bytes().any(|b| !(32..127).contains(&b))
                {
                    "application/octet-stream".into()
                } else {
                    media_type
                };
                let name = filename
                    .as_deref()
                    .or_else(|| Path::new(&path).file_name()?.to_str())
                    .unwrap_or("attachment");
                (
                    file,
                    stat,
                    media,
                    "no-store",
                    Some(disposition(name, download)),
                )
            }
        };
        let size = stat.st_size.max(0) as u64;
        let (status, range, start, length) = match range.and_then(|h| byte_range(h, size)) {
            Some(Ok((start, end))) => (
                206,
                Some(format!("bytes {start}-{end}/{size}")),
                start,
                end - start + 1,
            ),
            Some(Err(_)) => (416, Some(format!("bytes */{size}")), 0, 0),
            None => (200, None, 0, size),
        };
        file.seek(SeekFrom::Start(start)).map_err(io_error)?;
        Ok(Answer {
            file,
            status,
            media,
            cache,
            disposition,
            range,
            length,
        })
    }
}

fn disposition(name: &str, download: bool) -> String {
    use std::fmt::Write as _;
    let mut value = if download { "attachment" } else { "inline" }.to_owned();
    value.push_str("; filename*=UTF-8''");
    for b in name.bytes() {
        if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'.' | b'_') {
            value.push(char::from(b));
        } else {
            let _ = write!(value, "%{b:02X}");
        }
    }
    value
}

impl Answer {
    pub(super) fn response(self) -> Response {
        let Self {
            file,
            status,
            media,
            cache,
            disposition,
            range,
            length,
        } = self;
        let mut reply = Response::empty(status);
        reply.headers.insert(Header::ContentType, media);
        reply.headers.extend([
            (Header::AcceptRanges, "bytes"),
            (Header::ContentTypeOptions, "nosniff"),
            (Header::ContentSecurityPolicy, "sandbox"),
            (Header::CacheControl, cache),
        ]);
        if let Some(range) = range {
            reply.headers.insert(Header::ContentRange, range);
        }
        if let Some(disposition) = disposition {
            reply
                .headers
                .insert(Header::ContentDisposition, disposition);
        }
        if status != 416 {
            reply
                .headers
                .insert(Header::ContentLength, length.to_string());
        }
        if length > 0 {
            reply.body = match stream(file, length) {
                Ok(body) => body,
                Err(e) => return io_error(e).response(),
            };
        }
        reply
    }
}

#[derive(Default)]
struct Slot {
    chunk: Option<Vec<u8>>,
    waiter: Option<Waker>,
    done: bool,
}

struct Reader(Arc<(Mutex<Slot>, Condvar)>);

impl Reader {
    fn poll(&self, cx: &mut std::task::Context<'_>) -> Poll<Option<Vec<u8>>> {
        let (lock, next) = &*self.0;
        let mut slot = lock
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(bytes) = slot.chunk.take() {
            next.notify_one();
            return Poll::Ready(Some(bytes));
        }
        if slot.done {
            return Poll::Ready(None);
        }
        slot.waiter = Some(cx.waker().clone());
        Poll::Pending
    }
}

impl Drop for Reader {
    fn drop(&mut self) {
        let (lock, next) = &*self.0;
        lock.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .done = true;
        next.notify_one();
    }
}

fn stream(mut file: File, mut length: u64) -> io::Result<Body> {
    let shared = Arc::new((Mutex::new(Slot::default()), Condvar::new()));
    let reader = Reader(shared.clone());
    thread::Builder::new()
        .name("vis-file-stream".into())
        .spawn(move || {
            let (lock, next) = &*shared;
            while length > 0 {
                let mut slot = lock
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                while slot.chunk.is_some() && !slot.done {
                    slot = next
                        .wait(slot)
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                }
                if slot.done {
                    return;
                }
                drop(slot);
                let mut bytes = vec![0; length.min(65536) as usize];
                let read = match file.read(&mut bytes) {
                    Ok(n) if n != 0 => n,
                    _ => break,
                };
                bytes.truncate(read);
                length -= read as u64;
                let waiter = {
                    let mut slot = lock
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    slot.chunk = Some(bytes);
                    slot.waiter.take()
                };
                if let Some(w) = waiter {
                    w.wake();
                }
            }
            let waiter = {
                let mut slot = lock
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                slot.done = true;
                slot.waiter.take()
            };
            if let Some(w) = waiter {
                w.wake();
            }
        })?;
    Ok(Body::from_poll(move |cx| reader.poll(cx)))
}
