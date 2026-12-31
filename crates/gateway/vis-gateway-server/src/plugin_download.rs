//! Read direct plugin sources once. Only compressed native archives go to the
//! launcher's bounded file sink. Keep documents in memory for the gateway API.

use crate::argument;
use hyper::{Uri, http::uri::Scheme};
use std::{
    future::poll_fn,
    io::{self, Write},
    time::Duration,
};
use vis_cli::{Arguments, Name};
use vis_contract::package::Sha256;
use vis_llm_providers::ports::{Header, HttpPort, HttpRequest, Method};

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod platform {
    pub(super) use crate::host::extensions::{open_regular, package::MAX_ARCHIVE};
}
#[cfg(not(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
)))]
mod platform {
    pub(super) const MAX_ARCHIVE: u64 = 0;
    pub(super) fn open_regular(path: &std::path::Path) -> std::io::Result<std::fs::File> {
        std::fs::File::open(path)
    }
}

pub(crate) const PANEL_LIMIT: usize = 16 * 1024 * 1024;

pub(crate) fn is_ustar(bytes: &[u8]) -> bool {
    bytes.get(257..265) == Some(b"ustar\x0000")
}

fn compressed(bytes: &[u8]) -> bool {
    matches!(bytes, [0x1f, 0x8b, 8, _, ..] | [b'P', b'K', 3, 4, ..])
}

/// A pinned Git checkout and a forge release use their own resolvers.
pub fn direct_source(input: &str) -> bool {
    if input.starts_with("github:") || input.starts_with("gitlab:") || input.starts_with("s3://") {
        return false;
    }
    if input.contains("://") || input.starts_with("//") || input.starts_with(r"\\") {
        return true;
    }
    let path = std::path::Path::new(input);
    if path.is_dir()
        || path
            .file_name()
            .is_some_and(|name| name == "vis-extension.json")
    {
        return false;
    }
    input.ends_with(".visplugin") || input.ends_with(".json") || path.is_file()
}

pub(crate) fn review(args: &Arguments) -> io::Result<Option<Sha256>> {
    if !args.flag(Name::Trust) {
        return Err(argument(
            "Review this plugin and pass --trust to vis-agent plugin install or update.",
        ));
    }
    args.value(Name::Sha256)
        .map(str::parse)
        .transpose()
        .map_err(argument)
}

struct Body<'a> {
    bytes: Vec<u8>,
    native: Option<&'a mut dyn Write>,
}

impl Write for Body<'_> {
    fn write(&mut self, data: &[u8]) -> io::Result<usize> {
        let header = 4_usize.saturating_sub(self.bytes.len()).min(data.len());
        let (first, rest) = data.split_at(header);
        self.bytes.extend_from_slice(first);
        if compressed(&self.bytes) {
            let sink = self.native.as_mut().ok_or_else(|| {
                argument("A bare native archive needs vis-agent plugin install SOURCE --trust --sha256 DIGEST.")
            })?;
            if !first.is_empty() {
                sink.write_all(&self.bytes)?;
            }
            sink.write_all(rest)?;
            return Ok(data.len());
        }

        // A single chunk can include both the USTAR marker and the entire body.
        let end = self.bytes.len().saturating_add(rest.len());
        let prefix = 265_usize.saturating_sub(self.bytes.len()).min(rest.len());
        let (head, tail) = rest.split_at(prefix);
        self.bytes.extend_from_slice(head);
        if end > PANEL_LIMIT
            && (!is_ustar(&self.bytes)
                || u64::try_from(end).unwrap_or(u64::MAX) > platform::MAX_ARCHIVE)
        {
            return Err(argument("Plugin package exceeds 16 MiB."));
        }
        self.bytes.extend_from_slice(tail);
        Ok(data.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// A compressed native archive is streamed into the caller's bounded sink.
/// Otherwise return the original file bytes, before parsing or normalization.
pub fn read_plugin(
    input: &str,
    args: &Arguments,
    native: Option<&mut dyn Write>,
) -> io::Result<Option<Vec<u8>>> {
    // An unpinned panel is valid. A compressed archive must stop at its signature.
    let native = review(args)?.and(native);
    let mut body = Body {
        bytes: Vec::new(),
        native,
    };
    if input.contains("://") || input.starts_with("//") || input.starts_with(r"\\") {
        validate_url(input)?;
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?
            .block_on(download(input, &mut body))?;
    } else {
        let mut file = platform::open_regular(std::path::Path::new(input))?;
        if !file.metadata()?.is_file() {
            return Err(argument("Choose a regular plugin file."));
        }
        io::copy(&mut file, &mut body)?;
    }
    Ok((!compressed(&body.bytes)).then_some(body.bytes))
}

fn validate_url(input: &str) -> io::Result<()> {
    let invalid = || argument("Use a direct HTTPS plugin URL without credentials or a fragment.");
    let url = input.parse::<Uri>().map_err(|_| invalid())?;
    let authority = url.authority().ok_or_else(invalid)?;
    if url.scheme() != Some(&Scheme::HTTPS)
        || input.contains(['#', '\\'])
        || authority.as_str().contains(['@', '%'])
        || authority.host().is_empty()
        || (authority.port_u16().is_none() && authority.as_str() != authority.host())
    {
        return Err(invalid());
    }
    Ok(())
}

async fn download(input: &str, body: &mut Body<'_>) -> io::Result<()> {
    use tokio::time::{Instant, timeout_at};
    let http = vis_llm::native::NativeHttp::from_env()?;
    let unavailable = || argument("Could not download the plugin over HTTPS.");
    let deadline = Instant::now()
        .checked_add(Duration::from_secs(20))
        .ok_or_else(unavailable)?;
    let request = HttpRequest {
        method: Method::Get,
        url: input.into(),
        headers: [(Header::Accept, "*/*".into())].into(),
        body: vec![],
    };
    let mut reply = timeout_at(deadline, http.send(request))
        .await
        .map_err(|_| unavailable())?
        .map_err(|_| unavailable())?;
    match reply.status {
        200 => (),
        300..=399 => return Err(argument("Plugin downloads cannot follow redirects.")),
        404 => return Err(argument("The plugin was not found.")),
        _ => return Err(unavailable()),
    }
    loop {
        let until = if compressed(&body.bytes) {
            Instant::now()
                .checked_add(Duration::from_secs(60))
                .ok_or_else(unavailable)?
        } else {
            deadline
        };
        let next = poll_fn(|cx| reply.chunks.as_mut().poll_chunk(cx));
        let Some(chunk) = timeout_at(until, next).await.map_err(|_| unavailable())? else {
            return Ok(());
        };
        body.write_all(&chunk.map_err(|_| unavailable())?)?;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn signatures_split_across_chunks_reach_the_native_sink_once() {
        for archive in [b"PK\x03\x04contents", b"\x1f\x8b\x08\x00contents"] {
            for split in 0..=archive.len() {
                let mut sink = Vec::new();
                let mut body = Body {
                    bytes: Vec::new(),
                    native: Some(&mut sink),
                };
                let (head, tail) = archive.split_at(split);
                body.write_all(head).unwrap();
                body.write_all(tail).unwrap();
                assert!(compressed(&body.bytes));
                assert_eq!(sink, archive);
            }
        }
    }

    #[test]
    fn documents_keep_their_bytes_and_do_not_reach_the_native_sink() {
        let mut sink = Vec::new();
        let mut body = Body {
            bytes: Vec::new(),
            native: Some(&mut sink),
        };
        let document = b" \n{\"test\":true}";
        for chunk in document.chunks(2) {
            body.write_all(chunk).unwrap();
        }
        assert_eq!(body.bytes, document);
        assert!(body.write_all(&vec![0; PANEL_LIMIT]).is_err());
        assert!(sink.is_empty());
    }
}
