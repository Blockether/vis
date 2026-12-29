//! Only inventory reads schedule work. Never use MCP credentials or dial a private address.
use image::{ImageFormat, ImageReader, Limits};
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, io::Cursor, path::PathBuf, sync::Arc, time::Duration};
use vis_codec::{etag::sha256_hex, lock::Lock};
use vis_contract::base64::base64_encode;
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{Header, Headers, HttpRequest, Method};

const DAY_MS: u64 = 86_400_000;
const LIMIT: usize = 256 * 1024;

#[derive(Clone, Default, Serialize, Deserialize)]
struct Entry {
    icon: Option<String>,
    source: String,
    etag: Option<String>,
    modified: Option<String>,
    next_at: u64,
    #[serde(skip)]
    pending: bool,
}

pub(super) struct Cache {
    root: PathBuf,
    http: NativeHttp,
    entries: Arc<Lock<BTreeMap<String, Entry>>>,
    slots: Arc<tokio::sync::Semaphore>,
}

fn domain(url: &str) -> Option<String> {
    let uri = url.parse::<hyper::Uri>().ok()?;
    let host = uri.host()?.to_ascii_lowercase();
    if uri.scheme_str() != Some("https")
        || !host.contains('.')
        || host.parse::<std::net::IpAddr>().is_ok()
        || !host
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'.' | b'-'))
        || ![host.clone(), format!("{host}:443")]
            .iter()
            .any(|a| a.eq_ignore_ascii_case(uri.authority().map_or("", |v| v.as_str())))
    {
        return None;
    }
    Some(host)
}

impl Cache {
    pub(super) fn new(home: &str, http: NativeHttp) -> Self {
        Self {
            root: PathBuf::from(home).join("cache/mcp-icons"),
            http,
            entries: Arc::default(),
            slots: Arc::new(tokio::sync::Semaphore::new(4)),
        }
    }

    pub(super) fn lookup(&self, url: &str, enabled: bool) -> (Option<String>, bool) {
        let Some(host) = domain(url) else {
            return (None, false);
        };
        let mut entries = self.entries.lock();
        let now = crate::server::wall_ms();
        let previous = entries.get(&host);
        if !enabled || previous.is_some_and(|e| e.pending || e.next_at > now) {
            return (
                previous.and_then(|e| e.icon.clone()),
                previous.is_some_and(|e| e.pending),
            );
        }
        let cached = previous.cloned();
        let icon = cached.as_ref().and_then(|e| e.icon.clone());
        entries.entry(host.clone()).or_default().pending = true;
        let path = self.root.join(sha256_hex(host.as_bytes()));
        let http = self.http.clone();
        let slots = self.slots.clone();
        let store = self.entries.clone();
        crate::server::spawn(Box::pin(async move {
            let Ok(_slot) = slots.acquire().await else {
                return;
            };
            let mut entry = match cached {
                Some(entry) => entry,
                None => Entry::saved(path.clone()).await,
            };
            if entry.next_at <= now {
                // A failed refresh keeps the last good icon and also starts a cooldown.
                entry.next_at = now.saturating_add(DAY_MS);
                let _ =
                    tokio::time::timeout(Duration::from_secs(6), entry.refresh(&http, &host, now))
                        .await;
                let bytes = vis_codec::json::to_vec(&entry);
                let _ = tokio::task::spawn_blocking(move || {
                    if let (Ok(bytes), Some(parent)) = (bytes, path.parent()) {
                        std::fs::create_dir_all(parent)?;
                        crate::discovery::write_atomic(&path, &bytes)?;
                    }
                    Ok::<_, std::io::Error>(())
                })
                .await;
            }
            store.lock().insert(host, entry);
        }));
        (icon, true)
    }
}

impl Entry {
    async fn saved(file: PathBuf) -> Self {
        let read = move || {
            let bytes = std::fs::read(file).ok()?;
            serde_json::from_slice(&bytes).ok()
        };
        let entry = tokio::task::spawn_blocking(read).await;
        entry.ok().flatten().unwrap_or_default()
    }

    fn request(&self, host: &str) -> HttpRequest {
        let mut headers = Headers::new();
        if self.source == host && self.icon.is_some() {
            if let Some(value) = &self.etag {
                headers.insert(Header::IfNoneMatch, value.clone());
            }
            if let Some(value) = &self.modified {
                headers.insert(Header::IfModifiedSince, value.clone());
            }
        }
        HttpRequest {
            method: Method::Get,
            url: format!("https://{host}/favicon.ico"),
            headers,
            body: Vec::new(),
        }
    }

    async fn refresh(&mut self, http: &NativeHttp, host: &str, now: u64) {
        let parent = host.strip_prefix("mcp.").filter(|h| h.contains('.'));
        for source in std::iter::once(host).chain(parent) {
            let Ok((status, headers, bytes)) =
                http.public_https_bytes(self.request(source), LIMIT).await
            else {
                return;
            };
            if status == 404 {
                continue;
            }
            if status == 200 {
                let Ok(Some(icon)) = tokio::task::spawn_blocking(move || png(&bytes)).await else {
                    return;
                };
                *self = Self {
                    icon: Some(icon),
                    source: source.to_owned(),
                    ..Self::default()
                };
            } else if status != 304 || self.source != source {
                return;
            }
            self.revalidate(&headers, now);
            return;
        }
        *self = Self {
            next_at: now.saturating_add(DAY_MS),
            ..Self::default()
        };
    }

    fn revalidate(&mut self, headers: &Headers, now: u64) {
        let mut ttl = DAY_MS;
        for directive in headers
            .get(Header::CacheControl)
            .unwrap_or_default()
            .split(',')
        {
            let key = directive.trim().to_ascii_lowercase();
            if key == "no-store" {
                *self = Self {
                    next_at: now.saturating_add(DAY_MS),
                    ..Self::default()
                };
                return;
            }
            if let Some(age) = key
                .strip_prefix("max-age=")
                .and_then(|s| s.parse::<u64>().ok())
            {
                ttl = age.saturating_mul(1000).clamp(DAY_MS, 7 * DAY_MS);
            }
        }
        self.next_at = now.saturating_add(ttl);
        for (name, slot) in [
            (Header::Etag, &mut self.etag),
            (Header::LastModified, &mut self.modified),
        ] {
            if let Some(value) = headers.get(name).filter(|s| s.len() <= 512) {
                *slot = Some(value.to_owned());
            }
        }
    }
}

fn png(bytes: &[u8]) -> Option<String> {
    let mut reader = ImageReader::new(Cursor::new(bytes))
        .with_guessed_format()
        .ok()?;
    if !matches!(
        reader.format(),
        Some(ImageFormat::Ico | ImageFormat::Png | ImageFormat::Jpeg | ImageFormat::WebP)
    ) {
        return None;
    }
    let mut limits = Limits::default();
    limits.max_image_width = Some(512);
    limits.max_image_height = Some(512);
    limits.max_alloc = Some(8 * 1024 * 1024);
    reader.limits(limits);
    let icon = reader.decode().ok()?.thumbnail(32, 32).to_rgba8();
    let mut out = Cursor::new(Vec::new());
    icon.write_to(&mut out, ImageFormat::Png).ok()?;
    Some(format!(
        "data:image/png;base64,{}",
        base64_encode(out.get_ref())
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn favicon_only_uses_the_public_origin_and_its_own_validators() {
        for url in [
            "http://mcp.example.com",
            "https://127.0.0.1",
            "https://localhost",
            "https://user:pass@example.com",
            "https://example.com:8443",
        ] {
            assert_eq!(domain(url), None);
        }
        let host = domain("https://MCP.example.com:443/tools?token=private").unwrap();
        let mut entry = Entry {
            source: host.clone(),
            icon: Some("png".into()),
            ..Entry::default()
        };
        entry.revalidate(
            &Headers::from([
                (Header::Etag, "previous".into()),
                (Header::LastModified, "date".into()),
                (Header::CacheControl, "max-age=0".into()),
            ]),
            1,
        );
        assert_eq!(entry.next_at, DAY_MS + 1);
        let cached: Entry = serde_json::from_slice(&serde_json::to_vec(&entry).unwrap()).unwrap();
        let req = cached.request(&host);
        assert_eq!(req.url, "https://mcp.example.com/favicon.ico");
        assert_eq!(req.headers.get(Header::IfNoneMatch).unwrap(), "previous");
        assert_eq!(req.headers.get(Header::IfModifiedSince).unwrap(), "date");
        assert!(cached.request("example.com").headers.is_empty());
        entry.revalidate(&Headers::new(), DAY_MS + 2);
        assert_eq!(entry.icon.as_deref(), Some("png"));
        assert_eq!(entry.etag.as_deref(), Some("previous"));
        entry.revalidate(
            &Headers::from([(Header::CacheControl, "no-store".into())]),
            3,
        );
        assert!(entry.icon.is_none());
    }

    #[test]
    fn favicon_reencodes_only_small_images() {
        assert!(png(b"<svg/>").is_none());
        assert!(png(&crate::image_fit::tests::png(513, 5)).is_none());
        assert!(
            png(&crate::image_fit::tests::png(16, 16))
                .unwrap()
                .starts_with("data:image/png;base64,")
        );
        let mut ico = Cursor::new(Vec::new());
        image::DynamicImage::new_rgba8(32, 32)
            .write_to(&mut ico, ImageFormat::Ico)
            .unwrap();
        assert!(png(ico.get_ref()).is_some());
    }
}
