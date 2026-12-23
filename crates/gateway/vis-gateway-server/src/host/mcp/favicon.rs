//! Only inventory reads schedule work. Never use MCP credentials or dial a private address.
use image::{ImageFormat, ImageReader, Limits};
use serde::{Deserialize, Serialize};
use std::{
    cell::RefCell, collections::BTreeMap, io::Cursor, path::PathBuf, rc::Rc, time::Duration,
};
use vis_codec::{base64::base64_encode, etag::sha256_hex};
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{Headers, HttpRequest, Method, header};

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
    entries: Rc<RefCell<BTreeMap<String, Entry>>>,
    slots: Rc<tokio::sync::Semaphore>,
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
            entries: Rc::default(),
            slots: Rc::new(tokio::sync::Semaphore::new(4)),
        }
    }

    pub(super) fn lookup(&self, url: &str, enabled: bool) -> (Option<String>, bool) {
        let Some(host) = domain(url) else {
            return (None, false);
        };
        let mut entries = self.entries.borrow_mut();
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
        crate::server::spawn_local(Box::pin(async move {
            let Ok(_slot) = slots.acquire().await else {
                return;
            };
            let mut entry = if let Some(entry) = cached {
                entry
            } else {
                let file = path.clone();
                tokio::task::spawn_blocking(move || {
                    let bytes = std::fs::read(file).ok()?;
                    serde_json::from_slice::<Entry>(&bytes).ok()
                })
                .await
                .ok()
                .flatten()
                .unwrap_or_default()
            };
            if entry.next_at <= now {
                // A failed refresh keeps the last good icon and also starts a cooldown.
                entry.next_at = now.saturating_add(DAY_MS);
                let _ =
                    tokio::time::timeout(Duration::from_secs(6), entry.refresh(&http, &host, now))
                        .await;
                let bytes = serde_json::to_vec(&entry);
                let _ = tokio::task::spawn_blocking(move || {
                    if let (Ok(bytes), Some(parent)) = (bytes, path.parent()) {
                        std::fs::create_dir_all(parent)?;
                        crate::discovery::write_atomic(&path, &bytes)?;
                    }
                    Ok::<_, std::io::Error>(())
                })
                .await;
            }
            store.borrow_mut().insert(host, entry);
        }));
        (icon, true)
    }
}

impl Entry {
    fn request(&self, host: &str) -> HttpRequest {
        let mut headers = Headers::new();
        if self.source == host && self.icon.is_some() {
            if let Some(value) = &self.etag {
                headers.insert("If-None-Match".into(), value.clone());
            }
            if let Some(value) = &self.modified {
                headers.insert("If-Modified-Since".into(), value.clone());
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
        for directive in header(headers, "cache-control")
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
            ("etag", &mut self.etag),
            ("last-modified", &mut self.modified),
        ] {
            if let Some(value) = header(headers, name).filter(|s| s.len() <= 512) {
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
                ("ETag".into(), "previous".into()),
                ("Last-Modified".into(), "date".into()),
                ("Cache-Control".into(), "max-age=0".into()),
            ]),
            1,
        );
        assert_eq!(entry.next_at, DAY_MS + 1);
        let cached: Entry = serde_json::from_slice(&serde_json::to_vec(&entry).unwrap()).unwrap();
        let req = cached.request(&host);
        assert_eq!(req.url, "https://mcp.example.com/favicon.ico");
        assert_eq!(req.headers["If-None-Match"], "previous");
        assert_eq!(req.headers["If-Modified-Since"], "date");
        assert!(cached.request("example.com").headers.is_empty());
        entry.revalidate(&Headers::new(), DAY_MS + 2);
        assert_eq!(entry.icon.as_deref(), Some("png"));
        assert_eq!(entry.etag.as_deref(), Some("previous"));
        entry.revalidate(
            &Headers::from([("Cache-Control".into(), "no-store".into())]),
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
