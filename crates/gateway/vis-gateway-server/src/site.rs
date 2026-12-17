use serde_json::{Value, json};
use std::{
    fs,
    io::{self, Read, Write},
    path::{Path, PathBuf},
};
use vis_gateway_core::{
    ApiError,
    services::{ApiFuture, SiteHost},
};

pub(crate) struct NativeSite {
    docs: Option<PathBuf>,
    brand: PathBuf,
}

impl NativeSite {
    pub(crate) fn new(home: &Path) -> Self {
        let docs = vis_tools::native::manual_dir();
        Self {
            docs,
            brand: home.join("gateway/web-brand.json"),
        }
    }
}

fn optional_read(path: &Path, limit: u64) -> io::Result<Option<Vec<u8>>> {
    let file = match fs::File::open(path) {
        Ok(file) => file,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    };
    if !file.metadata()?.is_file() {
        return Ok(None);
    }
    let mut bytes = Vec::new();
    file.take(limit + 1).read_to_end(&mut bytes)?;
    if bytes.len() as u64 > limit {
        return Err(io::Error::other("Site file is too large."));
    }
    Ok(Some(bytes))
}

fn brand(path: &Path, change: Option<Option<Value>>) -> io::Result<Value> {
    let Some(change) = change else {
        let bytes = optional_read(path, 2 * 1024 * 1024)?;
        return Ok(bytes
            .and_then(|data| serde_json::from_slice(&data).ok())
            .unwrap_or_else(|| json!({})));
    };
    let Some(value) = change else {
        match fs::remove_file(path) {
            Ok(()) => (),
            Err(error) if error.kind() == io::ErrorKind::NotFound => (),
            Err(error) => return Err(error),
        }
        return Ok(json!({}));
    };
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }
    let mut raw = [0; 8];
    getrandom::fill(&mut raw)
        .map_err(|_| io::Error::other("Cannot allocate a brand file name."))?;
    let temp = path.with_extension(format!("{:016x}.tmp", u64::from_ne_bytes(raw)));
    let mut opts = fs::OpenOptions::new();
    opts.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        opts.mode(0o600);
    }
    let result = (|| {
        let mut file = opts.open(&temp)?;
        file.write_all(vis_codec::wire::canonical_json_str(&value).as_bytes())?;
        drop(file);
        fs::rename(&temp, path)
    })();
    if result.is_err() {
        let _ = fs::remove_file(&temp);
    }
    result?;
    Ok(value)
}

impl SiteHost for NativeSite {
    fn doc(&self, relative: String) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move {
            let Some(root) = self.docs.clone() else {
                return Ok(None);
            };
            tokio::task::spawn_blocking(move || {
                let root = root.canonicalize().ok()?;
                let file = root.join(relative).canonicalize().ok()?;
                if !file.starts_with(&root) {
                    return None;
                }
                optional_read(&file, 32 * 1024 * 1024).ok().flatten()
            })
            .await
            .map_err(|_| ApiError::new(500, "internal-error", "Cannot read the manual."))
        })
    }

    fn brand(&self, replace: Option<Option<Value>>) -> ApiFuture<'_, Value> {
        let path = self.brand.clone();
        Box::pin(async move {
            tokio::task::spawn_blocking(move || brand(&path, replace))
                .await
                .ok()
                .and_then(Result::ok)
                .ok_or_else(|| {
                    ApiError::new(500, "internal-error", "Cannot read or write the web brand.")
                })
        })
    }
}

pub(crate) fn web_root() -> Option<PathBuf> {
    let root = std::env::var_os("VIS_WEB_DIR")
        .filter(|dir| !dir.is_empty())
        .map(PathBuf::from)
        .or_else(|| bundled_web(&std::env::current_exe().ok()?))?
        .canonicalize()
        .ok()?;
    let index = root.join("index.html").canonicalize().ok()?;
    (index.starts_with(&root) && index.is_file()).then_some(root)
}

fn bundled_web(engine: &Path) -> Option<PathBuf> {
    let dir = engine.parent()?;
    let dev = dir.join("vis-web-dev");
    Some(if dev.join("index.html").is_file() {
        dev
    } else {
        dir.join("vis-web")
    })
}

#[cfg(test)]
#[tokio::test]
async fn html_export_reads_the_bundled_web_app() {
    use vis_gateway_core::services::SessionHost;

    if std::env::var_os("VIS_TEST_BUNDLED_EXPORT").is_some() {
        let host = crate::server::NativeSessionHost::default();
        assert_eq!(
            host.transcript_template().await.unwrap().as_deref(),
            Some("page")
        );
        return;
    }
    // Run a copy so no other test sees the bundle or a changed environment.
    let bundle = std::env::temp_dir().join(format!("vis-export-{}", std::process::id()));
    let web = bundle.join("vis-web");
    fs::create_dir_all(&web).unwrap();
    fs::write(web.join("index.html"), "ready").unwrap();
    fs::write(web.join("transcript-export.html"), "page").unwrap();
    let engine = bundle
        .join("gateway-test")
        .with_extension(std::env::consts::EXE_EXTENSION);
    fs::copy(std::env::current_exe().unwrap(), &engine).unwrap();
    let mut copy = std::process::Command::new(engine);
    copy.arg("html_export_reads_the_bundled_web_app")
        .env_remove("VIS_WEB_DIR")
        .env("VIS_TEST_BUNDLED_EXPORT", "1");
    // On Linux, a child that another test forks during the copy can hold the file
    // open for writing until it runs its own program.
    let mut status = copy.status();
    for _ in 0..100 {
        match &status {
            Err(error) if error.kind() == std::io::ErrorKind::ExecutableFileBusy => {}
            _ => break,
        }
        tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        status = copy.status();
    }
    fs::remove_dir_all(bundle).unwrap();
    assert!(status.unwrap().success());
}

#[cfg(test)]
#[test]
fn a_running_gateway_finds_a_new_dev_web_build() {
    let bundle = std::env::temp_dir().join(format!("vis-web-{}", std::process::id()));
    let engine = bundle.join("vis-agent-native");
    let dev = bundle.join("vis-web-dev");
    fs::create_dir_all(&dev).unwrap();
    assert_eq!(bundled_web(&engine), Some(bundle.join("vis-web")));
    fs::write(dev.join("index.html"), "ready").unwrap();
    assert_eq!(bundled_web(&engine), Some(dev));
    fs::remove_dir_all(bundle).unwrap();
}

fn web_file(path: &str) -> Option<(&str, &'static str)> {
    if path == "/" {
        return Some(("index.html", "text/html; charset=utf-8"));
    }
    let file = path.strip_prefix('/')?;
    if !(file.starts_with("assets/")
        || matches!(
            file,
            "index.html"
                | "vis-logo.png"
                | "favicon.svg"
                | "favicon.ico"
                | "manifest.webmanifest"
                | "sw.js"
        ))
        || file.split('/').any(|p| {
            p.is_empty()
                || p.starts_with('.')
                || !p
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'.'))
        })
    {
        return None;
    }
    let mime = match file.rsplit_once('.')?.1 {
        "html" if file == "index.html" => "text/html; charset=utf-8",
        "js" | "mjs" => "text/javascript; charset=utf-8",
        "css" => "text/css; charset=utf-8",
        "json" => "application/json",
        "webmanifest" => "application/manifest+json",
        "png" => "image/png",
        "jpg" | "jpeg" => "image/jpeg",
        "svg" => "image/svg+xml",
        "webp" => "image/webp",
        "ico" => "image/x-icon",
        "woff2" => "font/woff2",
        "woff" => "font/woff",
        "ttf" => "font/ttf",
        "wasm" => "application/wasm",
        _ => return None,
    };
    Some((file, mime))
}

pub(crate) async fn web_asset(path: &str, head: bool) -> Option<vis_gateway_core::Response> {
    let (file, mime) = web_file(path)?;
    let file = file.to_owned();
    let bytes = tokio::task::spawn_blocking(move || {
        let root = web_root()?;
        let file = root.join(file).canonicalize().ok()?;
        if !file.starts_with(&root) {
            return None;
        }
        optional_read(&file, 32 * 1024 * 1024).ok().flatten()
    })
    .await
    .ok()??;
    let len = bytes.len();
    let mut response = if head {
        let mut response = vis_gateway_core::Response::empty(200);
        response.headers.insert("content-type", mime);
        response.headers.insert("content-length", len.to_string());
        response
    } else {
        vis_gateway_core::Response::bytes(200, mime, bytes)
    };
    response.headers.insert("cache-control", "no-cache");
    response.headers.insert("x-content-type-options", "nosniff");
    response.headers.insert("referrer-policy", "no-referrer");
    Some(response)
}

#[cfg(test)]
mod web_tests {
    use super::*;

    #[test]
    fn serves_the_service_worker_script() {
        // The web build registers `/sw.js`, so the gateway must serve it.
        assert_eq!(
            web_file("/sw.js"),
            Some(("sw.js", "text/javascript; charset=utf-8"))
        );
        assert!(web_file("/assets/sw.js").is_some());
        assert!(web_file("/sw.js/../config.json").is_none());
    }

    #[test]
    fn serves_the_companion_logo_as_png() {
        assert_eq!(
            web_file("/vis-logo.png"),
            Some(("vis-logo.png", "image/png"))
        );
    }

    #[test]
    fn web_files_do_not_include_config_or_traversal() {
        assert_eq!(web_file("/").unwrap().0, "index.html");
        assert_eq!(
            web_file("/assets/index-z1.js").unwrap().1,
            "text/javascript; charset=utf-8"
        );
        for path in [
            "/config.json",
            "/v1/sessions",
            "/assets/.env",
            "/assets/../index.html",
            "/assets/%2e%2e/index.html",
            "/assets/a\\b.js",
            "/assets/app.html",
        ] {
            assert!(web_file(path).is_none(), "{path}");
        }
    }
}
