use std::{
    fs,
    io::{self, Read, Write},
    path::{Path, PathBuf},
};
use vis_contract::web::WebBrand;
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

/// The kept brand. A file that is no brand gives the default.
fn brand(path: &Path) -> io::Result<WebBrand> {
    let bytes = optional_read(path, 2 * 1024 * 1024)?;
    let brand = bytes.and_then(|data| serde_json::from_slice(&data).ok());
    let mut brand: WebBrand = brand.unwrap_or_default();
    if rename_colors(&mut brand) {
        write_brand(path, &brand)?;
    }
    Ok(brand)
}

fn save_brand(path: &Path, brand: Option<&WebBrand>) -> io::Result<()> {
    if let Some(brand) = brand {
        return write_brand(path, brand);
    }
    match fs::remove_file(path) {
        Err(error) if error.kind() != io::ErrorKind::NotFound => Err(error),
        Ok(()) | Err(_) => Ok(()),
    }
}

/// Moves the colors of an older brand to their public names. True when a name changed.
fn rename_colors(brand: &mut WebBrand) -> bool {
    /// Older names that painted nothing.
    const DROPPED: &[&str] = &[
        "--answer-sep-bg",
        "--dialog-shadow",
        "--iteration-header-bg",
        "--iteration-header-fg",
        "--link-arrow-fg",
        "--link-hover-bg",
        "--link-url-fg",
        "--md-summary-bg",
        "--md-summary-fg",
        "--result-highlight-fg",
        "--secondary",
    ];
    let Some(colors) = brand.theme.as_mut().and_then(|theme| theme.colors.as_mut()) else {
        return false;
    };
    if colors.keys().all(|name| name.starts_with("--vis-color-")) {
        return false;
    }
    *colors = std::mem::take(colors)
        .into_iter()
        .filter(|(name, _)| !DROPPED.contains(&name.as_str()))
        .map(|(name, color)| match name.strip_prefix("--") {
            Some(role) if !role.starts_with("vis-color-") => (format!("--vis-color-{role}"), color),
            _ => (name, color),
        })
        .collect();
    true
}

fn write_brand(path: &Path, brand: &WebBrand) -> io::Result<()> {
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
        file.write_all(&vis_codec::json::to_vec(brand)?)?;
        drop(file);
        fs::rename(&temp, path)
    })();
    if result.is_err() {
        let _ = fs::remove_file(&temp);
    }
    result
}

#[cfg(test)]
#[test]
fn a_saved_brand_moves_to_the_public_color_names_once() {
    use serde_json::{Value, json};

    let dir = std::env::temp_dir().join(format!("vis-brand-{}", std::process::id()));
    let path = dir.join("web-brand.json");
    fs::create_dir_all(&dir).unwrap();
    let old = json!({"name": "Acme", "theme": {"base": "vis-dark", "colors": {
        "--bg": "#101010", "--link-fg": "#202020", "--secondary": "#303030"}}});
    fs::write(&path, old.to_string()).unwrap();
    let new = json!({"name": "Acme", "theme": {"base": "vis-dark", "colors": {
        "--vis-color-bg": "#101010", "--vis-color-link-fg": "#202020"}}});
    assert_eq!(json!(brand(&path).unwrap()), new);
    let saved: Value = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
    assert_eq!(saved, new);
    let mut kept = brand(&path).unwrap();
    assert!(!rename_colors(&mut kept));
    save_brand(&path, None).unwrap();
    save_brand(&path, None).unwrap();
    assert_eq!(brand(&path).unwrap(), WebBrand::default());
    fs::remove_dir_all(dir).unwrap();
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

    fn brand(&self) -> ApiFuture<'_, WebBrand> {
        let path = self.brand.clone();
        Box::pin(stored(move || brand(&path)))
    }

    fn save_brand(&self, brand: Option<WebBrand>) -> ApiFuture<'_, ()> {
        let path = self.brand.clone();
        Box::pin(stored(move || save_brand(&path, brand.as_ref())))
    }
}

/// Run `work` on the file of the brand, away from the async threads.
async fn stored<T: Send + 'static>(
    work: impl FnOnce() -> io::Result<T> + Send + 'static,
) -> Result<T, ApiError> {
    let done = tokio::task::spawn_blocking(work).await;
    done.ok()
        .and_then(Result::ok)
        .ok_or_else(|| ApiError::new(500, "internal-error", "Cannot read or write the web brand."))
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
async fn the_gateway_serves_the_bundled_web_app() {
    use vis_gateway_core::services::SessionHost;

    if std::env::var_os("VIS_TEST_BUNDLED_EXPORT").is_some() {
        let host = crate::server::NativeSessionHost::default();
        assert_eq!(
            host.transcript_template().await.unwrap().as_deref(),
            Some("page")
        );
        let get = async |path: &str| {
            let mut headers = hyper::HeaderMap::new();
            headers.insert("accept-encoding", "gzip, br".parse().unwrap());
            let response = web_asset(&hyper::Method::GET, path, &headers).await;
            let headers = response.unwrap().headers;
            ["cache-control", "content-encoding"].map(|name| headers.get(name).map(str::to_owned))
        };
        let kept = "public, max-age=31536000, immutable".to_owned();
        assert_eq!(
            get("/assets/app-C9xK2_aB.js").await,
            [Some(kept), Some("gzip".into())]
        );
        assert_eq!(get("/").await, [Some("no-cache".into()), None]);
        return;
    }
    let bundle = std::env::temp_dir().join(format!("vis-export-{}", std::process::id()));
    let web = bundle.join("vis-web");
    fs::create_dir_all(web.join("assets")).unwrap();
    fs::write(web.join("assets/app-C9xK2_aB.js"), "let a;".repeat(1000)).unwrap();
    fs::write(web.join("index.html"), "ready").unwrap();
    fs::write(web.join("transcript-export.html"), "page").unwrap();
    let engine = bundle.join("vis-agent");
    assert_eq!(bundled_web(&engine), Some(web.clone()));
    // A second process, so no other test sees the changed environment.
    let status = std::process::Command::new(std::env::current_exe().unwrap())
        .arg("the_gateway_serves_the_bundled_web_app")
        .env("VIS_WEB_DIR", web)
        .env("VIS_TEST_BUNDLED_EXPORT", "1")
        .status();
    fs::create_dir(bundle.join("vis-web-dev")).unwrap();
    fs::write(bundle.join("vis-web-dev/index.html"), "dev").unwrap();
    assert_eq!(bundled_web(&engine), Some(bundle.join("vis-web-dev")));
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

/// The web build puts a hash of the content in the name, as in `assets/index-C9xK2_aB.js`.
/// Eight lower-case letters can be a word of a plain name, so they do not count.
fn is_named_by_content(file: &str) -> bool {
    file.strip_prefix("assets/")
        .and_then(|name| name.rsplit_once('.'))
        .and_then(|(stem, _)| stem.as_bytes().split_last_chunk::<9>())
        .is_some_and(|(name, [dash, hash @ ..])| {
            !name.is_empty() && *dash == b'-' && !hash.iter().all(u8::is_ascii_lowercase)
        })
}

pub(crate) async fn web_asset(
    method: &hyper::Method,
    path: &str,
    headers: &hyper::HeaderMap,
) -> Option<vis_gateway_core::Response> {
    let (file, mime) = web_file(path)?;
    // A browser keeps a file whose name changes with its content. It asks for the others again.
    let cache = if is_named_by_content(file) {
        "public, max-age=31536000, immutable"
    } else {
        "no-cache"
    };
    let file = file.to_owned();
    let head = method == hyper::Method::HEAD;
    let mut request = vis_gateway_core::Request::new(method.as_str(), path);
    for name in ["accept-encoding", "range"] {
        if let Some(value) = headers.get(name).and_then(|value| value.to_str().ok()) {
            request.headers.insert(name, value.to_owned());
        }
    }
    let mut response = tokio::task::spawn_blocking(move || {
        let root = web_root()?;
        let file = root.join(file).canonicalize().ok()?;
        if !file.starts_with(&root) {
            return None;
        }
        let bytes = optional_read(&file, 32 * 1024 * 1024).ok().flatten()?;
        if head {
            let mut response = vis_gateway_core::Response::empty(200);
            response.headers.insert("content-type", mime);
            let len = bytes.len().to_string();
            response.headers.insert("content-length", len);
            return Some(response);
        }
        let mut response = vis_gateway_core::Response::bytes(200, mime, bytes);
        vis_gateway_core::coding::compress(&request, &mut response);
        Some(response)
    })
    .await
    .ok()??;
    response.headers.insert("cache-control", cache);
    response.headers.insert("vary", "accept-encoding");
    response.headers.insert("x-content-type-options", "nosniff");
    response.headers.insert("referrer-policy", "no-referrer");
    Some(response)
}

#[cfg(test)]
mod web_tests {
    use super::*;

    #[test]
    fn only_names_with_a_content_hash_are_kept() {
        for file in [
            "assets/index-C9xK2_aB.js",
            "assets/KaTeX_Main-Regular-B22Nviop.woff2",
            "assets/mermaid-core--x3Yz-_1.js",
        ] {
            assert!(is_named_by_content(file), "{file}");
        }
        for file in [
            "index.html",
            "sw.js",
            "vis-logo.png",
            "assets/vis.svg",
            "assets/vis-icon.svg",
            "assets/apple-touch-icon.png",
            "assets/icon-maskable.png",
            "assets/-C9xK2_aB.js",
            "vis-C9xK2_aB.js",
        ] {
            assert!(!is_named_by_content(file), "{file}");
        }
    }

    #[test]
    fn web_files_do_not_include_config_or_traversal() {
        assert_eq!(web_file("/").unwrap().0, "index.html");
        assert_eq!(
            web_file("/assets/index-z1.js").unwrap().1,
            "text/javascript; charset=utf-8"
        );
        assert_eq!(web_file("/vis-logo.png").unwrap().1, "image/png");
        // The web build registers `/sw.js`, so the gateway must serve it.
        assert_eq!(
            web_file("/sw.js").unwrap().1,
            "text/javascript; charset=utf-8"
        );
        for path in [
            "/sw.js/../config.json",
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
