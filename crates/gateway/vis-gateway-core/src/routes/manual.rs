use crate::{
    ApiError, Gateway, Header, HeaderText, Method, Param, Params, Request, Response,
    services::ApiFuture,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/docs", page),
    (Method::Get, "/docs/*path", page),
];

fn page<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let missing = || ApiError::new(404, "not-found", "no such doc");
        let raw = p.get(Param::Path).unwrap_or_default().trim_end_matches('/');
        let path = crate::http::decode(raw, false).ok_or_else(missing)?;
        if !path.is_empty() && !safe_path(&path) {
            return Err(missing());
        }
        if let Some(to) = moved(&path) {
            return Ok(redirect(to));
        }
        let site = g.services().site.as_ref().ok_or_else(missing)?;
        let asset = path.strip_prefix("assets/");
        let (file, media, cache, markdown) = if let Some(asset) = asset {
            let (media, cache) = if asset == "search.json" {
                ("application/json; charset=utf-8", Some("no-store"))
            } else {
                (
                    asset_media(asset),
                    Some("public,max-age=31536000,immutable"),
                )
            };
            (path.to_string(), media, cache, None)
        } else {
            let slug = if path.is_empty() { "index" } else { &path };
            let doc = slug.strip_suffix(".md");
            let file = format!(
                "{}.html",
                doc.or_else(|| slug.strip_suffix(".html")).unwrap_or(slug)
            );
            (file, "text/html; charset=utf-8", None, doc)
        };
        let bytes = site.doc(file).await?.ok_or_else(missing)?;
        if asset.is_none() {
            if let Some(target) = runtime_alias(&bytes) {
                return Ok(redirect(target.to_owned()));
            }
            if let Some(slug) = markdown {
                return Ok(redirect(format!("/docs/{slug}")));
            }
            if path.ends_with(".html") {
                return Err(missing());
            }
        }
        let mut answer = Response::bytes(200, media, bytes);
        if let Some(cache) = cache {
            answer.headers.insert(Header::CacheControl, cache);
        }
        Ok(answer)
    })
}

fn safe_path(path: &str) -> bool {
    path.split('/').all(|segment| {
        !matches!(segment, "" | "." | "..")
            && segment
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b"._-".contains(&b))
    })
}

fn asset_media(path: &str) -> &'static str {
    match path.rsplit_once('.').map(|(_, ext)| ext) {
        Some("woff2") => "font/woff2",
        Some("png") => "image/png",
        Some("svg") => "image/svg+xml",
        Some("mmd") => "text/plain; charset=utf-8",
        Some("js") => "text/javascript; charset=utf-8",
        _ => "application/octet-stream",
    }
}

fn moved(path: &str) -> Option<HeaderText> {
    let slug = path
        .strip_suffix(".md")
        .or_else(|| path.strip_suffix(".html"))
        .unwrap_or(path);
    Some(match slug {
        "context-and-prompts" => "/docs/project-instructions".into(),
        "exporting-sessions" | "queue-and-cancel" => "/docs/sessions".into(),
        "gateway" | "http-api" => "/docs".into(),
        "motivation" => "/docs/rationale".into(),
        "token-optimization" => "/docs/context-management".into(),
        _ => {
            let (old, topic) = slug.split_once('-')?;
            if !matches!(old, "python" | "http")
                || !matches!(
                    topic,
                    "automations"
                        | "configuration"
                        | "context-management"
                        | "council"
                        | "project-instructions"
                        | "sessions"
                )
            {
                return None;
            }
            format!("/docs/{topic}-api").into()
        }
    })
}

fn runtime_alias(bytes: &[u8]) -> Option<&str> {
    if bytes.len() > 146 {
        return None;
    }
    let target = std::str::from_utf8(bytes).ok()?;
    let path = target.strip_prefix("/docs/")?;
    let (id, slug) = path.strip_prefix("runtime.")?.split_once('.')?;
    (!id.is_empty()
        && !slug.is_empty()
        && !slug.contains('.')
        && !path.contains('/')
        && safe_path(path))
    .then_some(target)
}

fn redirect(to: impl Into<HeaderText>) -> Response {
    let mut response = Response::empty(301);
    response.headers.insert(Header::Location, to);
    response
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn documentation_paths_do_not_leave_the_bundle() {
        assert!(safe_path("assets/subdir/a.svg"));
        for path in [
            "assets/../index",
            "assets//file",
            "assets/C:filename",
            "assets/\\file",
        ] {
            assert!(!safe_path(path));
        }
        assert_eq!(
            moved("http-context-management.md").as_deref(),
            Some("/docs/context-management-api")
        );
        assert_eq!(moved("assets/http-api"), None);
        assert_eq!(
            runtime_alias(b"/docs/runtime.example.one"),
            Some("/docs/runtime.example.one")
        );
        for invalid in [
            "https://example.com",
            "/docs/runtime.id.one/../two",
            "/docs/runtime.id.one.html",
            "/docs/runtime..one",
            "/docs/runtime.id.x\n",
        ] {
            assert_eq!(runtime_alias(invalid.as_bytes()), None);
        }
    }
}
