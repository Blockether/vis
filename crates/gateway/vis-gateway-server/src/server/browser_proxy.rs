//! Reverse proxy of the dev gateway for the Browser panel of the web Vis.
//!
//! `http://www.wp.pl.vis-page.localhost:17891/` shows `https://www.wp.pl/`. Each site has its own
//! origin, so its scripts reach neither Vis nor another site. A site that refuses frames is shown,
//! but only in a page of this machine: its framing rule is replaced, not only removed.

use http_body_util::{BodyExt, Full, Limited};
use hyper::{
    HeaderMap, Method, Request, Response, StatusCode,
    body::{Body, Bytes},
    header::{self, HeaderName, HeaderValue},
};
use std::time::Duration;
use tokio::time::timeout;
use vis_llm_providers::ports::{Header, Headers, HttpRequest, Method as Verb, PortError};

type Reply = Response<Full<Bytes>>;

/// The only gateway with this proxy: the dev instance of `docs/dev/DEV.md`.
pub(super) const DEV_GATEWAY: u16 = 17890;
const RETRY_AFTER: Duration = Duration::from_secs(8);
const PORT: u16 = 17891;
const SUFFIX: &str = ".vis-page.localhost:17891";
const MOBILE: &str = "__vis_mobile=1";
#[derive(Clone, Copy, PartialEq)]
enum Layout {
    Desktop,
    Mobile,
}

// Keep the site's origin and cookie paths stable. Never forward our layout
// marker or re-encode the site's query (it can be signed).
impl Layout {
    fn split(path: &str) -> (&str, Self) {
        if let Some(prefix) = path.strip_suffix(MOBILE)
            && let Some(clean) = prefix
                .strip_suffix('?')
                .or_else(|| prefix.strip_suffix('&').filter(|p| p.contains('?')))
        {
            return (clean, Self::Mobile);
        }
        (path, Self::Desktop)
    }

    fn mark(self, url: &str) -> String {
        if self == Self::Desktop || url.starts_with('#') || url.is_empty() {
            return url.to_owned();
        }
        let end = url.find('#').unwrap_or(url.len());
        let (path, hash) = url.split_at(end);
        let join = if path.contains('?') { '&' } else { '?' };
        format!("{path}{join}{MOBILE}{hash}")
    }
}

const DESKTOP_AGENT: &str = "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/140.0.0.0 Safari/537.36";
/// Who can frame a page: the site itself and the Vis of this machine.
const FRAMES: &str = "frame-ancestors 'self' http://127.0.0.1:* http://localhost:*";
const MAX_ANSWER: usize = 16 * 1024 * 1024;
const MAX_FORM: usize = 1024 * 1024;
const FETCH_DEST: &str = "sec-fetch-dest";
const MOBILE_HINT: &str = "sec-ch-ua-mobile";
const PHONE_AGENT: &str = "Mozilla/5.0 (Linux; Android 10; K) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/140.0.0.0 Mobile Safari/537.36";

pub(super) async fn run() {
    use hyper::{server::conn::http1, service::service_fn};
    use hyper_util::rt::{TokioIo, TokioTimer};
    use std::{convert::Infallible, net::Ipv4Addr};
    use tokio::{net::TcpListener, task::JoinSet};
    use vis_llm::native::NativeHttp;

    let listener = match TcpListener::bind((Ipv4Addr::LOCALHOST, PORT)).await {
        Ok(listener) => listener,
        Err(error) => {
            glog!("Browser proxy unavailable: {error}");
            return;
        }
    };
    let http = NativeHttp::default();
    let mut connections = JoinSet::new();
    loop {
        tokio::select! {
            _ = connections.join_next(), if !connections.is_empty() => (),
            next = listener.accept(), if connections.len() < 32 => {
                let (socket, _) = match next {
                    Ok(socket) => socket,
                    Err(error) => {
                        glog!("Browser proxy accept: {error}");
                        tokio::time::sleep(Duration::from_millis(250)).await;
                        continue;
                    }
                };
                let http = http.clone();
                connections.spawn(async move {
                    let service = service_fn(move |request| {
                        let http = http.clone();
                        async move {
                            // Dials public addresses only, so no page reaches the local network.
                            let reply = answer(request, RETRY_AFTER, |out| http.public_https_bytes(out, MAX_ANSWER)).await;
                            Ok::<_, Infallible>(reply)
                        }
                    });
                    let serve = http1::Builder::new()
                        .timer(TokioTimer::new())
                        .header_read_timeout(Duration::from_secs(3))
                        .keep_alive(false)
                        .serve_connection(TokioIo::new(socket), service);
                    let _ = timeout(Duration::from_secs(30), serve).await;
                });
            }
        }
    }
}

fn is_site(host: &str) -> bool {
    host.contains('.')
        && host.split('.').all(|label| {
            !label.is_empty()
                && label
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'-')
        })
}

/// The site that the `Host` header names.
fn site(headers: &HeaderMap) -> Option<&str> {
    let host = headers.get(header::HOST)?.to_str().ok()?;
    host.strip_suffix(SUFFIX).filter(|name| is_site(name))
}

/// The address in the proxy for an absolute address of a site.
fn proxied(url: &str, layout: Layout) -> Option<String> {
    let rest = url
        .strip_prefix("https://")
        .or_else(|| url.strip_prefix("http://"))?;
    let end = rest.find(['/', '?', '#']).unwrap_or(rest.len());
    let (host, path) = rest.split_at(end);
    is_site(host).then(|| layout.mark(&format!("http://{host}{SUFFIX}{path}")))
}

/// The address of the site for an address in the proxy.
fn original(url: &str) -> Option<String> {
    let (host, path) = url.strip_prefix("http://")?.split_once('/')?;
    let site = host.strip_suffix(SUFFIX).filter(|name| is_site(name))?;
    let (path, _) = Layout::split(path);
    Some(format!("https://{site}/{path}"))
}

fn reply(status: StatusCode, body: impl Into<Bytes>) -> Reply {
    let mut response = Response::new(Full::new(body.into()));
    *response.status_mut() = status;
    let headers = response.headers_mut();
    headers.insert(header::CACHE_CONTROL, HeaderValue::from_static("no-store"));
    headers.insert(
        header::CONTENT_TYPE,
        HeaderValue::from_static("text/plain; charset=utf-8"),
    );
    response
}

/// Only these headers of the browser leave the machine.
fn upstream(
    method: Verb,
    url: String,
    site: &str,
    layout: Layout,
    from: &HeaderMap,
    body: Vec<u8>,
) -> HttpRequest {
    let mut headers = Headers::new();
    for name in [
        header::ACCEPT,
        header::ACCEPT_LANGUAGE,
        header::CONTENT_TYPE,
        header::COOKIE,
        header::UPGRADE_INSECURE_REQUESTS,
        header::USER_AGENT,
    ] {
        if let Some(value) = from.get(&name).and_then(|v| v.to_str().ok()) {
            headers.insert_named(name.as_str(), value.to_owned());
        }
    }
    // Forward client hints and fetch metadata.
    for (name, value) in from {
        let name = name.as_str();
        if (name.starts_with("sec-ch-") || name.starts_with("sec-fetch-"))
            && let Ok(value) = value.to_str()
        {
            headers.insert_named(name, value.to_owned());
        }
    }
    // Keep browser identity per frame, even when two panels show the same site.
    if from.get(FETCH_DEST).is_some_and(|dest| dest == "iframe") {
        let mobile = layout == Layout::Mobile;
        if headers
            .get(Header::UserAgent)
            .is_some_and(|agent| agent.contains("Mobile") != mobile)
        {
            headers.insert(
                Header::UserAgent,
                if mobile { PHONE_AGENT } else { DESKTOP_AGENT },
            );
        }
        if from.contains_key(MOBILE_HINT) {
            headers.insert_named(MOBILE_HINT, if mobile { "?1" } else { "?0" });
        }
    }
    let referrer = from.get(header::REFERER).and_then(|v| v.to_str().ok());
    if let Some(address) = referrer.and_then(original) {
        headers.insert_named(header::REFERER.as_str(), address);
    }
    headers.insert(Header::AcceptEncoding, "identity");
    // A form of another website gets no origin, so the site can refuse it.
    let own = format!("http://{site}{SUFFIX}");
    if from
        .get(header::ORIGIN)
        .is_some_and(|origin| *origin == *own)
    {
        headers.insert(Header::Origin, format!("https://{site}"));
    }
    HttpRequest {
        method,
        url,
        headers,
        body,
    }
}

async fn answer<
    F: Future<Output = Result<(u16, Headers, Vec<u8>), PortError>>,
    B: Body<Error: Into<Box<dyn std::error::Error + Send + Sync>>>,
>(
    request: Request<B>,
    retry_after: Duration,
    fetch: impl Fn(HttpRequest) -> F,
) -> Reply {
    let (head, body) = request.into_parts();
    let Some(site) = site(&head.headers) else {
        return reply(StatusCode::NOT_FOUND, "Unknown site");
    };
    let verb = match head.method {
        Method::GET => Verb::Get,
        Method::POST => Verb::Post,
        _ => return reply(StatusCode::METHOD_NOT_ALLOWED, "Unsupported method"),
    };
    let Ok(body) = Limited::new(body, MAX_FORM).collect().await else {
        return reply(StatusCode::PAYLOAD_TOO_LARGE, "Request too large");
    };
    let path = head.uri.path_and_query().map_or("/", |path| path.as_str());
    let (path, layout) = Layout::split(path);
    let url = format!("https://{site}{path}");
    let out = upstream(
        verb,
        url,
        site,
        layout,
        &head.headers,
        body.to_bytes().into(),
    );
    // Keep a slow page alive while a second connection tries to recover a stall.
    // Never replay forms or multiply the page's subresource requests.
    let page = head.method == Method::GET
        && head
            .headers
            .get(FETCH_DEST)
            .is_some_and(|dest| dest == "iframe");
    let load = async move {
        if !page {
            return fetch(out).await;
        }
        let mut first = std::pin::pin!(fetch(out.clone()));
        if let Ok(result) = timeout(retry_after, &mut first).await {
            return result;
        }
        tokio::select! {
            result = &mut first => result,
            Ok(response) = fetch(out) => Ok(response),
        }
    };
    match timeout(Duration::from_secs(20), load).await {
        Ok(Ok((status, headers, body))) => document(status, &headers, body, layout),
        Ok(Err(_)) => reply(StatusCode::BAD_GATEWAY, "The site did not answer"),
        Err(_) => reply(
            StatusCode::GATEWAY_TIMEOUT,
            "The site took too long to respond. Select Reload to try again.",
        ),
    }
}

fn document(status: u16, headers: &Headers, body: Vec<u8>, layout: Layout) -> Reply {
    let is_page = headers
        .get(Header::ContentType)
        .is_some_and(|media| media.starts_with("text/html"));
    let body = if is_page { page(body, layout) } else { body };
    let mut response = reply(
        StatusCode::from_u16(status).unwrap_or(StatusCode::BAD_GATEWAY),
        body,
    );
    let shown = response.headers_mut();
    for (name, value) in headers.iter() {
        let Ok(name) = HeaderName::from_bytes(name.as_bytes()) else {
            continue;
        };
        let values = match name {
            header::CONTENT_TYPE
            | header::CONTENT_ENCODING
            | header::CONTENT_DISPOSITION
            | header::CACHE_CONTROL
            | header::X_CONTENT_TYPE_OPTIONS
            | header::REFERRER_POLICY => vec![value.to_owned()],
            _ if name == "accept-ch" => vec![value.to_owned()],
            header::LOCATION => vec![navigation(value, layout)],
            header::CONTENT_SECURITY_POLICY => value.split(',').map(without_framing).collect(),
            header::SET_COOKIE => cookies(value).into_iter().map(own_cookie).collect(),
            _ => continue,
        };
        shown.remove(&name);
        for value in values {
            if let Ok(value) = HeaderValue::from_str(&value) {
                shown.append(&name, value);
            }
        }
    }
    shown.append(
        header::CONTENT_SECURITY_POLICY,
        HeaderValue::from_static(FRAMES),
    );
    response
}

/// One policy of the site without its rule for frames. The other rules stay.
fn without_framing(policy: &str) -> String {
    let kept: Vec<_> = policy
        .split(';')
        .map(str::trim)
        .filter(|rule| {
            let name = rule.split_whitespace().next().unwrap_or_default();
            !name.is_empty() && !name.eq_ignore_ascii_case("frame-ancestors")
        })
        .collect();
    kept.join("; ")
}

/// The cookies of a joined `Set-Cookie`. A date in `Expires` has a comma too, but no name after it.
fn cookies(joined: &str) -> Vec<&str> {
    let mut found = Vec::new();
    let mut start = 0;
    for (comma, _) in joined.match_indices(", ") {
        let next = joined.get(comma + 2..).unwrap_or_default();
        let name = next.split([';', ',']).next().unwrap_or_default();
        if name.contains('=') {
            found.extend(joined.get(start..comma));
            start = comma + 2;
        }
    }
    found.extend(joined.get(start..));
    found
}

/// A cookie for the address in the proxy. `Partitioned` keeps it inside this Vis: another website
/// that opens the same address does not send it.
fn own_cookie(cookie: &str) -> String {
    let mut kept: Vec<_> = cookie
        .split(';')
        .map(str::trim)
        .filter(|part| {
            let name = part.split('=').next().unwrap_or_default();
            !["domain", "samesite", "secure", "partitioned"]
                .iter()
                .any(|dropped| name.eq_ignore_ascii_case(dropped))
        })
        .collect();
    kept.extend(["Secure", "SameSite=None", "Partitioned"]);
    kept.join("; ")
}

/// The page with links and forms that stay in the panel. Images and scripts keep their address.
fn page(body: Vec<u8>, layout: Layout) -> Vec<u8> {
    let text = match String::from_utf8(body) {
        Ok(text) => text,
        Err(other) => return other.into_bytes(),
    };
    let mut out = String::with_capacity(text.len() + text.len() / 8);
    let mut rest = text.as_str();
    while let Some(at) = ["<a ", "<form "]
        .iter()
        .filter_map(|tag| rest.find(tag))
        .min()
    {
        let (before, tag) = rest.split_at(at);
        let (tag, after) = tag.split_at(tag.find('>').unwrap_or(tag.len()));
        out.push_str(before);
        link(&mut out, tag, layout);
        rest = after;
    }
    out.push_str(rest);
    // Keep the doctype and charset first. Respect the site's script policy.
    if let Some(at) = out.find("</head>") {
        out.insert_str(
            at,
            concat!(
                "<style>",
                include_str!("browser_viewport.css"),
                "</style>",
                "<script>",
                "((",
                include_str!("browser_history.js"),
                ")(",
                include_str!(
                    "../../../../../apps/vis-companion/native/desktop/browser_selection.js"
                ),
                "));",
                include_str!("browser_scroll.js"),
                "</script>"
            ),
        );
    }
    out.into_bytes()
}

fn navigation(value: &str, layout: Layout) -> String {
    if let Some(url) = proxied(value, layout) {
        return url;
    }
    if value.starts_with("//")
        || value
            .split(['/', '?', '#'])
            .next()
            .is_some_and(|part| part.contains(':'))
    {
        return value.to_owned();
    }
    layout.mark(value)
}

fn link(out: &mut String, tag: &str, layout: Layout) {
    let mut rest = tag;
    while let Some((before, value)) = rest.split_once("=\"") {
        let Some((value, after)) = value.split_once('"') else {
            break;
        };
        let name = before.trim_start();
        if name != "target" {
            out.push_str(before);
            out.push_str("=\"");
            let is_link = name.ends_with("href") || name.ends_with("action");
            if is_link {
                out.push_str(&navigation(value, layout));
            } else {
                out.push_str(value);
            }
            out.push('"');
        }
        rest = after;
    }
    out.push_str(rest);
}

#[cfg(test)]
mod tests {
    use super::*;

    const WP: &str = "www.wp.pl.vis-page.localhost:17891";

    fn get(host: &str, path: &str) -> Request<Full<Bytes>> {
        Request::get(path)
            .header(header::HOST, host)
            .body(Full::default())
            .unwrap()
    }

    fn shown(status: u16, headers: &[(&str, &str)], body: &str) -> Reply {
        let mut upstream = Headers::new();
        for (name, value) in headers {
            upstream.append_named(name, value);
        }
        document(status, &upstream, body.into(), Layout::Desktop)
    }

    fn all(response: &Reply, name: HeaderName) -> Vec<&str> {
        let values = response.headers().get_all(name).iter();
        values.map(|v| v.to_str().unwrap()).collect()
    }

    #[tokio::test]
    async fn a_stalled_page_gets_one_retry_but_a_form_is_never_replayed() {
        for method in [Method::GET, Method::POST] {
            let mut request = get(WP, "/news");
            *request.method_mut() = method.clone();
            request
                .headers_mut()
                .insert(FETCH_DEST, HeaderValue::from_static("iframe"));
            let calls = &std::cell::Cell::new(0);
            let result = timeout(
                Duration::from_millis(500),
                answer(request, Duration::from_millis(1), |out| async move {
                    calls.set(calls.get() + 1);
                    assert_eq!(out.url, "https://www.wp.pl/news");
                    if calls.get() == 1 {
                        std::future::pending::<()>().await;
                    }
                    Ok((200, Headers::new(), b"page".to_vec()))
                }),
            )
            .await;
            if method == Method::GET {
                assert_eq!(result.unwrap().status(), StatusCode::OK);
                assert_eq!(calls.get(), 2);
            } else {
                assert!(result.is_err());
                assert_eq!(calls.get(), 1);
            }
        }
    }

    #[tokio::test]
    async fn the_host_names_the_site() {
        let response = answer(get(WP, "/a?b=c"), RETRY_AFTER, |out| async move {
            assert_eq!(out.url, "https://www.wp.pl/a?b=c");
            Ok((200, Headers::new(), b"page".to_vec()))
        })
        .await;
        assert_eq!(response.status(), StatusCode::OK);
        for host in [
            "localhost:17891",
            "vis-page.localhost:17891",
            "wp.vis-page.localhost:17891",
            "a@wp.pl.vis-page.localhost:17891",
            "www.wp.pl",
        ] {
            let response = answer(get(host, "/"), RETRY_AFTER, |_| async move {
                panic!("{host} was fetched")
            })
            .await;
            assert_eq!(response.status(), StatusCode::NOT_FOUND);
        }
    }

    #[test]
    fn only_this_machine_can_frame_a_site_that_refuses_frames() {
        let response = shown(
            200,
            &[
                ("x-frame-options", "SAMEORIGIN"),
                (
                    "content-security-policy",
                    "script-src 'self'; Frame-Ancestors https://*.grupawp.pl",
                ),
                ("content-security-policy", "object-src 'none'"),
            ],
            "",
        );
        assert!(!response.headers().contains_key(header::X_FRAME_OPTIONS));
        assert_eq!(
            all(&response, header::CONTENT_SECURITY_POLICY),
            ["script-src 'self'", "object-src 'none'", FRAMES]
        );
    }

    #[test]
    fn keys_of_vis_stay_on_the_machine() {
        let request = Request::get("/")
            .header(header::USER_AGENT, "Vis test")
            .header(header::AUTHORIZATION, "not a real credential")
            .header(Header::GatewaySecret.name(), "test")
            .header(header::ORIGIN, "https://evil.example")
            .body(())
            .unwrap();
        let send = |from: &HeaderMap| {
            upstream(
                Verb::Get,
                String::new(),
                "www.wp.pl",
                Layout::Desktop,
                from,
                Vec::new(),
            )
        };
        let sent = send(request.headers());
        assert_eq!(sent.headers.get(Header::UserAgent), Some("Vis test"));
        assert!(!sent.headers.has(Header::Authorization));
        assert!(!sent.headers.has(Header::GatewaySecret));
        assert!(!sent.headers.has(Header::Origin));
        let mut own = HeaderMap::new();
        own.insert(header::ORIGIN, format!("http://{WP}").parse().unwrap());
        let sent = send(&own);
        assert_eq!(sent.headers.get(Header::Origin), Some("https://www.wp.pl"));

        // The site sees the browser as it is, and never the address of Vis.
        let mut browser = HeaderMap::new();
        browser.insert("sec-ch-ua", HeaderValue::from_static("\"Chromium\""));
        browser.insert("sec-fetch-dest", HeaderValue::from_static("iframe"));
        browser.insert(header::REFERER, format!("http://{WP}/a?b").parse().unwrap());
        let sent = send(&browser).headers;
        assert_eq!(sent.get_named("sec-ch-ua"), Some("\"Chromium\""));
        assert_eq!(sent.get_named("sec-fetch-dest"), Some("iframe"));
        assert_eq!(sent.get_named("referer"), Some("https://www.wp.pl/a?b"));
        browser.insert(
            header::REFERER,
            HeaderValue::from_static("http://127.0.0.1:15273/"),
        );
        assert_eq!(send(&browser).headers.get_named("referer"), None);
    }

    #[test]
    fn cookies_belong_to_the_address_in_the_proxy() {
        let response = shown(
            200,
            &[
                (
                    "set-cookie",
                    "a=1; expires=Sun, 27-Jun-2027 15:37:52 GMT; path=/; domain=.google.com; Secure",
                ),
                ("set-cookie", "b=2; SameSite=lax; HttpOnly"),
            ],
            "",
        );
        assert_eq!(
            all(&response, header::SET_COOKIE),
            [
                "a=1; expires=Sun, 27-Jun-2027 15:37:52 GMT; path=/; Secure; SameSite=None; Partitioned",
                "b=2; HttpOnly; Secure; SameSite=None; Partitioned",
            ]
        );
    }

    #[tokio::test]
    async fn frame_width_selects_the_layout_for_any_site() {
        let host = "news.example.vis-page.localhost:17891";
        for mobile in [true, false] {
            let path = "/story?q=a%20b&x=%2F";
            let marker = if mobile { "&__vis_mobile=1" } else { "" };
            let request = Request::get(format!("{path}{marker}"))
                .header(header::HOST, host)
                .header(header::COOKIE, "session=abc")
                .header(header::USER_AGENT, "Desktop")
                .header(FETCH_DEST, "iframe")
                .header(MOBILE_HINT, "?0")
                .body(Full::<Bytes>::default())
                .unwrap();
            let response = answer(request, RETRY_AFTER, |out| async move {
                assert_eq!(out.url, format!("https://news.example{path}"));
                assert_eq!(out.headers.get_named("cookie"), Some("session=abc"));
                assert_eq!(
                    out.headers
                        .get(Header::UserAgent)
                        .unwrap()
                        .contains("Mobile"),
                    mobile
                );
                assert_eq!(
                    out.headers.get_named(MOBILE_HINT),
                    Some(if mobile { "?1" } else { "?0" })
                );
                let mut headers = Headers::new();
                headers.insert_named("location", "https://news.example/next");
                Ok((302, headers, Vec::new()))
            })
            .await;
            assert_eq!(response.status(), StatusCode::FOUND);
            let suffix = if mobile { "?__vis_mobile=1" } else { "" };
            assert_eq!(
                all(&response, header::LOCATION),
                [format!("http://{host}/next{suffix}")]
            );
        }
    }

    #[test]
    fn proxied_documents_keep_a_narrow_scrollbar() {
        let body = page(
            b"<html><head></head><body></body></html>".to_vec(),
            Layout::Desktop,
        );
        let html = std::str::from_utf8(&body).unwrap();
        assert!(html.contains("scrollbar-width: thin"));
        assert!(html.contains("::-webkit-scrollbar"));
        assert!(html.contains("background-color: Canvas;"));
        assert!(!html.contains("overflow: hidden"));
    }

    #[test]
    fn history_uses_the_rendered_document() {
        let html = String::from_utf8(page(
            b"<!doctype html><html><head><title>News</title></head></html>".to_vec(),
            Layout::Desktop,
        ))
        .unwrap();
        assert!(html.starts_with("<!doctype html>"));
        assert!(html.contains("document.title"));
        assert!(html.contains("vis.history"));
        assert!(html.contains("vis.annotate"));
        assert!(html.contains("installVisPicker"));
        assert!(!html.contains("vis.browser"));
        assert!(html.contains("favicon.ico"));
    }

    #[tokio::test]
    async fn links_forms_and_redirects_stay_in_the_panel() {
        let response = shown(302, &[("location", "https://www.wp.pl/")], "");
        assert_eq!(all(&response, header::LOCATION), [format!("http://{WP}/")]);

        let html = r#"<a class="x" href="https://www.wp.pl/a?b" target="_blank">a</a><a href="/b">b</a>
<form action="https://www.wp.pl/save"><img src="https://v.wpimg.pl/i.png">"#;
        let response = shown(200, &[("content-type", "text/html; charset=utf-8")], html);
        let body = response.into_body().collect().await.unwrap().to_bytes();
        assert_eq!(
            std::str::from_utf8(&body).unwrap(),
            format!(
                r#"<a class="x" href="http://{WP}/a?b">a</a><a href="/b">b</a>
<form action="http://{WP}/save"><img src="https://v.wpimg.pl/i.png">"#
            )
        );
    }
}
