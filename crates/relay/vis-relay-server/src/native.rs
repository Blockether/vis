//! The [`Host`] the core asks for I/O: one request body, the shared counters, and
//! an HTTPS client that never follows a redirect.

use bytes::Bytes;
use http_body_util::BodyExt;
use hyper::body::Body;
use reqwest::Client;
use std::fmt;
use std::rc::Rc;
use std::time::Duration;
use vis_relay_core::{Host, Limit, Post, TooLarge, Unavailable};

use crate::limits::RateLimits;

/// A provider answers with a short JSON document. A body past this is not one,
/// and its bytes are spent on nothing but a message the core will not read.
const MAX_REPLY_CHARS: usize = 4_096;
/// One provider round trip. Apple and Google answer in well under a second; the
/// rest of the budget belongs to them and not to a stalled connection.
const POST_TIMEOUT: Duration = Duration::from_secs(10);
const CONNECT_TIMEOUT: Duration = Duration::from_secs(5);

/// The one client the relay posts with. Redirects are refused rather than
/// followed: a device token must reach the provider named in the grant and no
/// one else, and a redirect would move it without the core seeing where.
/// [`is_secure`] holds on top of `https_only`, so a plaintext URL fails before a
/// token is written to it.
pub(crate) fn client() -> Result<Client, reqwest::Error> {
    Client::builder()
        .redirect(reqwest::redirect::Policy::none())
        .https_only(true)
        .timeout(POST_TIMEOUT)
        .connect_timeout(CONNECT_TIMEOUT)
        .user_agent(concat!("vis-companion-relay/", env!("CARGO_PKG_VERSION")))
        .build()
}

/// One request's view of the host: its body, the process-wide counters and the
/// shared client. It is not `Send`, like the core, and never leaves the thread
/// that owns the connection.
///
/// The body is a type parameter so its cap can be proved with a made-up body; a
/// served request passes hyper's `Incoming`.
pub(crate) struct NativeHost<B> {
    body: Option<B>,
    limits: Rc<RateLimits>,
    client: Client,
}

impl<B> fmt::Debug for NativeHost<B> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("NativeHost")
            .field("has_body", &self.body.is_some())
            .finish_non_exhaustive()
    }
}

impl<B> NativeHost<B> {
    pub(crate) fn new(body: B, limits: Rc<RateLimits>, client: Client) -> Self {
        Self {
            body: Some(body),
            limits,
            client,
        }
    }
}

impl<B> Host for NativeHost<B>
where
    B: Body<Data = Bytes> + Unpin,
{
    /// Called once per request. A second call reads nothing, because a body is a
    /// stream and its bytes are already gone.
    fn read(&mut self, limit: usize) -> impl Future<Output = Result<Vec<u8>, TooLarge>> {
        let body = self.body.take();
        async move {
            let Some(body) = body else {
                return Ok(Vec::new());
            };
            collect(body, limit).await
        }
    }

    fn allow(&self, limit: Limit, key: String) -> impl Future<Output = Result<bool, Unavailable>> {
        let counted = self.limits.allow(limit, &key, crate::server::now_ms());
        std::future::ready(counted)
    }

    fn post(&self, request: Post) -> impl Future<Output = Result<(u16, String), Unavailable>> {
        let client = self.client.clone();
        async move { send(&client, request).await }
    }

    fn delay(&self, ms: u32) -> impl Future<Output = ()> {
        tokio::time::sleep(Duration::from_millis(u64::from(ms)))
    }
}

/// Read a body, refusing the first byte past `limit`. The stream is dropped on
/// refusal, which ends the upload: buffering and measuring afterwards would let
/// one unauthenticated POST put its whole declared body in memory before the cap
/// could speak. A body that never arrives is not too large — it is unreadable,
/// which the core answers as a bad request.
async fn collect<B>(mut body: B, limit: usize) -> Result<Vec<u8>, TooLarge>
where
    B: Body<Data = Bytes> + Unpin,
{
    let mut bytes = Vec::new();
    while let Some(frame) = body.frame().await {
        let Ok(frame) = frame else {
            return Ok(Vec::new());
        };
        let Ok(chunk) = frame.into_data() else {
            continue;
        };
        let total = bytes.len().checked_add(chunk.len()).ok_or(TooLarge)?;
        if total > limit {
            return Err(TooLarge);
        }
        bytes.extend_from_slice(&chunk);
    }
    Ok(bytes)
}

/// One HTTPS POST. Every failure is [`Unavailable`], which the core answers as a
/// provider it cannot reach: nothing else is safe to tell a caller who does not
/// hold the provider credential.
async fn send(client: &Client, request: Post) -> Result<(u16, String), Unavailable> {
    if !is_secure(&request.url) {
        return Err(Unavailable);
    }
    let mut builder = client.post(request.url).body(request.body);
    for (name, value) in request.headers {
        builder = builder.header(name, value);
    }
    let mut response = builder.send().await.map_err(|_| Unavailable)?;
    let status = response.status().as_u16();
    let mut bytes = Vec::new();
    while let Some(chunk) = response.chunk().await.map_err(|_| Unavailable)? {
        if chunk.len() > (MAX_REPLY_CHARS * 4).saturating_sub(bytes.len()) {
            return Err(Unavailable);
        }
        bytes.extend_from_slice(&chunk);
    }
    Ok((status, shorten(&String::from_utf8_lossy(&bytes))))
}

/// Only https leaves this host: a grant carries a device token, and the request
/// carries a provider credential.
fn is_secure(url: &str) -> bool {
    url.get(..8)
        .is_some_and(|scheme| scheme.eq_ignore_ascii_case("https://"))
}

fn shorten(body: &str) -> String {
    body.chars().take(MAX_REPLY_CHARS).collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use http_body_util::Full;
    use std::collections::BTreeMap;

    fn host(body: Full<Bytes>) -> NativeHost<Full<Bytes>> {
        NativeHost::new(body, Rc::new(RateLimits::new()), client().unwrap())
    }

    fn empty() -> Full<Bytes> {
        Full::new(Bytes::new())
    }

    fn post(url: &str) -> Post {
        let mut headers = BTreeMap::new();
        headers.insert("authorization".to_owned(), "bearer secret".to_owned());
        Post {
            url: url.to_owned(),
            headers,
            body: "{}".to_owned(),
        }
    }

    #[tokio::test]
    async fn a_body_at_the_cap_is_kept_whole() {
        let body = Full::new(Bytes::from_static(b"0123456789"));
        assert_eq!(collect(body, 10).await.unwrap().len(), 10);
    }

    #[tokio::test]
    async fn one_byte_past_the_cap_is_refused() {
        let body = Full::new(Bytes::from_static(b"0123456789"));
        assert!(collect(body, 9).await.is_err());
    }

    #[tokio::test]
    async fn an_empty_body_is_empty() {
        assert!(
            collect(Full::new(Bytes::new()), 16)
                .await
                .unwrap()
                .is_empty()
        );
    }

    #[tokio::test]
    async fn a_request_reads_its_body_once() {
        let mut host = host(Full::new(Bytes::from_static(b"{}")));
        assert_eq!(host.read(8).await.unwrap(), b"{}");
        assert!(host.read(8).await.unwrap().is_empty());
    }

    #[tokio::test]
    async fn one_key_is_counted_five_times_for_minting() {
        let host = host(empty());
        for _ in 0..5 {
            assert!(
                host.allow(Limit::Mint, "mint:1.2.3.4".to_owned())
                    .await
                    .unwrap()
            );
        }
        assert!(
            !host
                .allow(Limit::Mint, "mint:1.2.3.4".to_owned())
                .await
                .unwrap()
        );
    }

    #[test]
    fn only_an_https_url_is_sent_to() {
        assert!(is_secure("https://api.push.apple.com/3/device/abc"));
        assert!(is_secure(
            "HTTPS://fcm.googleapis.com/v1/projects/p/messages:send"
        ));
        assert!(!is_secure("http://api.push.apple.com/3/device/abc"));
        assert!(!is_secure("ftp://api.push.apple.com"));
        assert!(!is_secure(""));
        assert!(!is_secure("https:/"));
        assert!(!is_secure("https"));
    }

    #[test]
    fn a_provider_reply_is_kept_short() {
        let long = "x".repeat(MAX_REPLY_CHARS * 2);
        assert_eq!(shorten(&long).chars().count(), MAX_REPLY_CHARS);
        assert_eq!(shorten("ok"), "ok");
        let wide = "\u{1f514}".repeat(MAX_REPLY_CHARS * 2);
        assert_eq!(shorten(&wide).chars().count(), MAX_REPLY_CHARS);
    }

    #[tokio::test]
    async fn a_plaintext_post_is_refused_before_it_leaves() {
        let host = host(empty());
        let refused = host.post(post("http://api.push.apple.com/3/device/abc"));
        assert!(refused.await.is_err());
    }

    #[tokio::test]
    async fn a_delay_waits_and_returns() {
        let started = std::time::Instant::now();
        let host = host(empty());
        host.delay(10).await;
        assert!(started.elapsed() >= Duration::from_millis(10));
    }
}
