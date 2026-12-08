//! HTTP loopback callback transport for native sign-in flows.
use std::time::Duration;
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    time::timeout,
};
use vis_providers::ports::LocalFuture;

/// Listen for a matching callback path. The caller validates the proof and returns
/// `Some(true)` on success, `Some(false)` to retry, or `None` when the flow is gone.
pub async fn listen(
    listener: TcpListener,
    redirect: &str,
    lifetime: Duration,
    complete: &dyn Fn(String) -> LocalFuture<'static, Option<bool>>,
) {
    let Some(path) = redirect.splitn(4, '/').nth(3) else {
        return;
    };
    let _ = timeout(lifetime, async {
        while let Ok((mut socket, _)) = listener.accept().await {
            let query = timeout(Duration::from_secs(2), read_callback(&mut socket, path)).await;
            let outcome = if let Ok(Some(query)) = query {
                complete(format!("{redirect}?{query}")).await
            } else {
                Some(false)
            };
            let response = if outcome == Some(true) {
                "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Type: text/plain\r\nReferrer-Policy: no-referrer\r\n\r\nSign-in complete. Return to Vis."
            } else {
                "HTTP/1.1 400 Bad Request\r\nConnection: close\r\nContent-Type: text/plain\r\nReferrer-Policy: no-referrer\r\n\r\nSign-in did not complete. Return to Vis."
            };
            let _ = timeout(Duration::from_secs(2), socket.write_all(response.as_bytes())).await;
            if outcome != Some(false) { break }
        }
    }).await;
}

async fn read_callback(socket: &mut TcpStream, path: &str) -> Option<String> {
    let mut head = Vec::new();
    while head.len() < 8_192 {
        head.push(socket.read_u8().await.ok()?);
        if head.ends_with(b"\r\n\r\n") {
            let line = std::str::from_utf8(&head).ok()?.split_once("\r\n")?.0;
            let target = line.strip_prefix("GET /")?.split_once(' ')?.0;
            let (target, query) = target.split_once('?')?;
            return (target == path).then(|| query.into());
        }
    }
    None
}
