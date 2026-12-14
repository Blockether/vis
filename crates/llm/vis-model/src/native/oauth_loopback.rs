//! HTTP loopback callback transport for native sign-in flows.
use std::time::Duration;
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    time::timeout,
};
use vis_providers::ports::LocalFuture;

#[derive(Debug)]
pub enum Outcome {
    Complete,
    Retry,
    Failed(String),
}

fn response(outcome: &Outcome) -> String {
    let (status, state, title, icon) = match outcome {
        Outcome::Complete => ("200 OK", "success", "You’re signed in", "M3 12l6 6L21 6"),
        Outcome::Failed(_) | Outcome::Retry => (
            "400 Bad Request",
            "error",
            "Sign-in failed",
            "M12 4v10m0 3v3",
        ),
    };
    let message = match outcome {
        Outcome::Complete => "Close this tab and return to Vis.",
        Outcome::Retry => {
            "This link doesn’t match the pending request. Start sign-in again in Vis."
        }
        Outcome::Failed(reason) => reason.as_str(),
    };
    let body = include_str!("../../../../../resources/oauth-loopback.html")
        .replace("{{title}}", title)
        .replace("{{state}}", state)
        .replace("{{icon}}", icon)
        .replace(
            "{{message}}",
            &message
                .replace('&', "&amp;")
                .replace('<', "&lt;")
                .replace('>', "&gt;"),
        );
    format!(
        "HTTP/1.1 {status}\r\nConnection: close\r\nContent-Type: text/html; charset=utf-8\r\nCache-Control: no-store\r\nReferrer-Policy: no-referrer\r\nContent-Security-Policy: default-src 'none'; style-src 'unsafe-inline'; frame-ancestors 'none'; base-uri 'none'\r\nX-Content-Type-Options: nosniff\r\nContent-Length: {}\r\n\r\n{body}",
        body.len()
    )
}

/// The caller checks the proof. Only a retry keeps the listener open.
pub async fn listen(
    listener: TcpListener,
    redirect: &str,
    lifetime: Duration,
    complete: &dyn Fn(String) -> LocalFuture<'static, Option<Outcome>>,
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
                Some(Outcome::Retry)
            };
            let outcome = outcome.unwrap_or_else(|| {
                Outcome::Failed(
                    "This request is no longer active. Start sign-in again in Vis.".into(),
                )
            });
            let response = response(&outcome);
            let _ = timeout(
                Duration::from_secs(2),
                socket.write_all(response.as_bytes()),
            )
            .await;
            if !matches!(outcome, Outcome::Retry) {
                break;
            }
        }
    })
    .await;
}

#[test]
fn result_page_is_private_and_escapes_text() {
    let success = response(&Outcome::Complete);
    assert!(success.starts_with("HTTP/1.1 200 OK"));
    assert!(success.contains("Content-Type: text/html"));
    assert!(success.contains("Cache-Control: no-store"));
    assert!(success.contains("Referrer-Policy: no-referrer"));
    assert!(success.contains("You’re signed in"));
    let failure = response(&Outcome::Failed("<test>".into()));
    assert!(failure.starts_with("HTTP/1.1 400 Bad Request"));
    assert!(failure.contains("&lt;test&gt;"));
    assert!(!failure.contains("<test>"));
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
