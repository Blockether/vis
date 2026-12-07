//! Blocking HTTPS for the installer. It uses the gateway's own transport, so the
//! machine trust store, `VIS_CA_CERT` and the proxy settings apply here too.
use core::{future::poll_fn, time::Duration};
use std::{
    fs,
    io::{self, Write},
    path::Path,
};
use vis_providers::ports::{Headers, HttpPort, HttpRequest, HttpResponse, Method, header};
use vis_providers_native::NativeHttp;

const CONNECT: Duration = Duration::from_secs(30);
const IDLE: Duration = Duration::from_secs(60);
const REDIRECTS: usize = 8;

#[derive(Debug)]
pub(crate) struct Http {
    runtime: tokio::runtime::Runtime,
    client: NativeHttp,
    token: Option<String>,
}

/// A finished request: the status, the redirect target and a bounded body.
#[derive(Debug)]
pub(crate) struct Answer {
    pub(crate) status: u16,
    pub(crate) location: Option<String>,
    pub(crate) body: Vec<u8>,
}

fn transport(error: impl std::fmt::Debug, url: &str) -> io::Error {
    io::Error::other(format!("could not reach {url} ({error:?})"))
}

impl Http {
    pub(crate) fn new(token: Option<String>) -> io::Result<Self> {
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?;
        let client = NativeHttp::from_env()?;
        Ok(Self {
            runtime,
            client,
            token,
        })
    }

    fn headers(&self, url: &str) -> Headers {
        let mut headers = Headers::new();
        headers.insert("user-agent".to_owned(), "vis-agent".to_owned());
        // A token goes only to the GitHub API, never to a redirect target.
        if url.starts_with("https://api.github.com/") {
            headers.insert(
                "accept".to_owned(),
                "application/vnd.github+json".to_owned(),
            );
            if let Some(token) = &self.token {
                headers.insert("authorization".to_owned(), format!("Bearer {token}"));
            }
        }
        headers
    }

    async fn send(&self, url: &str) -> io::Result<HttpResponse> {
        if !url.starts_with("https://") {
            return Err(io::Error::other(format!("Only HTTPS is allowed: {url}")));
        }
        let request = HttpRequest {
            method: Method::Get,
            url: url.to_owned(),
            headers: self.headers(url),
            body: Vec::new(),
        };
        tokio::time::timeout(CONNECT, self.client.send(request))
            .await
            .map_err(|_| io::Error::new(io::ErrorKind::TimedOut, format!("{url} did not answer")))?
            .map_err(|error| transport(error, url))
    }

    async fn chunk(response: &mut HttpResponse, url: &str) -> io::Result<Option<Vec<u8>>> {
        let next = poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx));
        match tokio::time::timeout(IDLE, next).await {
            Err(_) => Err(io::Error::new(
                io::ErrorKind::TimedOut,
                format!("{url} stopped sending"),
            )),
            Ok(None) => Ok(None),
            Ok(Some(Ok(data))) => Ok(Some(data)),
            Ok(Some(Err(error))) => Err(transport(error, url)),
        }
    }

    /// The whole body, up to `limit` bytes.
    async fn body(response: &mut HttpResponse, url: &str, limit: usize) -> io::Result<Vec<u8>> {
        let mut body = Vec::new();
        while let Some(data) = Self::chunk(response, url).await? {
            body.extend(data);
            if body.len() > limit {
                response.abort.abort();
                return Err(io::Error::other(format!("{url} sent too much data")));
            }
        }
        Ok(body)
    }

    /// Write the whole body to `dest`.
    async fn save(response: &mut HttpResponse, url: &str, dest: &Path) -> io::Result<()> {
        let mut file = fs::File::create(dest)?;
        while let Some(data) = Self::chunk(response, url).await? {
            file.write_all(&data)?;
        }
        file.sync_all()
    }

    /// One GET without redirects. The body is read up to `limit` bytes.
    pub(crate) fn get(&self, url: &str, limit: usize) -> io::Result<Answer> {
        self.runtime.block_on(async {
            let mut response = self.send(url).await?;
            let location = header(&response.headers, "location").map(str::to_owned);
            let body = if (200..300).contains(&response.status) {
                Self::body(&mut response, url, limit).await?
            } else {
                response.abort.abort();
                Vec::new()
            };
            Ok(Answer {
                status: response.status,
                location,
                body,
            })
        })
    }

    /// GET with HTTPS redirects. `Ok(None)` when the server answers 404.
    pub(crate) fn text(&self, url: &str, limit: usize) -> io::Result<Option<String>> {
        let mut url = url.to_owned();
        let not_text = |url: &str| io::Error::other(format!("{url} sent text that is not UTF-8"));
        for _ in 0..REDIRECTS {
            let answer = self.get(&url, limit)?;
            match answer.status {
                200..=299 => {
                    return String::from_utf8(answer.body)
                        .map(Some)
                        .map_err(|_| not_text(&url));
                }
                301 | 302 | 303 | 307 | 308 => url = redirect(&url, answer.location)?,
                404 => return Ok(None),
                status => return Err(status_error(&url, status)),
            }
        }
        Err(io::Error::other(format!("too many redirects from {url}")))
    }

    /// Stream a download to `dest`. `Ok(false)` when the server answers 404.
    pub(crate) fn download(&self, url: &str, dest: &Path) -> io::Result<bool> {
        let mut url = url.to_owned();
        for _ in 0..REDIRECTS {
            let done = self.runtime.block_on(self.download_step(&url, dest))?;
            match done {
                Step::Done(found) => return Ok(found),
                Step::Next(next) => url = next,
            }
        }
        Err(io::Error::other(format!("too many redirects from {url}")))
    }
}

impl Http {
    /// One download request: save the body, or name the next URL.
    async fn download_step(&self, url: &str, dest: &Path) -> io::Result<Step> {
        let mut response = self.send(url).await?;
        if (200..300).contains(&response.status) {
            Self::save(&mut response, url, dest).await?;
            return Ok(Step::Done(true));
        }
        response.abort.abort();
        match response.status {
            301 | 302 | 303 | 307 | 308 => {
                let location = header(&response.headers, "location").map(str::to_owned);
                Ok(Step::Next(redirect(url, location)?))
            }
            404 => Ok(Step::Done(false)),
            status => Err(status_error(url, status)),
        }
    }
}

enum Step {
    Done(bool),
    Next(String),
}

fn status_error(url: &str, status: u16) -> io::Error {
    let hint = if status == 403 || status == 429 {
        "\n  GitHub limits requests without a token. Set GH_TOKEN or GITHUB_TOKEN, or retry later."
    } else {
        "\n  Retry later."
    };
    io::Error::other(format!(
        "GitHub answered HTTP {status}\n  Checked {url}{hint}"
    ))
}

/// The absolute HTTPS target of a redirect.
pub(crate) fn redirect(from: &str, location: Option<String>) -> io::Result<String> {
    let location = location.ok_or_else(|| io::Error::other(format!("{from} redirects nowhere")))?;
    let next = if location.starts_with("https://") {
        location
    } else if location.starts_with('/') {
        let origin = from
            .strip_prefix("https://")
            .and_then(|rest| rest.split('/').next())
            .ok_or_else(|| io::Error::other(format!("bad redirect from {from}")))?;
        format!("https://{origin}{location}")
    } else {
        return Err(io::Error::other(format!(
            "{from} redirects to a target that is not HTTPS"
        )));
    };
    Ok(next)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn redirects_stay_on_https() {
        assert_eq!(
            redirect("https://github.com/a/b", Some("/x/y".to_owned())).unwrap(),
            "https://github.com/x/y"
        );
        assert_eq!(
            redirect(
                "https://github.com/a",
                Some("https://objects.example/z".to_owned())
            )
            .unwrap(),
            "https://objects.example/z"
        );
        assert!(redirect("https://github.com/a", Some("http://evil/z".to_owned())).is_err());
        assert!(redirect("https://github.com/a", None).is_err());
    }
}
