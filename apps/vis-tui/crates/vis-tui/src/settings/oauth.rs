//! Browser and device authorization with the paired gateway.

use serde_json::{Value, json};
use std::{io, time::Duration};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    net::{TcpListener, TcpStream},
    sync::watch,
    time::{Instant, sleep, sleep_until, timeout},
};
use vis_tui_wire::{
    Client, Error,
    settings::{AuthOwner, AuthStep, CallbackTarget, browser_url},
};

pub enum FlowKind {
    Device,
    Browser,
    ApiKey,
}

pub struct Flow {
    raw: Value,
    pub kind: FlowKind,
    pub expires_ms: Option<u64>,
}

impl Flow {
    pub fn new(raw: Value) -> Option<Self> {
        raw["flow_id"].as_str().filter(|s| !s.is_empty())?;
        let kind = match raw["kind"].as_str() {
            Some("device") => FlowKind::Device,
            Some("api-key") => FlowKind::ApiKey,
            _ if raw["url"].is_string() => FlowKind::Browser,
            _ => return None,
        };
        let expires_ms = raw["expires_at"]
            .as_u64()
            .or_else(|| raw["expires_at_ms"].as_u64());
        Some(Self {
            raw,
            kind,
            expires_ms,
        })
    }

    pub fn id(&self) -> &str {
        self.raw["flow_id"].as_str().unwrap_or_default()
    }
    pub fn url(&self) -> Option<&str> {
        self.raw["url"]
            .as_str()
            .or_else(|| self.raw["verification_uri"].as_str())
            .and_then(browser_url)
    }
    pub fn needs_manual_redirect(&self) -> bool {
        matches!(self.kind, FlowKind::Browser) && CallbackTarget::from_flow(&self.raw).is_none()
    }

    pub fn notice(&self, updated: Option<&Value>) -> Vec<String> {
        if let Some(code) = self.raw["user_code"].as_str()
            && let Some(url) = self.url()
        {
            return vec![format!(
                "Enter {code} at {url} · Waiting for approval. Esc cancels."
            )];
        }
        let from = updated.unwrap_or(&self.raw);
        let lines: Vec<_> = super::presets::list(from, "instructions")
            .iter()
            .filter_map(Value::as_str)
            .map(str::to_owned)
            .collect();
        if self.url().is_none() && !lines.is_empty() {
            let mut out = lines;
            out.push("Waiting for sign-in. Esc cancels.".into());
            return out;
        }
        vec!["Finish sign-in in the browser. Vis will finish automatically.".into()]
    }

    fn timeout(&self, now: u64) -> Duration {
        Duration::from_millis(
            self.expires_ms
                .map(|end| end.saturating_sub(now).clamp(1, 900_000))
                .unwrap_or(900_000),
        )
    }

    fn interval(&self) -> Duration {
        Duration::from_millis(self.raw["interval_ms"].as_u64().unwrap_or(500).max(500))
    }
}

async fn recv(stream: &mut TcpStream, target: &CallbackTarget) -> Option<String> {
    let mut request = Vec::new();
    let mut bytes = [0; 1024];
    while request.len() <= 16_384 {
        let n = stream.read(&mut bytes).await.ok()?;
        if n == 0 {
            return None;
        }
        request.extend_from_slice(&bytes[..n]);
        if let Some(end) = request.windows(4).position(|w| w == b"\r\n\r\n") {
            let headers = std::str::from_utf8(&request[..end]).ok()?;
            let mut lines = headers.split("\r\n");
            let mut req = lines.next()?.split_ascii_whitespace();
            let method = req.next()?;
            let path = req.next()?;
            if !matches!(req.next(), Some("HTTP/1.0" | "HTTP/1.1")) || req.next().is_some() {
                return None;
            }
            let mut host = None;
            for line in lines {
                let (name, value) = line.split_once(':')?;
                if name.eq_ignore_ascii_case("host") && host.replace(value.trim()).is_some() {
                    return None;
                }
            }
            return target.redirect(method, host?, path);
        }
    }
    None
}

async fn respond(stream: &mut TcpStream, accepted: bool, ok: bool) {
    let status = if accepted {
        "200 OK"
    } else {
        "400 Bad Request"
    };
    let (state, title, message) = if !accepted {
        (
            "error",
            "Sign-in failed",
            "This link doesn’t match the pending request. Start sign-in again in Vis.",
        )
    } else if ok {
        (
            "success",
            "You’re signed in",
            "Close this tab and return to Vis.",
        )
    } else {
        (
            "received",
            "Sign-in received",
            "Return to Vis to see the result.",
        )
    };
    let body = include_str!("../../../../../../resources/oauth-loopback.html")
        .replace("{{title}}", title)
        .replace("{{state}}", state)
        .replace("{{message}}", message);
    let msg = format!(
        "HTTP/1.1 {status}\r\nContent-Type: text/html; charset=utf-8\r\nCache-Control: no-store\r\nReferrer-Policy: no-referrer\r\nContent-Security-Policy: default-src 'none'; style-src 'unsafe-inline'; script-src 'sha256-JQgBmy2NcbalEfoVZFQM0knZjIaxgMhCknDhVWcMBlg='; frame-ancestors 'none'; base-uri 'none'\r\nX-Content-Type-Options: nosniff\r\nConnection: close\r\nContent-Length: {}\r\n\r\n{body}",
        body.len()
    );
    let _ = timeout(Duration::from_secs(2), stream.write_all(msg.as_bytes())).await;
}

async fn callback(
    listener: &TcpListener,
    target: &CallbackTarget,
) -> io::Result<(TcpStream, String)> {
    loop {
        let (mut stream, _) = listener.accept().await?;
        if let Ok(Some(url)) = timeout(Duration::from_secs(2), recv(&mut stream, target)).await {
            return Ok((stream, url));
        }
        respond(&mut stream, false, false).await;
    }
}

async fn cancelled(cancel: &mut watch::Receiver<bool>) {
    while !*cancel.borrow_and_update() {
        if cancel.changed().await.is_err() {
            return;
        }
    }
}

/// The shell owns the opener and terminal prompt; this runner owns the bounded callback and poll.
/// Dropping the owner of `cancel` has the same effect as pressing Escape.
pub struct Login<'a> {
    pub client: &'a Client,
    pub owner: AuthOwner<'a>,
    pub flow: &'a Flow,
    pub now_ms: u64,
    pub cancel: watch::Receiver<bool>,
}

impl Login<'_> {
    async fn forget(&self) {
        let _ = self
            .client
            .settings_auth(
                self.owner,
                AuthStep::Cancel {
                    flow_id: self.flow.id(),
                },
            )
            .await;
    }

    pub async fn run(
        mut self,
        open: impl FnOnce(&str) -> io::Result<()>,
        mut status: impl FnMut(&Value),
    ) -> Result<Option<Value>, Error> {
        if *self.cancel.borrow() {
            self.forget().await;
            return Ok(None);
        }
        if matches!(self.flow.kind, FlowKind::ApiKey) || self.flow.needs_manual_redirect() {
            return Err(Error::Http("This sign-in needs manual input.".into()));
        }
        let target = CallbackTarget::from_flow(&self.flow.raw);
        let listener = if let Some(target) = &target {
            match TcpListener::bind((std::net::Ipv4Addr::LOCALHOST, target.port)).await {
                Ok(listener) => Some(listener),
                // The gateway's own local receiver can own this port instead.
                Err(ref e) if e.kind() == io::ErrorKind::AddrInUse => None,
                Err(_) => {
                    self.forget().await;
                    return Err(Error::Http(
                        "Cannot start the browser callback listener.".into(),
                    ));
                }
            }
        } else {
            None
        };
        if let Some(url) = self.flow.url()
            && open(url).is_err()
        {
            self.forget().await;
            return Err(Error::Http("Cannot open the sign-in page.".into()));
        }
        let deadline = Instant::now() + self.flow.timeout(self.now_ms);
        let step = |kind| self.client.settings_auth(self.owner, kind);
        let id = self.flow.id();
        let worker = async {
            loop {
                let polled = step(AuthStep::Poll { flow_id: id }).await?;
                status(&polled);
                if polled["status"] != "pending" {
                    return Ok(Some(polled));
                }
                sleep(self.flow.interval()).await;
            }
        };
        let answer = tokio::select! {
            biased;
            () = cancelled(&mut self.cancel) => Ok(None),
            () = sleep_until(deadline) => Ok(Some(json!({"status":"error","message":"Authorization timed out. Start again."}))),
            answer = worker => answer,
            result = async {
                match (listener.as_ref(),target.as_ref()) {
                    (Some(listener),Some(target)) => callback(listener,target).await,
                    _ => std::future::pending().await,
                }
            } => {
                match result {
                    Ok((mut stream,url)) => {
                        let answer = tokio::select! {
                            () = cancelled(&mut self.cancel) => Ok(None),
                            () = sleep_until(deadline) => Ok(Some(json!({"status":"error","message":"Authorization timed out. Start again."}))),
                            answer = self.client.settings_auth(self.owner,AuthStep::Redirect{flow_id:id,url:&url}) => answer.map(Some),
                        };
                        let ok = answer.as_ref().is_ok_and(|v|v.as_ref().is_some_and(settled));
                        respond(&mut stream,true,ok).await;
                        answer
                    }
                    Err(_) => Err(Error::Http("Cannot receive the browser callback.".into())),
                }
            }
        };
        // A sign-in that waits for the person's answer stays open.
        if !answer
            .as_ref()
            .is_ok_and(|v| v.as_ref().is_some_and(settled))
        {
            self.forget().await;
        }
        answer
    }
}

/// Whether the gateway has the sign-in: saved, or waiting for the person's answer.
fn settled(answer: &Value) -> bool {
    matches!(answer["status"].as_str(), Some("ok" | "confirm-account"))
}

/// One more input of an api-key sign-in, such as an optional AccessKey ID.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AuthField {
    pub id: String,
    pub label: String,
    pub is_secret: bool,
    pub is_optional: bool,
}

/// The API key, then each field of the flow, asked one at a time.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct KeyPrompt {
    /// The key once given. Until then the prompt asks for it.
    pub key: Option<String>,
    /// The fields still to ask, first one next.
    pub fields: Vec<AuthField>,
    /// The fields given so far, by id. A skipped optional field is left out.
    pub values: Vec<(String, String)>,
}

/// What follows one answer to a [`KeyPrompt`].
#[derive(Debug, PartialEq, Eq)]
pub enum KeyStep {
    Ask(KeyPrompt),
    Done {
        key: String,
        fields: Vec<(String, String)>,
    },
    /// An empty key or required field: forget the sign-in.
    Cancel,
}

impl KeyPrompt {
    /// The fields that an api-key flow lists.
    pub fn from_flow(flow: &Value) -> Self {
        let fields = flow
            .get("fields")
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .filter_map(|field| {
                Some(AuthField {
                    id: field.get("id")?.as_str()?.to_owned(),
                    label: field.get("label")?.as_str()?.to_owned(),
                    is_secret: field.get("secret").and_then(Value::as_bool) != Some(false),
                    is_optional: field.get("optional").and_then(Value::as_bool) == Some(true),
                })
            })
            .collect();
        Self {
            key: None,
            fields,
            values: Vec::new(),
        }
    }

    /// The field asked now: `None` while the prompt asks for the key.
    pub fn current(&self) -> Option<&AuthField> {
        self.key.as_ref().and(self.fields.first())
    }

    pub fn answer(mut self, text: &str) -> KeyStep {
        let text = text.trim();
        if self.key.is_none() {
            if text.is_empty() {
                return KeyStep::Cancel;
            }
            self.key = Some(text.to_owned());
        } else if !self.fields.is_empty() {
            let field = self.fields.remove(0);
            if !text.is_empty() {
                self.values.push((field.id, text.to_owned()));
            } else if !field.is_optional {
                return KeyStep::Cancel;
            }
        }
        match (self.key, self.fields.is_empty()) {
            (Some(key), true) => KeyStep::Done {
                key,
                fields: self.values,
            },
            (key, _) => KeyStep::Ask(Self { key, ..self }),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_sign_in_that_asks_the_person_stays_open() {
        assert!(settled(&json!({"status":"ok"})));
        assert!(settled(
            &json!({"status":"confirm-account","account":"a","label":"work"})
        ));
        assert!(!settled(&json!({"status":"error"})));
        assert!(!settled(&json!({"status":"pending"})));
    }

    #[test]
    fn waiting_band_shows_device_code_or_gateway_instructions_and_limits_time() {
        let flow = Flow::new(json!({"kind":"device","flow_id":"f1","user_code":"AB-CD","verification_uri":"https://login.test/","expires_at":1,"interval_ms":1})).unwrap();
        assert_eq!(flow.timeout(2), Duration::from_millis(1));
        assert_eq!(flow.interval(), Duration::from_millis(500));
        assert_eq!(
            flow.notice(None),
            ["Enter AB-CD at https://login.test/ · Waiting for approval. Esc cancels."]
        );
        let flow = Flow::new(
            json!({"kind":"device","flow_id":"f2","instructions":["Read the provider log."]}),
        )
        .unwrap();
        assert_eq!(flow.timeout(0), Duration::from_secs(900));
        assert_eq!(
            flow.notice(None),
            [
                "Read the provider log.",
                "Waiting for sign-in. Esc cancels."
            ]
        );
    }

    #[test]
    fn key_prompt_asks_the_key_then_each_field_and_skips_empty_optional_ones() {
        let flow = json!({"kind":"api-key","fields":[
            {"id":"access_key_id","label":"AccessKey ID","secret":false,"optional":true},
            {"id":"access_key_secret","label":"AccessKey Secret","secret":true,"optional":true}
        ]});
        let prompt = KeyPrompt::from_flow(&flow);
        assert_eq!(prompt.current(), None);
        assert_eq!(KeyPrompt::from_flow(&flow).answer(" "), KeyStep::Cancel);
        let KeyStep::Ask(prompt) = prompt.answer(" sk-1 ") else {
            panic!("asks the AccessKey ID next");
        };
        assert_eq!(
            prompt.current().map(|f| f.label.as_str()),
            Some("AccessKey ID")
        );
        assert_eq!(prompt.current().map(|f| f.is_secret), Some(false));
        let KeyStep::Ask(skipped) = prompt.clone().answer("") else {
            panic!("asks the secret next");
        };
        assert_eq!(
            skipped.answer(""),
            KeyStep::Done {
                key: "sk-1".into(),
                fields: Vec::new()
            }
        );
        let KeyStep::Ask(prompt) = prompt.answer("LTAI1") else {
            panic!("asks the secret next");
        };
        assert_eq!(
            prompt.answer("s3"),
            KeyStep::Done {
                key: "sk-1".into(),
                fields: vec![
                    ("access_key_id".into(), "LTAI1".into()),
                    ("access_key_secret".into(), "s3".into())
                ]
            }
        );
        assert_eq!(
            KeyPrompt::from_flow(&json!({"kind":"api-key"})).answer("sk"),
            KeyStep::Done {
                key: "sk".into(),
                fields: Vec::new()
            }
        );
    }

    #[test]
    fn the_alibaba_cloud_sign_in_listens_on_its_fixed_loopback_callback() {
        let flow = json!({
            "kind":"pkce","flow_id":"f","purpose":"console",
            "url":"https://signin.alibabacloud.com/oauth2/v1/auth?client_id=4102369295402391842&response_type=code&redirect_uri=http%3A%2F%2F127.0.0.1%3A12345%2Foauth%2Fcallback&state=s1",
            "redirect_uri":"http://127.0.0.1:12345/oauth/callback"
        });
        let target = CallbackTarget::from_flow(&flow).expect("loopback callback");
        assert_eq!(target.port, 12_345);
        assert_eq!(
            target.redirect("GET", "127.0.0.1:12345", "/oauth/callback?code=c&state=s1"),
            Some("http://127.0.0.1:12345/oauth/callback?code=c&state=s1".into())
        );
        assert!(!Flow::new(flow).expect("flow").needs_manual_redirect());
    }
}
