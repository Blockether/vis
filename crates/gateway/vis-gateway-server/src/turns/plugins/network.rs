//! An owner grants one fixed public HTTPS request to a server action.
//! Only the gateway constructs the request. The worker supplies the JSON body.
use super::{ApiError, BTreeSet, NativeTurns, PluginPackage, Value, error, invalid, rejected};
use serde::Deserialize;
use std::{io::Read, path::PathBuf, time::Duration};
pub(super) use vis_contract::extensions::PluginNetworkResponse as Response;
use vis_contract::extensions::{PluginNetworkRule as Rule, PluginNetworkRuleMethod as Verb};
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{Header, Headers, HttpRequest, Method};

pub(super) const REQUEST_LIMIT: usize = 64 * 1024;
const RESPONSE_LIMIT: usize = 256 * 1024;

fn endpoint(url: &str) -> bool {
    let Some((host, path)) = url.strip_prefix("https://").and_then(|u| u.split_once('/')) else {
        return false;
    };
    url.len() <= 512
        && host.len() <= 253
        && host
            .rsplit_once('.')
            .is_some_and(|(_, tld)| tld.bytes().all(|b| b.is_ascii_lowercase()))
        && host.split('.').all(|label| {
            (1..=63).contains(&label.len())
                && !label.starts_with('-')
                && !label.ends_with('-')
                && label
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
        })
        && path
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"-._~/".contains(&b))
        && !path.split('/').any(|part| matches!(part, "." | ".."))
}

pub(super) fn validate(p: &PluginPackage) -> Result<(), ApiError> {
    let mut names = BTreeSet::new();
    if p.manifest.grants.is_some() {
        return Err(invalid());
    }
    for rule in p.manifest.network.iter().flatten() {
        if rule.action == "read"
            || !names.insert(&rule.action)
            || !p.manifest.actions.iter().any(|a| a.kind == rule.action)
            || !endpoint(&rule.url)
        {
            return Err(invalid());
        }
    }
    Ok(())
}

pub(super) fn replace(p: &mut PluginPackage, grants: Vec<String>) -> Result<(), ApiError> {
    let mut names = BTreeSet::new();
    let rules = p.manifest.network.as_deref().unwrap_or_default();
    if grants.len() > rules.len()
        || grants
            .iter()
            .any(|action| !names.insert(action) || !rules.iter().any(|rule| rule.action == *action))
    {
        return Err(invalid());
    }
    p.manifest.grants = (!grants.is_empty()).then_some(grants);
    Ok(())
}

pub(super) struct Permit {
    rule: Rule,
    token: Option<PathBuf>,
    http: NativeHttp,
    #[cfg(test)]
    fixture: bool,
}

pub(super) fn permit(
    host: &NativeTurns,
    p: &PluginPackage,
    action: &str,
) -> Result<Option<Permit>, ApiError> {
    let manifest = &p.manifest;
    let Some(rule) = manifest
        .network
        .iter()
        .flatten()
        .find(|r| r.action == action)
    else {
        return Ok(None);
    };
    if !manifest.grants.iter().flatten().any(|g| g == action) {
        return Err(error(
            403,
            "Allow this network action in Settings → Plugins → Permissions.",
        ));
    }
    let token =
        (rule.bearer == Some(true)).then(|| host.0.store.plugin_token(&manifest.id, action));
    Ok(Some(Permit {
        rule: rule.clone(),
        token,
        http: host.0.plugins.http.clone(),
        #[cfg(test)]
        fixture: false,
    }))
}

// A credential cannot move with a plugin update to another method or URL.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Credential {
    url: String,
    method: Verb,
    token: String,
}

fn token_file(path: PathBuf) -> Option<Credential> {
    if !path.symlink_metadata().ok()?.is_file() {
        return None;
    }
    let mut options = std::fs::OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.custom_flags(libc::O_NONBLOCK | libc::O_NOFOLLOW);
    }
    let file = options.open(path).ok()?;
    let metadata = file.metadata().ok()?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        if metadata.permissions().mode() & 0o077 != 0 {
            return None;
        }
    }
    if !metadata.is_file() || metadata.len() > 16384 {
        return None;
    }
    let mut bytes = Vec::new();
    file.take(16385).read_to_end(&mut bytes).ok()?;
    if bytes.len() > 16384 {
        return None;
    }
    serde_json::from_slice(&bytes).ok()
}

fn missing() -> ApiError {
    error(
        403,
        "Configure the private bearer token for this plugin action on the gateway.",
    )
}

fn failed() -> ApiError {
    error(
        502,
        "Plugin HTTPS request failed. Check the destination before retrying.",
    )
}

// The remote service defines the fields of a successful JSON read.
fn response_body(status: u16, bytes: &[u8]) -> Result<Option<Value>, ApiError> {
    if status != 200 || bytes.is_empty() {
        return Ok(None);
    }
    serde_json::from_slice(bytes)
        .map(Some)
        .map_err(|_| error(502, "Expected a JSON response."))
}

impl Permit {
    #[cfg(test)]
    pub(super) fn fixture() -> Self {
        Self {
            rule: Rule::new(
                "submit".into(),
                Verb::POST,
                "https://example.com/submit".into(),
            ),
            token: None,
            http: NativeHttp::default(),
            fixture: true,
        }
    }

    async fn prepare(&self, body: Option<Value>) -> Result<HttpRequest, ApiError> {
        let mut headers = Headers::new();
        let (method, body) = match (self.rule.method, body) {
            (Verb::GET, None) => (Method::Get, Vec::new()),
            (Verb::POST, Some(data)) => {
                let bytes = vis_codec::json::to_vec(&data).map_err(rejected)?;
                if bytes.len() > REQUEST_LIMIT {
                    return Err(error(413, "Plugin network request exceeds 64 KiB."));
                }
                headers.insert(Header::ContentType, "application/json");
                (Method::Post, bytes)
            }
            _ => {
                return Err(error(
                    400,
                    "GET requires no body. POST requires a JSON body.",
                ));
            }
        };
        headers.insert(Header::Accept, "application/json");
        if let Some(path) = self.token.clone() {
            let bearer = tokio::task::spawn_blocking(move || token_file(path))
                .await
                .ok()
                .flatten()
                .filter(|c| {
                    c.url == self.rule.url
                        && c.method == self.rule.method
                        && !c.token.is_empty()
                        && c.token
                            .bytes()
                            .all(|b| b.is_ascii_alphanumeric() || b"-._~+/=".contains(&b))
                })
                .ok_or_else(missing)?;
            headers.insert(Header::Authorization, format!("Bearer {}", bearer.token));
        }
        Ok(HttpRequest {
            method,
            url: self.rule.url.clone(),
            headers,
            body,
        })
    }

    pub(super) async fn request(self, body: Option<Value>) -> Result<Response, ApiError> {
        #[cfg(test)]
        if self.fixture {
            return Ok(Response { status: 201, body });
        }
        let request = self.prepare(body).await?;
        let send = async {
            // A service may echo the authorization header. Never expose its body.
            let (status, body) = if self.token.is_some() {
                (
                    self.http
                        .send_public_https_status(request)
                        .await
                        .map_err(|_| failed())?,
                    None,
                )
            } else {
                let (status, _, bytes) = self
                    .http
                    .public_https_bytes(request, RESPONSE_LIMIT)
                    .await
                    .map_err(|_| failed())?;
                let body = response_body(status, &bytes)?;
                (status, body)
            };
            if (300..400).contains(&status) {
                return Err(error(502, "Plugin HTTPS redirects are blocked."));
            }
            Ok(Response {
                status: status.into(),
                body,
            })
        };
        tokio::time::timeout(Duration::from_secs(15), send)
            .await
            .map_err(|_| failed())?
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::turns::behavior_tests::Home;
    use std::fs;

    #[test]
    fn only_fixed_dns_endpoints_can_be_approved() {
        for url in [
            "https://api.example.com/v1/items",
            "https://example.com/",
            "https://one.two-three.com/v0.1/_~",
        ] {
            assert!(endpoint(url), "{url}");
        }
        for url in [
            "https://localhost/",
            "https://127.0.0.1/",
            "http://example.org/",
            "https://evil@example.org/",
            "https://example.org:443/",
            "https://example.org/../a",
            "https://example.org/./a",
            "https://example.org/a%2fb",
            "https://example.org/?q",
            "https://example.org/#x",
            "https://example.org",
            "https://EXAMPLE.ORG/",
            "https://example.org./",
            "https://*.example.org/",
            "https://example.org/\n",
            "https://example.org/\\here",
            "https://.test/",
            "https://[::1]/",
        ] {
            assert!(!endpoint(url), "{url}");
        }
    }

    #[tokio::test]
    async fn a_bearer_is_bound_to_the_gateway_destination_and_never_part_of_the_payload() {
        let home = Home::new();
        let path = home.0.join("credential.json");
        let mut permit = Permit::fixture();
        permit.token = Some(path.clone());
        let body = || Some(Value::String("test".into()));
        assert_eq!(permit.prepare(body()).await.unwrap_err().status, 403);
        fs::write(
            &path,
            r#"{"url":"https://example.com/submit","method":"POST","token":"fake-secret"}"#,
        )
        .unwrap();
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            fs::set_permissions(&path, fs::Permissions::from_mode(0o644)).unwrap();
            assert_eq!(permit.prepare(body()).await.unwrap_err().status, 403);
            fs::set_permissions(&path, fs::Permissions::from_mode(0o600)).unwrap();
        }
        let request = permit.prepare(body()).await.unwrap();
        assert_eq!(
            request.headers.get(Header::Authorization),
            Some("Bearer fake-secret")
        );
        assert_eq!(request.body, br#""test""#);
        assert!(permit.prepare(None).await.is_err());
        permit.rule.method = Verb::GET;
        assert!(permit.prepare(body()).await.is_err());
        assert_eq!(permit.prepare(None).await.unwrap_err().status, 403);
        permit.rule.method = Verb::POST;
        permit.rule.url.push_str("/other");
        assert_eq!(permit.prepare(body()).await.unwrap_err().status, 403);
    }
}
