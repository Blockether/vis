use super::common::answer;
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::ApiFuture,
    views::{Sent, fields, strict},
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::collections::BTreeMap;
use vis_contract::gateway::WebLaunchGrant;

pub(super) const ROUTES: super::Area = &[
    (Method::Post, "/v1/web/launches", mint),
    (Method::Post, "/v1/web/launches/redeem", redeem),
    (Method::Get, "/v1/web/brand", brand),
    (Method::Put, "/v1/web/brand", brand),
    (Method::Delete, "/v1/web/brand", brand),
];

const TTL_MS: u64 = 5 * 60 * 1000;

/// The one-time codes of `vis-agent web`.
#[derive(Debug, Default)]
pub(crate) struct Launches {
    /// Each code with the wall time when it expires.
    codes: BTreeMap<String, u64>,
    /// A browser can suspend a tab and has no process lease. After its first
    /// launch the gateway stays up for reloads until the operator stops it.
    is_opened: bool,
}

impl Launches {
    /// Whether a browser opened, or can still open, the web client.
    pub(crate) fn is_used(&self, now: u64) -> bool {
        self.is_opened || self.codes.values().any(|expiry| *expiry > now)
    }

    fn redeem(&mut self, code: &str, now: u64) -> bool {
        let is_valid = self.codes.remove(code).is_some_and(|expiry| expiry > now);
        self.is_opened |= is_valid;
        is_valid
    }
}

fn mint<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        if !matches!(req.admission, Some(crate::Admission::Gateway { .. })) {
            return Err(ApiError::new(
                401,
                "unauthorized",
                "a web launch needs the gateway token",
            ));
        }
        let mut bytes = [0; 32];
        if !g.ports.random.fill(&mut bytes) {
            return Err(ApiError::new(
                500,
                "internal-error",
                "Cannot allocate a web launch code.",
            ));
        }
        let code = vis_codec::base64::base64_encode(&bytes)
            .trim_end_matches('=')
            .replace('+', "-")
            .replace('/', "_");
        let now = g.ports.clock.wall_ms();
        let expires = now.saturating_add(TTL_MS);
        let codes = &mut g.web.lock().codes;
        codes.retain(|_, expiry| *expiry > now);
        if codes.len() >= 1024 {
            return Err(ApiError::new(
                429,
                "launch-limit",
                "Too many active web launch codes.",
            ));
        }
        codes.insert(code.clone(), expires);
        Ok(Response::json(
            200,
            &json!({"code":code,"expires_at":expires,"gateway_id":g.id}),
        ))
    })
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Redeemed {
    code: Sent<String>,
}

fn redeem<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let code = req
            .body_json()
            .await
            .ok()
            .and_then(|body| fields::<Redeemed>(body).code.into_value());
        let now = g.ports.clock.wall_ms();
        if !code.is_some_and(|code| g.web.lock().redeem(code.trim(), now)) {
            return Err(ApiError::new(
                404,
                "launch-not-found",
                "This launch link was already used or has expired. Run `vis-agent web` again.",
            ));
        }
        let grant = WebLaunchGrant {
            gateway_id: g.id.clone(),
            token: g.config.token.clone(),
            require_token: g.requires_token(),
            machine_name: g.status().await.machine_name,
        };
        let mut response = answer(200, grant)?;
        response.headers.insert("cache-control", "no-store");
        Ok(response)
    })
}

fn brand<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let host = g.services().site.as_ref();
        match req.method.as_str() {
            "GET" => {
                let mut value = if let Some(site) = host {
                    site.brand(None).await?
                } else {
                    json!({})
                };
                if brand_fault(&value).is_some() {
                    value = json!({});
                }
                let mut response = Response::json(200, &value);
                response.headers.insert("cache-control", "no-cache");
                Ok(response)
            }
            "PUT" => {
                let value = req.body_json().await?;
                if let Some(message) = brand_fault(&value) {
                    return Err(ApiError::new(400, "invalid-brand", message));
                }
                let host = host.ok_or_else(no_site)?;
                Ok(Response::json(200, &host.brand(Some(Some(value))).await?))
            }
            _ => {
                host.ok_or_else(no_site)?.brand(Some(None)).await?;
                Ok(Response::empty(204))
            }
        }
    })
}

fn no_site() -> ApiError {
    ApiError::new(
        503,
        "site-unavailable",
        "The web brand store is unavailable.",
    )
}

fn string(value: &Value, min: usize, max: usize) -> Option<&str> {
    value
        .as_str()
        .filter(|s| (min..=max).contains(&s.chars().count()))
}

fn href(value: &Value) -> bool {
    value.as_str().is_some_and(is_href)
}

fn is_href(text: &str) -> bool {
    text.chars().count() <= 2048 && (text.starts_with("https://") || text.starts_with("http://"))
}

fn logo(value: &Value) -> bool {
    string(value, 1, 262144).is_some_and(|s| {
        s.starts_with("https://")
            || s.strip_prefix('/')
                .is_some_and(|rest| !rest.is_empty() && !rest.starts_with(['/', '\\']))
            || s.strip_prefix("data:image/").is_some_and(|rest| {
                ["png", "jpeg", "webp", "svg+xml"].iter().any(|kind| {
                    rest.strip_prefix(kind)
                        .is_some_and(|tail| tail.starts_with(";base64,"))
                })
            })
    })
}

const THEMES: &[&str] = &[
    "blockether-dark",
    "blockether-light",
    "high-contrast-dark",
    "paper",
    "solarized-dark",
    "solarized-light",
    "tokyonight-day",
    "tokyonight-moon",
    "tokyonight-night",
    "tokyonight-storm",
    "vis-dark",
    "vis-light",
];

fn theme_slug(text: &str) -> bool {
    !text.is_empty()
        && text.len() <= 64
        && text.split('-').all(|segment| {
            !segment.is_empty()
                && segment
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
        })
}

fn theme_fault(value: &Value) -> Option<String> {
    let Some(theme) = value.as_object() else {
        return Some("theme - expected an object".into());
    };
    if theme
        .keys()
        .any(|k| !matches!(k.as_str(), "label" | "base" | "colors"))
    {
        return Some("theme - unknown property".into());
    }
    if theme
        .get("label")
        .is_some_and(|v| string(v, 1, 40).is_none())
    {
        return Some("theme.label - expected a string with 1 to 40 characters".into());
    }
    let Some(base) = theme
        .get("base")
        .and_then(Value::as_str)
        .filter(|base| theme_slug(base))
    else {
        return Some("theme.base - expected a theme ID".into());
    };
    if !THEMES.contains(&base) {
        return Some(format!(
            "theme.base - the web app ships no theme {base}; it ships {}",
            THEMES.join(", ")
        ));
    }
    if let Some(colors) = theme.get("colors") {
        let Some(colors) = colors.as_object().filter(|colors| colors.len() <= 128) else {
            return Some("theme.colors - expected an object with at most 128 properties".into());
        };
        let mut unknown = Vec::new();
        for (k, v) in colors {
            if !k.starts_with("--")
                || !v.as_str().is_some_and(|s| {
                    s.strip_prefix('#').is_some_and(|hex| {
                        hex.len() == 6 && hex.bytes().all(|b| b.is_ascii_hexdigit())
                    })
                })
            {
                return Some(
                    "theme.colors - expected CSS variable names and six-digit hex colors".into(),
                );
            }
            if !COLORS.split_ascii_whitespace().any(|color| color == k)
                && !(base == "high-contrast-dark" && HIGH_CONTRAST.contains(&k.as_str()))
            {
                unknown.push(k.as_str());
            }
        }
        if !unknown.is_empty() {
            return Some(format!(
                "theme.colors - the theme {base} has no variable {}",
                unknown.join(", ")
            ));
        }
    }
    None
}

fn link(value: &Value) -> bool {
    const ICONS: &str = "app review code terminal files search git branch checklist chart dashboard activity calendar clock mail chat users globe database cloud server shield lock key settings tools rocket flask music image book lightning board";
    strict(value).is_ok_and(|Link { label, href, icon }| {
        (1..=40).contains(&label.chars().count())
            && is_href(&href)
            && ICONS.split_ascii_whitespace().any(|name| name == icon)
    })
}

/// A link of the web brand.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Link {
    label: String,
    href: String,
    icon: String,
}

fn brand_fault(value: &Value) -> Option<String> {
    let Some(brand) = value.as_object() else {
        return Some("Expected a web brand object".into());
    };
    for (key, value) in brand {
        if matches!(key.as_str(), "name" | "logo" | "href") && !value.is_string() {
            let kind = match value {
                Value::Null => "null",
                Value::Bool(_) => "boolean",
                Value::Number(n) if !n.is_f64() => "integer",
                Value::Number(_) => "number",
                Value::Array(_) => "array",
                Value::Object(_) => "object",
                Value::String(_) => "string",
            };
            return Some(format!("/{key} - expected string, got {kind} (type)"));
        }
        let valid = match key.as_str() {
            "name" => string(value, 1, 24).is_some(),
            "logo" => logo(value),
            "href" => href(value),
            "links" => value
                .as_array()
                .is_some_and(|links| links.len() <= 6 && links.iter().all(link)),
            "theme" => {
                if let fault @ Some(_) = theme_fault(value) {
                    return fault;
                }
                true
            }
            _ => false,
        };
        if !valid {
            return Some(format!("{key} - invalid web brand property"));
        }
    }
    None
}

const HIGH_CONTRAST: &[&str] = &[
    "--ok-surface",
    "--err-surface",
    "--err-edge",
    "--level-machine",
    "--level-project",
    "--page",
];
const COLORS: &str = "--bg --fg --box-bg --box-fg --surface --panel2 --dialog-fg --dialog-title-bg --dialog-title-fg --dialog-border --dialog-shadow --dialog-hint --dim --dialog-hint-key --input-field-bg --button-bg --button-fg --user-bubble-bg --user-bubble-fg --user-role-fg --turn-separator-bg --turn-separator-fg --ai-bubble-bg --ai-bubble-fg --ai-role-fg --iteration-header-fg --iteration-header-bg --answer-bg --answer-fg --answer-sep-bg --answer-sep-fg --md-h1-fg --md-h2-fg --md-h3-fg --md-summary-bg --md-summary-fg --code-bg --code-fg --code-ok-bg --code-err-bg --code-success --code-error --code-syntax-keyword --code-syntax-special --code-syntax-string --code-syntax-number --code-syntax-comment --code-border --code-duration --code-result --code-error-result --result-bg --result-path-bg --result-path-fg --result-highlight-fg --warning --warning-bg --warning-border --cancelled-bg --cancelled-fg --ok --err --primary --primary-fg --accent --secondary --link-fg --link-arrow-fg --link-url-fg --link-hover-bg --link-hover-fg --footer-fg --footer-muted --footer-strong --footer-spinner --footer-warning --footer-error --hover --line --line2 --field-edge";

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        Body, Config, Ports,
        ports::Readiness,
        testing::{CountedIds, InlineSpawner, ManualClock, race, ready},
    };
    use std::sync::Arc;
    use vis_codec::lock::Lock;

    #[test]
    fn a_launch_keeps_the_gateway_in_use_at_each_moment() {
        race(
            || {
                let launches = Lock::new(Launches::default());
                launches.lock().codes.insert("code".into(), 10);
                launches
            },
            |web| assert!(web.lock().redeem("code", 1)),
            |web| assert!(web.lock().is_used(1)),
            |web| assert!(web.lock().is_used(20)),
        );
    }

    #[test]
    fn launch_needs_a_secret_and_redeems_only_once_before_expiry() {
        let clock = Arc::new(ManualClock::new(500));
        let g = Gateway::new(
            Config {
                managed: true,
                token: "private".into(),
                ..Config::default()
            },
            Ports {
                clock: clock.clone(),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
        );
        let mint = |authenticated| {
            let mut req = Request::new("POST", "/v1/web/launches");
            req.headers
                .insert("x-vis-protocol", g.protocol()["protocol"].to_string());
            if authenticated {
                req.headers.insert("x-vis-gateway-secret", "private");
            }
            ready(g.handle(req))
        };
        let redeem = |code: &Value| {
            ready(
                g.handle(
                    Request::new("POST", "/v1/web/launches/redeem")
                        .with_body(json!({"code":code}).to_string().into_bytes()),
                ),
            )
        };
        let json = |response: Response| match response.body {
            Body::Bytes(bytes) => serde_json::from_slice::<Value>(&bytes).unwrap(),
            _ => panic!("expected a JSON body"),
        };
        assert_eq!(mint(false).status, 401);
        let launch = json(mint(true));
        clock.advance(TTL_MS);
        assert!(g.managed_idle());
        assert_eq!(redeem(&launch["code"]).status, 404);
        let launch = json(mint(true));
        assert!(!g.managed_idle());
        let grant = redeem(&launch["code"]);
        assert_eq!(grant.headers.get("cache-control"), Some("no-store"));
        assert_eq!(json(grant)["token"], "private");
        assert_eq!(redeem(&launch["code"]).status, 404);
        let expired = json(mint(true));
        clock.advance(TTL_MS);
        assert_eq!(redeem(&expired["code"]).status, 404);
        assert!(!g.managed_idle());
    }

    #[test]
    fn brand_refuses_dangerous_links_and_unknown_theme_colors() {
        assert!(brand_fault(&json!({"logo":"//outside"})).is_some());
        assert!(brand_fault(&json!({"href":"javascript:bad"})).is_some());
        assert!(
            brand_fault(&json!({"theme":{"base":"vis-dark","colors":{"--made-up":"#000000"}}}))
                .is_some()
        );
        assert_eq!(
            brand_fault(&json!({"theme":{"base":"vis-dark","colors":{"--bg":"#112233"}}})),
            None
        );
    }
}
