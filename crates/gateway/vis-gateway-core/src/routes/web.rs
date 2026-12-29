use super::common::answer;
use crate::{
    ApiError, Gateway, Header, Method, Params, Request, Response,
    services::ApiFuture,
    views::{Exact, Sent, fields},
};
use serde::Deserialize;
use serde_json::Value;
use std::collections::BTreeMap;
use vis_contract::web::{WebBrand, WebBrandLink, WebBrandTheme, WebLaunch, WebLaunchGrant};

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
        let code = vis_contract::base64::base64_encode(&bytes)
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
        let launch = WebLaunch {
            code,
            expires_at: i64::try_from(expires).unwrap_or(i64::MAX),
            gateway_id: g.id.clone(),
        };
        answer(200, launch)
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
            .map(|body| fields::<Redeemed>(body).code.into_value())?;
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
        response.headers.insert(Header::CacheControl, "no-store");
        Ok(response)
    })
}

fn brand<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let host = g.services().site.as_ref();
        match req.method.as_str() {
            "GET" => {
                let brand = match host {
                    Some(site) => site.brand().await?,
                    None => WebBrand::default(),
                };
                let brand = match brand_fault(&brand) {
                    Some(_) => WebBrand::default(),
                    None => brand,
                };
                let mut response = answer(200, brand)?;
                response.headers.insert(Header::CacheControl, "no-cache");
                Ok(response)
            }
            "PUT" => {
                let brand = sent_brand(req.body_json().await?)
                    .map_err(|message| ApiError::new(400, "invalid-brand", message))?;
                let host = host.ok_or_else(no_site)?;
                host.save_brand(Some(brand.clone())).await?;
                answer(200, brand)
            }
            _ => {
                host.ok_or_else(no_site)?.save_brand(None).await?;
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

fn is_long(text: &str, max: usize) -> bool {
    (1..=max).contains(&text.chars().count())
}

fn is_href(text: &str) -> bool {
    text.chars().count() <= 2048 && (text.starts_with("https://") || text.starts_with("http://"))
}

fn is_logo(text: &str) -> bool {
    let is_picture = |rest: &str| {
        let kinds = ["png", "jpeg", "webp", "svg+xml"];
        let mut tails = kinds.iter().filter_map(|kind| rest.strip_prefix(kind));
        tails.any(|tail| tail.starts_with(";base64,"))
    };
    let is_path = |rest: &str| !rest.is_empty() && !rest.starts_with(['/', '\\']);
    is_long(text, 262_144)
        && (text.starts_with("https://")
            || text.strip_prefix('/').is_some_and(is_path)
            || text.strip_prefix("data:image/").is_some_and(is_picture))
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

fn theme_fault(theme: &WebBrandTheme) -> Option<String> {
    if theme.label.as_ref().is_some_and(|text| !is_long(text, 40)) {
        return Some("theme.label - expected a string with 1 to 40 characters".into());
    }
    let base = theme.base.as_str();
    if !theme_slug(base) {
        return Some("theme.base - expected a theme ID".into());
    }
    if !THEMES.contains(&base) {
        return Some(format!(
            "theme.base - the web app ships no theme {base}; it ships {}",
            THEMES.join(", ")
        ));
    }
    let colors = theme.colors.as_ref()?;
    if colors.len() > 128 {
        return Some("theme.colors - expected an object with at most 128 properties".into());
    }
    let is_color = |text: &str| {
        let hex = text.strip_prefix('#');
        hex.is_some_and(|hex| hex.len() == 6 && hex.bytes().all(|byte| byte.is_ascii_hexdigit()))
    };
    let is_pair = |(name, color): (&String, &String)| name.starts_with("--") && is_color(color);
    if !colors.iter().all(is_pair) {
        return Some("theme.colors - expected CSS variable names and six-digit hex colors".into());
    }
    let is_known = |name: &str| COLORS.split_ascii_whitespace().any(|color| color == name);
    let is_public = |name: &str| name.strip_prefix("--vis-color-").is_some_and(is_known);
    let unknown = colors.keys().map(String::as_str);
    let unknown: Vec<_> = unknown.filter(|name| !is_public(name)).collect();
    (!unknown.is_empty()).then(|| {
        format!(
            "theme.colors - the web app has no color variable {}",
            unknown.join(", ")
        )
    })
}

/// The brand in `body`, or what is wrong with it.
fn sent_brand(body: Value) -> Result<WebBrand, String> {
    let brand = serde_json::from_value(body);
    let Exact::<WebBrand>(brand) =
        brand.map_err(|error| format!("Expected a web brand object: {error}"))?;
    brand_fault(&brand).map_or(Ok(brand), Err)
}

fn brand_fault(brand: &WebBrand) -> Option<String> {
    let is_link = |link: &WebBrandLink| is_long(&link.label, 40) && is_href(&link.href);
    let is_list = |links: &Vec<WebBrandLink>| links.len() <= 6 && links.iter().all(is_link);
    let fields = [
        (
            "name",
            brand.name.as_deref().is_none_or(|text| is_long(text, 24)),
        ),
        ("logo", brand.logo.as_deref().is_none_or(is_logo)),
        ("href", brand.href.as_deref().is_none_or(is_href)),
        ("links", brand.links.as_ref().is_none_or(is_list)),
    ];
    let wrong = fields.iter().find(|(_, is_valid)| !is_valid);
    let wrong = wrong.map(|(name, _)| format!("{name} - invalid web brand property"));
    wrong.or_else(|| theme_fault(brand.theme.as_ref()?))
}

/// The public colors of `themes.generated.css`, without the `--vis-color-` prefix.
const COLORS: &str = "bg fg box-bg box-fg surface panel2 dialog-fg dialog-title-bg dialog-title-fg dialog-border dialog-hint dim dialog-hint-key input-field-bg button-bg button-fg user-bubble-bg user-bubble-fg user-role-fg turn-separator-bg turn-separator-fg ai-bubble-bg ai-bubble-fg ai-role-fg answer-bg answer-fg answer-sep-fg md-h1-fg md-h2-fg md-h3-fg code-bg code-fg code-ok-bg code-err-bg code-success code-error code-syntax-keyword code-syntax-special code-syntax-string code-syntax-number code-syntax-comment code-border code-duration code-result code-error-result result-bg result-path-bg result-path-fg warning warning-bg warning-border cancelled-bg cancelled-fg ok err primary primary-fg accent link-fg link-hover-fg footer-fg footer-muted footer-strong footer-spinner footer-warning footer-error hover line line2 field-edge ok-surface err-surface err-edge level-machine level-project page project-header project-header-active project-header-border set-sessions set-spaces standing";

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        Body, Config, Ports,
        ports::Readiness,
        testing::{CountedIds, InlineSpawner, ManualClock, race, ready},
    };
    use serde_json::json;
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
                .insert(Header::Protocol, g.protocol().protocol.to_string());
            if authenticated {
                req.headers.insert(Header::GatewaySecret, "private");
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
        assert_eq!(grant.headers.get(Header::CacheControl), Some("no-store"));
        assert_eq!(json(grant)["token"], "private");
        assert_eq!(redeem(&launch["code"]).status, 404);
        let expired = json(mint(true));
        clock.advance(TTL_MS);
        assert_eq!(redeem(&expired["code"]).status, 404);
        assert!(!g.managed_idle());
    }

    #[test]
    fn brand_refuses_dangerous_links_and_unknown_theme_colors() {
        let fault = |body| sent_brand(body).unwrap_err();
        let themed = |theme| json!({"theme":theme});
        for (body, message) in [
            (json!([]), "Expected a web brand object: "),
            (json!({"name":null}), "Expected a web brand object: "),
            (json!({"title":"Acme"}), "Expected a web brand object: "),
            (json!({"name":""}), "name - "),
            (json!({"logo":"//outside"}), "logo - "),
            (json!({"href":"javascript:bad"}), "href - "),
            (
                json!({"links":[{"icon":"app","label":"","href":"https://a"}]}),
                "links - ",
            ),
            (themed(json!({"base":"none"})), "theme.base - "),
            (
                themed(json!({"base":"vis-dark","colors":{"--made-up":"#000000"}})),
                "theme.colors - the web app has no color variable --made-up",
            ),
            (
                themed(json!({"base":"vis-dark","colors":{"--vis-color-bg":"red"}})),
                "theme.colors - ",
            ),
        ] {
            let fault = fault(body);
            assert!(fault.starts_with(message), "{fault}");
        }
        let brand = json!({
            "name":"Acme", "logo":"/logo.png", "href":"https://acme.test",
            "links":[{"icon":"app","label":"Home","href":"https://acme.test"}],
            "theme":{"base":"vis-dark","colors":{"--vis-color-bg":"#112233"}}
        });
        assert_eq!(json!(sent_brand(brand.clone()).unwrap()), brand);
    }
}
