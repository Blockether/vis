//! Cloud Code project discovery and the Antigravity request envelope.
use super::*;

pub const TIMEOUT_MS: u64 = 30_000;
pub const ONBOARD_ATTEMPTS: u8 = 5;
pub const ONBOARD_DELAY_MS: u64 = 2000;
const UA: &str = "antigravity/hub/2.24.0 (aidev_client; os_type=darwin; arch=arm64; cl=1000335682)";

/// The body of `loadCodeAssist`.
#[derive(Serialize)]
struct Load {
    metadata: Ide,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Ide {
    ide_type: &'static str,
}

/// The body of `onboardUser`. Its names are in snake case.
#[derive(Serialize)]
struct Onboard<'a> {
    tier_id: &'a str,
    metadata: OnboardIde,
}

#[derive(Serialize)]
struct OnboardIde {
    ide_type: &'static str,
    ide_version: &'static str,
    ide_name: &'static str,
}

/// The body of `fetchAvailableModels`.
#[derive(Serialize)]
struct Models<'a> {
    project: &'a str,
}

/// The envelope of a Gemini request. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Envelope<'a> {
    project: &'a str,
    model: &'a str,
    request: Object,
    request_type: &'static str,
    user_agent: &'static str,
    request_id: String,
}

fn request(facts: &ProviderFacts, method: &str, body: &impl Serialize) -> HttpRequest {
    post(
        facts,
        &format!("/v1internal:{method}"),
        body,
        false,
        Headers::from([("user-agent".into(), UA.into())]),
    )
}

pub fn load_project(facts: &ProviderFacts) -> HttpRequest {
    request(
        facts,
        "loadCodeAssist",
        &Load {
            metadata: Ide {
                ide_type: "ANTIGRAVITY",
            },
        },
    )
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Project {
    Ready(String),
    Onboard(String),
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Tier<'a> {
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
    #[serde(rename = "isDefault", deserialize_with = "flag")]
    is_default: Option<bool>,
}

/// The reply of `loadCodeAssist` and the `response` of `onboardUser`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Account {
    #[serde(rename = "cloudaicompanionProject")]
    project: Value,
    #[serde(deserialize_with = "values")]
    allowed_tiers: Vec<Value>,
    current_tier: Value,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Onboarding {
    #[serde(deserialize_with = "flag")]
    done: Option<bool>,
    #[serde(deserialize_with = "object")]
    response: Account,
}

/// The ID of a project or a tier: a text, or an object that has it.
fn name(value: &Value) -> Option<String> {
    let id = value.as_str().map(Cow::Borrowed);
    let id = id.or_else(|| view::<Tier<'_>>(value).id);
    id.filter(|id| !id.trim().is_empty()).map(Cow::into_owned)
}

/// `Err` means that the body is not JSON.
pub fn parse_project(body: &str) -> Result<Project, Error> {
    let account: Account = read(body).map_err(|_| Error::InvalidJson)?;
    if let Some(project) = name(&account.project) {
        return Ok(Project::Ready(project));
    }
    let tiers = account.allowed_tiers.iter();
    let mut defaults = tiers
        .clone()
        .filter(|tier| view::<Tier<'_>>(*tier).is_default == Some(true));
    let tier = defaults
        .find_map(name)
        .or_else(|| tiers.clone().find_map(name))
        .or_else(|| name(&account.current_tier));
    Ok(Project::Onboard(tier.unwrap_or_else(|| "free-tier".into())))
}

pub fn onboard(facts: &ProviderFacts, tier: &str) -> HttpRequest {
    request(
        facts,
        "onboardUser",
        &Onboard {
            tier_id: tier,
            metadata: OnboardIde {
                ide_type: "ANTIGRAVITY",
                ide_version: "2.24.0",
                ide_name: "antigravity",
            },
        },
    )
}

/// The project, when the onboarding is done.
pub fn parse_onboard(body: &str) -> Option<String> {
    let reply: Onboarding = read(body).ok()?;
    name(&reply.response.project).filter(|_| reply.done == Some(true))
}

pub fn fetch_models(facts: &ProviderFacts, project: &str) -> HttpRequest {
    request(facts, "fetchAvailableModels", &Models { project })
}

/// The host supplies a fresh UUID per call.
pub fn build_request(
    input: &CanonicalRequest,
    facts: &ProviderFacts,
    project: &str,
    uuid: &str,
) -> HttpRequest {
    request(
        facts,
        "generateContent",
        &Envelope {
            project,
            model: &input.model,
            request: gemini::request_body(input, facts, true),
            request_type: "agent",
            user_agent: "antigravity",
            request_id: format!("agent-{uuid}"),
        },
    )
}
