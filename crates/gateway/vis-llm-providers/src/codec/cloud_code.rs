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

/// What the envelope of a Gemini request says of the call.
pub(super) struct Call<'a> {
    pub project: &'a str,
    pub model: &'a str,
    pub uuid: &'a str,
}

impl Call<'_> {
    pub(super) fn envelope(&self, request: Fields<'_>) -> Vec<u8> {
        json_bytes(&Envelope {
            project: self.project,
            model: self.model,
            request,
            request_type: "agent",
            user_agent: "antigravity",
            request_id: self.uuid,
        })
    }
}

/// The envelope of a Gemini request. The field order is the order on the wire.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Envelope<'a> {
    project: &'a str,
    model: &'a str,
    request: Fields<'a>,
    request_type: &'static str,
    user_agent: &'static str,
    #[serde(serialize_with = "agent_id")]
    request_id: &'a str,
}

fn agent_id<S: serde::Serializer>(uuid: &&str, out: S) -> Result<S::Ok, S::Error> {
    out.collect_str(&format_args!("agent-{uuid}"))
}

fn request(facts: &ProviderFacts, method: &str, body: &impl Serialize) -> HttpRequest {
    post(
        facts,
        &format!("/v1internal:{method}"),
        body,
        false,
        Headers::from([(Header::UserAgent, UA.into())]),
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
struct Tier {
    #[serde(deserialize_with = "filled")]
    id: Option<String>,
    #[serde(rename = "isDefault", deserialize_with = "flag")]
    is_default: Option<bool>,
}

/// The reply of `loadCodeAssist` and the `response` of `onboardUser`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Account {
    #[serde(rename = "cloudaicompanionProject", deserialize_with = "project_id")]
    project: Option<String>,
    #[serde(deserialize_with = "rows")]
    allowed_tiers: Vec<Tier>,
    #[serde(deserialize_with = "object")]
    current_tier: Tier,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Onboarding {
    #[serde(deserialize_with = "flag")]
    done: Option<bool>,
    #[serde(deserialize_with = "object")]
    response: Account,
}

/// The ID of a project: a text, or an object that has it.
fn project_id<'de, D: Deserializer<'de>>(from: D) -> Result<Option<String>, D::Error> {
    let project = Value::deserialize(from)?;
    if let Value::String(id) = project {
        return Ok(Some(id).filter(|id| !id.trim().is_empty()));
    }
    Ok(view::<Tier>(&project).id)
}

/// `Err` means that the body is not JSON.
pub fn parse_project(body: &str) -> Result<Project, Error> {
    let account: Account = read(body).map_err(|_| Error::InvalidJson)?;
    if let Some(project) = account.project {
        return Ok(Project::Ready(project));
    }
    let mut tiers = account.allowed_tiers;
    // The default tiers come first. The rest keep their order.
    tiers.sort_by_key(|tier| tier.is_default != Some(true));
    let mut tiers = tiers.into_iter().chain([account.current_tier]);
    let tier = tiers.find_map(|tier| tier.id);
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
    reply.response.project.filter(|_| reply.done == Some(true))
}

pub fn fetch_models(facts: &ProviderFacts, project: &str) -> HttpRequest {
    request(facts, "fetchAvailableModels", &Models { project })
}

/// The request of a model call, without its body.
pub(super) fn inference(facts: &ProviderFacts) -> HttpRequest {
    let headers = Headers::from([(Header::UserAgent, UA.into())]);
    let path = "/v1internal:generateContent";
    post_bytes(facts, path, Vec::new(), false, headers)
}

/// The host supplies a fresh UUID per call.
pub fn build_request(
    input: &CanonicalRequest,
    facts: &ProviderFacts,
    project: &str,
    uuid: &str,
) -> HttpRequest {
    let call = Call {
        project,
        model: &input.model,
        uuid,
    };
    let mut wire = inference(facts);
    wire.body = call.envelope(gemini::request_body(input, facts, true));
    wire
}
