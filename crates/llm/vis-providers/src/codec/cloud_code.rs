//! Cloud Code project discovery and the Antigravity request envelope.
use super::*;

pub const TIMEOUT_MS: u64 = 30_000;
pub const ONBOARD_ATTEMPTS: u8 = 5;
pub const ONBOARD_DELAY_MS: u64 = 2000;
const UA: &str = "antigravity/hub/2.24.0 (aidev_client; os_type=darwin; arch=arm64; cl=1000335682)";

fn request(facts: &ProviderFacts, method: &str, body: Value) -> HttpRequest {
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
        json!({"metadata":{"ideType":"ANTIGRAVITY"}}),
    )
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Project {
    Ready(String),
    Onboard(String),
}

fn name(v: &Value) -> Option<&str> {
    v.as_str()
        .or_else(|| v["id"].as_str())
        .filter(|s| !s.trim().is_empty())
}

pub fn parse_project(body: &Value) -> Project {
    if let Some(project) = name(&body["cloudaicompanionProject"]) {
        return Project::Ready(project.into());
    }
    let mut tiers = array(body, "allowedTiers");
    let tier = tiers
        .clone()
        .filter(|v| v["isDefault"] == true)
        .find_map(name)
        .or_else(|| tiers.find_map(name))
        .or_else(|| name(&body["currentTier"]))
        .unwrap_or("free-tier");
    Project::Onboard(tier.into())
}

pub fn onboard(facts: &ProviderFacts, tier: &str) -> HttpRequest {
    request(
        facts,
        "onboardUser",
        json!({"tier_id":tier,"metadata":{"ide_type":"ANTIGRAVITY","ide_version":"2.24.0","ide_name":"antigravity"}}),
    )
}

pub fn parse_onboard(body: &Value) -> Option<&str> {
    if body["done"] != true {
        return None;
    }
    name(&body["response"]["cloudaicompanionProject"])
}

pub fn fetch_models(facts: &ProviderFacts, project: &str) -> HttpRequest {
    request(facts, "fetchAvailableModels", json!({"project":project}))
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
        json!({"project":project,"model":input.model,"request":gemini::request_body(input,facts,true),
      "requestType":"agent","userAgent":"antigravity","requestId":format!("agent-{uuid}")}),
    )
}
