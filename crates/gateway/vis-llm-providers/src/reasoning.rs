//! Resolve reasoning controls after the router selects a model and API style.
use crate::{catalog::Model, presets::ApiStyle};
use serde::Serialize;
use serde_json::{Map, Value};
use vis_contract::open::fields_of;

const RUNGS: [&str; 7] = ["none", "minimal", "low", "medium", "high", "xhigh", "max"];

/// The fields of a request that control reasoning. The field order is the order on the wire.
#[derive(Default, Serialize)]
struct Controls {
    #[serde(skip_serializing_if = "Option::is_none")]
    reasoning_effort: Option<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    thinking: Option<Thinking>,
    #[serde(skip_serializing_if = "Option::is_none")]
    output_config: Option<OutputConfig>,
    #[serde(rename = "thinkingConfig", skip_serializing_if = "Option::is_none")]
    thinking_config: Option<ThinkingConfig>,
}

/// How a Claude or GLM model thinks.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(crate) enum Thinking {
    Adaptive {
        #[serde(skip_serializing_if = "Option::is_none")]
        display: Option<Display>,
        #[serde(skip_serializing_if = "Option::is_none")]
        block_binding: Option<BlockBinding>,
    },
    BetweenTools,
    Disabled,
    Enabled {
        #[serde(skip_serializing_if = "Option::is_none")]
        budget_tokens: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        clear_thinking: Option<bool>,
    },
}

/// What a provider does with a thinking block when the text before it changed.
#[derive(Clone, Copy, Serialize)]
#[serde(tag = "prefix_mismatch_behavior", rename_all = "snake_case")]
pub(crate) enum BlockBinding {
    DropBlock,
}

#[derive(Clone, Copy, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Display {
    Omitted,
    Summarized,
}

#[derive(Serialize)]
struct OutputConfig {
    effort: &'static str,
}

/// How a Gemini model thinks.
#[derive(Serialize)]
enum ThinkingConfig {
    #[serde(rename = "thinkingBudget")]
    Budget(u64),
    #[serde(rename = "thinkingLevel")]
    Level(String),
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum Wire {
    OpenAi,
    Claude,
    Zai,
    Glm,
    Gemini,
    Managed,
}

fn wire(provider: &str, style: ApiStyle, model: &Model) -> Wire {
    if matches!(style, ApiStyle::Gemini | ApiStyle::CloudCode) {
        return Wire::Gemini;
    }
    let name = &model.name;
    if provider == "github-copilot" && (name.starts_with("gemini-") || name.starts_with("grok-")) {
        return Wire::Managed;
    }
    if matches!(provider, "zai" | "zai-coding-plan" | "zai-coding") && name.starts_with("glm-") {
        return if ["glm-5.2", "glm-5.3", "glm-5.4"]
            .iter()
            .any(|stem| name.starts_with(stem))
        {
            Wire::Glm
        } else {
            Wire::Zai
        };
    }
    if style == ApiStyle::Messages {
        Wire::Claude
    } else {
        Wire::OpenAi
    }
}

fn rank(value: &str) -> Option<usize> {
    RUNGS
        .iter()
        .position(|rung| rung.eq_ignore_ascii_case(value.trim()))
}

pub(crate) fn configurable(provider: &str, style: ApiStyle, model: &Model) -> bool {
    model.reasoning == Some(true)
        && matches!(
            wire(provider, style, model),
            Wire::OpenAi | Wire::Claude | Wire::Glm
        )
}

pub(crate) fn options(provider: &str, style: ApiStyle, model: &Model) -> Vec<&'static str> {
    if !configurable(provider, style, model) {
        return Vec::new();
    }
    listed_rungs(model)
}

/// The rungs that the model lists in its effort options.
fn listed_rungs(model: &Model) -> Vec<&'static str> {
    let listed = |rung: &&str| {
        model
            .effort_options
            .iter()
            .any(|v| v.trim().eq_ignore_ascii_case(rung))
    };
    RUNGS.into_iter().filter(listed).collect()
}

pub(crate) fn adaptive(provider: &str, style: ApiStyle, model: &Model) -> bool {
    if wire(provider, style, model) != Wire::Claude || model.reasoning != Some(true) {
        return false;
    }
    let advertised = model.effort_options.iter().any(|v| rank(v).is_some());
    if advertised != model.budget_tokens {
        return advertised;
    }
    let name = model.name.to_ascii_lowercase().replace('.', "-");
    [
        "claude-fable-5",
        "claude-mythos-5",
        "claude-sonnet-5",
        "claude-opus-5",
        "claude-haiku-5-5",
        "claude-opus-4-6",
        "claude-opus-4-7",
        "claude-opus-4-8",
        "claude-sonnet-4-6",
    ]
    .iter()
    .any(|stem| {
        name.strip_prefix(stem)
            .is_some_and(|tail| tail.is_empty() || tail.starts_with('-'))
    })
}

fn at_most(wanted: usize, offered: &[&'static str]) -> Option<&'static str> {
    let mut thinking = offered
        .iter()
        .copied()
        .filter(|rung| rank(rung).is_some_and(|i| i >= 2))
        .peekable();
    let least = *thinking.peek()?;
    Some(
        thinking
            .take_while(|rung| rank(rung).is_some_and(|i| i <= wanted))
            .last()
            .unwrap_or(least),
    )
}

/// Produce only controls this route can accept. An explicit extra body can override them.
pub fn controls(
    provider: &str,
    style: ApiStyle,
    model: &Model,
    level: Option<&str>,
    effort: Option<&str>,
    display: Option<&str>,
) -> Map<String, Value> {
    if model.reasoning != Some(true) {
        return Map::new();
    }
    fields_of(resolve(provider, style, model, level, effort, display))
}

fn resolve(
    provider: &str,
    style: ApiStyle,
    model: &Model,
    level: Option<&str>,
    effort: Option<&str>,
    display: Option<&str>,
) -> Controls {
    let level = match level
        .map(str::trim)
        .unwrap_or_default()
        .to_ascii_lowercase()
        .as_str()
    {
        "off" => Some(0),
        "quick" | "low" => Some(1),
        "balanced" => Some(2),
        "deep" => Some(3),
        _ => None,
    };
    let offered = options(provider, style, model);
    let exact = effort
        .and_then(rank)
        .and_then(|i| RUNGS.get(i).copied())
        .filter(|rung| offered.contains(rung));
    let mut body = Controls::default();
    let wire = wire(provider, style, model);
    match wire {
        Wire::Managed => {}
        Wire::OpenAi => {
            let available = if offered.is_empty() {
                &RUNGS[2..=4]
            } else {
                offered.as_slice()
            };
            body.reasoning_effort = exact.or_else(|| {
                level.and_then(|i| {
                    if i == 0 {
                        available.first().copied()
                    } else {
                        at_most(*[0, 2, 3, 6].get(i)?, available)
                    }
                })
            });
        }
        Wire::Claude => {
            let name = model.name.replace('.', "-");
            let always_on = mandatory_thinking(&name);
            if !always_on && name != "claude-opus-5-5" && exact.is_none() && level == Some(0) {
                body.thinking = Some(if name == "claude-sonnet-5-5" {
                    Thinking::BetweenTools
                } else {
                    Thinking::Disabled
                });
            } else if adaptive(provider, style, model) {
                let is_omitted = display.is_some_and(|d| d.trim().eq_ignore_ascii_case("omitted"));
                body.thinking = Some(Thinking::Adaptive {
                    display: Some(if is_omitted {
                        Display::Omitted
                    } else {
                        Display::Summarized
                    }),
                    block_binding: None,
                });
                let available = if offered.is_empty() {
                    &RUNGS[2..]
                } else {
                    offered.as_slice()
                };
                body.output_config = exact
                    .or_else(|| level.and_then(|i| at_most(*[0, 2, 4, 6].get(i)?, available)))
                    .map(|effort| OutputConfig { effort });
            } else if let Some(effort) = exact {
                body.output_config = Some(OutputConfig { effort });
            } else if let Some(i @ 1..=3) = level
                && let Some(budget) = [0, 1024, 8192, 24000].get(i)
            {
                body.thinking = Some(Thinking::Enabled {
                    budget_tokens: Some(*budget),
                    clear_thinking: None,
                });
            }
        }
        Wire::Glm | Wire::Zai => {
            let is_glm = wire == Wire::Glm;
            let value = exact.or_else(|| {
                is_glm.then_some(level).flatten().and_then(|i| match i {
                    1 if offered.contains(&"low") => Some("low"),
                    2 => Some("high"),
                    3 => Some("max"),
                    _ => None,
                })
            });
            body.reasoning_effort = value;
            if exact.is_some() || level.is_some() {
                let enabled = value.is_some() || !is_glm && level.is_some_and(|i| i >= 2);
                body.thinking = Some(if enabled {
                    Thinking::Enabled {
                        budget_tokens: None,
                        // Vis asks the provider to keep earlier thinking across turns.
                        clear_thinking: is_glm.then_some(false),
                    }
                } else {
                    Thinking::Disabled
                });
            }
        }
        Wire::Gemini => {
            // Gemini 2.5 Pro cannot disable thinking. Its minimum is 128 tokens.
            if let Some(i) = level
                && model.budget_tokens
                && model.name.starts_with("gemini-2.5-")
            {
                let minimum = if model.name.starts_with("gemini-2.5-pro") {
                    128
                } else {
                    0
                };
                body.thinking_config = [minimum, 1024, 8192, 24000]
                    .get(i)
                    .map(|budget| ThinkingConfig::Budget(*budget));
            } else if let Some(i) = level.filter(|i| *i != 0)
                && model.name.starts_with("gemini-3")
            {
                let offered = listed_rungs(model);
                body.thinking_config = [0, 2, 3, 4]
                    .get(i)
                    .and_then(|w| at_most(*w, &offered))
                    .map(|level| ThinkingConfig::Level(level.to_ascii_uppercase()));
            }
        }
    }
    body
}

fn mandatory_thinking(name: &str) -> bool {
    matches!(name, "claude-sonnet-5-6" | "claude-opus-5-6")
}

/// Apply after routing so a fallback uses its own thinking policy.
pub fn reserve_thinking(request: &mut crate::canonical::CanonicalRequest) {
    if !request.short_answer {
        return;
    }
    let name = request.model.replace('.', "-");
    if mandatory_thinking(&name) || matches!(name.as_str(), "claude-opus-5-5" | "claude-sonnet-5-5")
    {
        request.max_tokens = request.max_tokens.map(|limit| limit.max(4096));
        request.reasoning_effort = Some("low".into());
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn claude_56_keeps_adaptive_thinking_at_low_effort_when_off() {
        for name in ["claude-opus-5-6", "claude-sonnet-5-6"] {
            let model = Model {
                name: name.into(),
                reasoning: Some(true),
                ..Model::default()
            };
            for provider in ["anthropic", "anthropic-coding-plan"] {
                let auto = controls(
                    provider,
                    ApiStyle::Messages,
                    &model,
                    None,
                    None,
                    Some("auto"),
                );
                assert_eq!(auto["thinking"]["display"], "summarized");
            }
            for display in ["summarized", "omitted"] {
                let body = controls(
                    "anthropic-coding-plan",
                    ApiStyle::Messages,
                    &model,
                    Some("off"),
                    None,
                    Some(display),
                );
                assert_eq!(
                    body["thinking"],
                    json!({"type":"adaptive","display":display})
                );
                assert_eq!(body["output_config"]["effort"], "low");
            }
        }
    }

    #[test]
    fn claude_fallbacks_accept_the_off_setting() {
        for (name, mode) in [
            ("claude-sonnet-5-5", "between_tools"),
            ("claude-opus-5-5", "adaptive"),
        ] {
            let model = Model {
                name: name.into(),
                reasoning: Some(true),
                ..Model::default()
            };
            let body = controls(
                "anthropic",
                ApiStyle::Messages,
                &model,
                Some("off"),
                None,
                None,
            );
            assert_eq!(body["thinking"]["type"], mode);
            if mode == "adaptive" {
                assert_eq!(body["output_config"]["effort"], "low");
            }
        }
    }

    #[test]
    fn reasoning_wire_cases() {
        let cases = [
            (
                "openai-codex",
                ApiStyle::Responses,
                "o3",
                "none high",
                false,
                Some("quick"),
                None,
                json!({"reasoning_effort":"high"}),
            ),
            (
                "openai-codex",
                ApiStyle::Responses,
                "o3",
                "none high",
                false,
                Some("deep"),
                Some(" NONE "),
                json!({"reasoning_effort":"none"}),
            ),
            (
                "openai-codex",
                ApiStyle::Responses,
                "o3",
                "none high",
                false,
                Some("deep"),
                Some("xhigh"),
                json!({"reasoning_effort":"high"}),
            ),
            (
                "github-copilot",
                ApiStyle::Chat,
                "gemini-3-pro",
                "low high",
                false,
                Some("deep"),
                Some("high"),
                json!({}),
            ),
            (
                "anthropic",
                ApiStyle::Messages,
                "claude-opus-4.8",
                "low high max",
                false,
                None,
                None,
                json!({"thinking":{"type":"adaptive","display":"omitted"}}),
            ),
            (
                "anthropic",
                ApiStyle::Messages,
                "claude-opus-4.8",
                "low high max",
                false,
                Some("balanced"),
                None,
                json!({"thinking":{"type":"adaptive","display":"omitted"},"output_config":{"effort":"high"}}),
            ),
            (
                "anthropic",
                ApiStyle::Messages,
                "claude-sonnet-4-5",
                "",
                true,
                Some("deep"),
                None,
                json!({"thinking":{"type":"enabled","budget_tokens":24000}}),
            ),
            (
                "anthropic",
                ApiStyle::Messages,
                "claude-sonnet-4-5",
                "",
                true,
                Some("off"),
                None,
                json!({"thinking":{"type":"disabled"}}),
            ),
            (
                "zai",
                ApiStyle::Messages,
                "glm-5.2",
                "high max",
                false,
                Some("quick"),
                None,
                json!({"thinking":{"type":"disabled"}}),
            ),
            (
                "zai",
                ApiStyle::Messages,
                "glm-5.3",
                "low high max",
                false,
                Some("quick"),
                None,
                json!({"thinking":{"type":"enabled","clear_thinking":false},"reasoning_effort":"low"}),
            ),
            (
                "zai",
                ApiStyle::Chat,
                "glm-5",
                "",
                false,
                Some("balanced"),
                None,
                json!({"thinking":{"type":"enabled"}}),
            ),
            (
                "google-gemini",
                ApiStyle::Gemini,
                "gemini-2.5-pro",
                "",
                true,
                Some("off"),
                None,
                json!({"thinkingConfig":{"thinkingBudget":128}}),
            ),
            (
                "google-gemini",
                ApiStyle::CloudCode,
                "gemini-3-pro",
                "low high",
                false,
                Some("deep"),
                None,
                json!({"thinkingConfig":{"thinkingLevel":"HIGH"}}),
            ),
        ];
        for (provider, style, name, rungs, budget_tokens, level, effort, expected) in cases {
            let model = Model {
                name: name.into(),
                reasoning: Some(true),
                effort_options: rungs.split_whitespace().map(str::to_owned).collect(),
                budget_tokens,
                ..Model::default()
            };
            assert_eq!(
                Value::Object(controls(
                    provider,
                    style,
                    &model,
                    level,
                    effort,
                    Some("omitted")
                )),
                expected,
                "{provider} {name} {level:?} {effort:?}"
            );
            assert!(
                controls(
                    provider,
                    style,
                    &Model {
                        reasoning: Some(false),
                        ..model
                    },
                    level,
                    effort,
                    None
                )
                .is_empty()
            );
        }
    }
    #[test]
    fn short_answers_leave_room_for_claude_thinking() {
        use crate::canonical::CanonicalRequest;
        for (model, text_tokens) in [
            ("claude-opus-5-6", 768),
            ("claude-sonnet-5-6", 256),
            ("claude-opus-5.6", 1024),
            ("claude-sonnet-5-5", 256),
            ("claude-opus-5-5", 768),
            ("other", 256),
        ] {
            let mut request = CanonicalRequest {
                model: model.into(),
                max_tokens: Some(text_tokens),
                short_answer: true,
                ..Default::default()
            };
            reserve_thinking(&mut request);
            if model == "other" {
                assert_eq!(request.max_tokens, Some(text_tokens));
                assert_eq!(request.reasoning_effort, None);
            } else {
                assert_eq!(request.max_tokens, Some(4096));
                assert_eq!(request.reasoning_effort.as_deref(), Some("low"));
            }
        }
        let mut ordinary = CanonicalRequest {
            model: "claude-opus-5-6".into(),
            max_tokens: Some(256),
            ..Default::default()
        };
        reserve_thinking(&mut ordinary);
        assert_eq!(ordinary.max_tokens, Some(256));
        assert_eq!(ordinary.reasoning_effort, None);
    }
}
