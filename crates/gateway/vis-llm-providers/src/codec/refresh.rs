//! A request that keeps the cached prefix of another one alive. It asks for one token.
use super::*;
use crate::reasoning::Thinking;
use vis_contract::foreign::filled;

/// The refresh of one request, before its bytes.
pub struct Refresh<'a> {
    wire: HttpRequest,
    fields: Fields<'a>,
    style: ApiStyle,
    cloud: Option<cloud_code::Call<'a>>,
    stream: bool,
}

impl core::fmt::Debug for Refresh<'_> {
    fn fmt(&self, out: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        out.debug_struct("Refresh").finish_non_exhaustive()
    }
}

/// A block that can have a cache mark.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Marked {
    #[serde(deserialize_with = "maybe")]
    cache_control: Option<Marker>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct MarkedMessage {
    #[serde(deserialize_with = "rows")]
    content: Vec<Marked>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Marker {
    #[serde(rename = "type", deserialize_with = "filled")]
    kind: Option<String>,
    #[serde(deserialize_with = "filled")]
    ttl: Option<String>,
}

impl Marker {
    fn ttl(&self) -> Option<CacheTtl> {
        (self.kind.as_deref() == Some("ephemeral")).then_some(match self.ttl.as_deref() {
            Some("1h") => CacheTtl::OneHour,
            _ => CacheTtl::FiveMinutes,
        })
    }
}

/// The shortest lifetime, so that no saved start expires.
pub(super) fn shortest(ttls: impl Iterator<Item = CacheTtl>) -> Option<CacheTtl> {
    ttls.reduce(|a, b| if a == b { a } else { CacheTtl::FiveMinutes })
}

/// The shortest lifetime of the marks that the user set in the field `name`.
fn given_ttl(name: Name<'_>, value: &Value) -> Option<CacheTtl> {
    let Name::Known(key) = name else {
        return None;
    };
    let blocks: Vec<Marked> = match key {
        Key::CacheControl => return view::<Marker>(value).ttl(),
        Key::System | Key::Tools => rows(value).ok()?,
        Key::Messages => {
            let messages: Vec<MarkedMessage> = rows(value).ok()?;
            messages.into_iter().flat_map(|m| m.content).collect()
        }
        _ => return None,
    };
    let marks = blocks
        .iter()
        .filter_map(|block| block.cache_control.as_ref());
    shortest(marks.filter_map(Marker::ttl))
}

/// Whether the options ask for a thinking budget. A budget must be less than the output
/// limit, and a refresh has a limit of one token.
pub fn has_budget(options: &Map<String, Value>) -> bool {
    Key::Thinking.of(options).is_some_and(is_budget)
}

fn is_budget(thinking: &Value) -> bool {
    #[derive(Default, Deserialize)]
    #[serde(default)]
    struct Budget<'a> {
        #[serde(rename = "type", borrow, deserialize_with = "text")]
        kind: Cow<'a, str>,
        budget_tokens: Option<serde::de::IgnoredAny>,
    }
    let thinking: Budget<'_> = view(thinking);
    thinking.kind == "enabled" && thinking.budget_tokens.is_some()
}

impl<'a> Refresh<'a> {
    /// `None` for an API without cache marks, and for Cloud Code without a project.
    pub fn of(
        request: &'a CanonicalRequest,
        facts: &'a ProviderFacts,
        style: ApiStyle,
        project: Option<&'a str>,
        uuid: &'a str,
    ) -> Option<Self> {
        let (wire, fields) = match style {
            ApiStyle::Messages => messages::request_parts(request, facts),
            ApiStyle::Chat => chat::request_parts(request, facts),
            ApiStyle::Gemini => gemini::request_parts(request, facts),
            ApiStyle::CloudCode => (
                cloud_code::inference(facts),
                gemini::request_body(request, facts, true),
            ),
            ApiStyle::Responses => return None,
        };
        let cloud = if style == ApiStyle::CloudCode {
            let model = &request.model;
            let project = project?;
            Some(cloud_code::Call {
                project,
                model,
                uuid,
            })
        } else {
            None
        };
        let has_stream = matches!(style, ApiStyle::Messages | ApiStyle::Chat);
        Some(Self {
            wire,
            fields,
            style,
            cloud,
            stream: has_stream && requires_stream(facts),
        })
    }

    /// The shortest lifetime of the marks. `None` without a mark.
    pub fn ttl(&self) -> Option<CacheTtl> {
        shortest(self.fields.iter().filter_map(|(name, field)| match field {
            Field::Messages(messages) => messages.ttl(),
            Field::Blocks(system) => system.ttl(),
            Field::Given(value) => given_ttl(name, value),
            _ => None,
        }))
    }

    pub fn has_budget(&self) -> bool {
        match self.fields.get(Key::Thinking) {
            Some(Field::Thinking(Thinking::Enabled { budget_tokens, .. })) => {
                budget_tokens.is_some()
            }
            Some(Field::Given(thinking)) => is_budget(thinking),
            _ => false,
        }
    }

    pub fn into_request(self, facts: &ProviderFacts) -> HttpRequest {
        let Self {
            mut wire,
            mut fields,
            style,
            cloud,
            stream,
        } = self;
        for key in [Key::Thread, Key::Fallbacks] {
            fields.remove(key);
        }
        if !stream {
            fields.remove(Key::Stream);
            fields.remove(Key::StreamOptions);
            wire.headers.remove(Header::Accept);
        }
        if matches!(style, ApiStyle::Gemini | ApiStyle::CloudCode) {
            fields.set_in(Key::GenerationConfig, Key::GeminiMaxOutputTokens, 1);
        } else {
            let has_new_limit =
                facts.completion_token_limit || fields.has(Key::MaxCompletionTokens);
            fields.remove(Key::MaxTokens);
            fields.remove(Key::MaxCompletionTokens);
            let limit = if style == ApiStyle::Chat && has_new_limit {
                Key::MaxCompletionTokens
            } else {
                Key::MaxTokens
            };
            fields.set(limit, 1);
        }
        if style == ApiStyle::Gemini
            && let Some(base) = wire.url.strip_suffix(":streamGenerateContent?alt=sse")
        {
            wire.url = format!("{base}:generateContent");
        }
        wire.body = match cloud {
            Some(call) => call.envelope(fields),
            None => json_bytes(&fields),
        };
        wire
    }
}
