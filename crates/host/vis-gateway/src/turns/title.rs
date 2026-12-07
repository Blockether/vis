//! Automatic session titles, as in Vis `session/titling.clj`.
//!
//! A normal model turn first writes a local title: the first sentence of the
//! request. This title is provisional. When `titling.mode` is `llm` (the
//! default), each successful turn then asks a model for a better title, until
//! one model title is set. A model title is final. A usable title that a
//! person gave is never replaced by a local title.

use super::{NativeTurns, Titler};
use serde_json::{Value, json};
use std::{future::poll_fn, rc::Rc, sync::Arc, time::Duration};
use vis_core::{
    services::Events as _,
    store::{SessionPatch, SettingOwner, Store as _},
};
use vis_engine::driver::{CallRequest, ProviderFrame, Run};
use vis_providers::canonical::{CanonicalRequest, Content, Message, Role, Route};

const MAX_CHARS: usize = 80;
/// The model call has a hard limit, also when the transport does not stop.
const DEADLINE_MS: u64 = 45_000;
const PLACEHOLDERS: [&str; 2] = ["untitled", "untitled session"];
/// Flat-fee plans first, in their Vis `:title-rank` order.
const TITLE_PROVIDERS: [&str; 4] = [
    "zai-coding-plan",
    "alibaba-coding-plan",
    "anthropic-coding-plan",
    "github-copilot",
];
const SYSTEM_PROMPT: &str = "You generate short chat/session titles. 3-7 words, a stable noun phrase. Use the user's latest request and the previous title. If the previous title still fits, keep it unchanged; otherwise update it to reflect the new focus.";
const SCHEMA_PROMPT: &str = "RESPONSE FORMAT — NON-NEGOTIABLE:
• The ENTIRE response body MUST be a JSON object matching the schema below.
• Top-level value MUST be a JSON object {…}, never a JSON string \"…\".
• First non-whitespace character MUST be `{`.
• Markdown fences (```json, ```clojure, ```edn) are OK — the content will be extracted.
• NO prose outside the JSON structure. NO leading apologies.
• Required fields MUST be present and non-null.
• Anything else is REJECTED and you will be asked to retry.

Schema:
{
  // Short session title: 3-7 words, a stable noun phrase, no surrounding quotes or markdown. (required)
  title: string,
}";
const SCHEMA_POINTER: &str = "Reply with one JSON object matching the schema in the system message.
First non-whitespace character MUST be `{`. No prose. No markdown commentary. No explanation.";

/// The `titling:` block of the merged configuration.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(super) struct Settings {
    mode: Option<String>,
    provider: Option<String>,
    model: Option<String>,
}

impl Settings {
    fn of(raw: &Value) -> Self {
        let block = raw.get("titling").filter(|v| v.is_object());
        let word = |key: &str| {
            block
                .and_then(|b| b.get(key))
                .filter(|v| !v.is_null())
                .map(|v| v.as_str().map_or_else(|| v.to_string(), str::to_owned))
                .map(|s| java_trim(&s).to_owned())
                .filter(|s| !s.is_empty())
        };
        Self {
            mode: word("mode").map(|m| m.to_lowercase()),
            provider: word("provider"),
            model: word("model"),
        }
    }
    fn mode(&self) -> &str {
        self.mode.as_deref().unwrap_or("llm")
    }
}

impl NativeTurns {
    async fn titling(&self, sid: &str) -> Settings {
        let Some(gw) = self.gateway() else {
            return Settings::default();
        };
        let config = &gw.services().configuration;
        let mut paths = config.paths.clone();
        paths.root = match self.0.store.session_get(sid.into()).await {
            Ok(Some(facts)) => facts.workspace.map(|w| w.root),
            _ => None,
        };
        let sources = self
            .0
            .store
            .settings_read(SettingOwner::Session(sid.into()))
            .await
            .map(|saved| {
                vis_config::ConfigSources::from_saved(saved.get(vis_config::SESSION_SOURCES))
            })
            .unwrap_or_default();
        // A broken configuration must not cost the session its name.
        vis_config::Config::read(config.files.clone(), paths, sources)
            .await
            .map(|config| Settings::of(&config.raw()))
            .unwrap_or_default()
    }

    async fn title(&self, sid: &str) -> Option<String> {
        self.0
            .store
            .session_get(sid.into())
            .await
            .ok()
            .flatten()
            .and_then(|facts| facts.session.title)
    }

    fn provisional(&self, sid: &str) -> bool {
        self.0.provisional_titles.borrow().contains(sid)
    }

    fn mark_provisional(&self, sid: &str, provisional: bool) {
        let mut titles = self.0.provisional_titles.borrow_mut();
        if provisional {
            titles.insert(sid.to_owned());
        } else {
            titles.remove(sid);
        }
    }

    async fn needs_title(&self, sid: &str) -> bool {
        usable(self.title(sid).await.as_deref()).is_none() || self.provisional(sid)
    }

    async fn set_title(&self, sid: &str, title: String) -> bool {
        match self
            .0
            .store
            .session_patch(sid.into(), SessionPatch::Title(title.clone()))
            .await
        {
            Ok(Some(_)) => {
                self.0.events.renamed(sid, &title).await;
                true
            }
            // A failed write keeps the existing title.
            Ok(None) | Err(_) => false,
        }
    }

    /// One titling pass: the local title when the session has no usable
    /// title, then, for `llm`, the model title that replaces it.
    async fn title_pass(&self, sid: &str, settings: &Settings, source: &str, llm: bool) {
        if usable(self.title(sid).await.as_deref()).is_none()
            && let Some(local) = local_title(settings, source)
            && self.set_title(sid, local).await
        {
            self.mark_provisional(sid, true);
        }
        if llm
            && let Some(titler) = self.0.factories.titler()
            && let Some(title) = model_title(&titler, settings, sid, source).await
            && self.set_title(sid, title).await
        {
            self.mark_provisional(sid, false);
        }
    }

    /// Title the session at the start of a normal model turn. Local only.
    pub(super) async fn title_at_start(&self, sid: &str, request: &str, model_turn: bool) {
        if !model_turn {
            return;
        }
        let settings = self.titling(sid).await;
        if settings.mode() != "disabled" && self.needs_title(sid).await {
            self.title_pass(sid, &settings, &title_source(request), false)
                .await;
        }
    }

    /// After a successful turn, ask a model for a better title. The turn does
    /// not wait for it.
    pub(super) fn title_after_turn(&self, sid: &str, request: String, succeeded: bool) {
        if !succeeded {
            return;
        }
        let sid = sid.to_owned();
        let this = self.clone();
        self.0.tasks.borrow_mut().spawn_local(async move {
            let settings = this.titling(&sid).await;
            if settings.mode() == "llm" && this.needs_title(&sid).await {
                this.title_pass(&sid, &settings, &title_source(&request), true)
                    .await;
            }
        });
    }
}

/// The model route for the title call, and whether another provider may answer.
fn title_route(titler: &Titler, settings: &Settings) -> (Option<Route>, bool) {
    let cheapest = |provider: &str| {
        let row = titler.fleet.iter().find(|p| p.id == provider)?;
        let cost = |m: &vis_providers::catalog::Model| {
            m.pricing.as_ref().map_or(0.0, |p| {
                let price = |key: &str| p.get(key).and_then(Value::as_f64).unwrap_or_default();
                price("input") + price("output")
            })
        };
        let model = row
            .models
            .iter()
            .filter(|m| m.chat_capable())
            .min_by(|a, b| cost(a).total_cmp(&cost(b)))?;
        Some(Route {
            provider: provider.to_owned(),
            model: model.name.clone(),
        })
    };
    if let Some(provider) = &settings.provider {
        let route = settings.model.as_ref().map_or_else(
            || cheapest(provider),
            |model| {
                Some(Route {
                    provider: provider.clone(),
                    model: model.clone(),
                })
            },
        );
        return (route, false);
    }
    let preferred = TITLE_PROVIDERS.iter().find_map(|id| {
        titler
            .fleet
            .iter()
            .any(|p| p.id == *id && p.available && p.reachable)
            .then(|| cheapest(id))
            .flatten()
    });
    (preferred, true)
}

/// The one model request of a title, as Vis `request-llm-title!` builds it.
fn title_call(titler: &Titler, settings: &Settings, sid: &str, source: &str) -> CallRequest {
    let (route, fallback) = title_route(titler, settings);
    let mut features = serde_json::Map::new();
    features.insert("prefer_providers".into(), json!(TITLE_PROVIDERS));
    features.insert("provider_fallback".into(), json!(fallback));
    let text = |text: &str| Content::Text { text: text.into() }.into();
    CallRequest {
        run: Run {
            session_id: format!("auto-title-{sid}"),
            turn_id: format!("auto-title-{sid}"),
            run_id: format!("auto-title-{sid}"),
        },
        iteration: 0,
        route,
        // One attempt: a busy provider costs the title one refused request.
        attempt: 1,
        request: Arc::new(CanonicalRequest {
            messages: vec![
                Message::new(Role::System, vec![text(SYSTEM_PROMPT), text(SCHEMA_PROMPT)]),
                Message::new(
                    Role::User,
                    vec![
                        text(&format!(
                            "Previous title: <none>\nLatest user request:\n{source}"
                        )),
                        text(SCHEMA_POINTER),
                    ],
                ),
            ],
            stream: true,
            ..CanonicalRequest::default()
        }),
        reasoning_default: json!("off"),
        standing_context: None,
        extra_body: None,
        turn_features: Some(features),
        cache: None,
        history: None,
    }
}

async fn model_title(
    titler: &Titler,
    settings: &Settings,
    sid: &str,
    source: &str,
) -> Option<String> {
    let call = title_call(titler, settings, sid, source);
    let provider = Rc::clone(&titler.provider);
    let reply = async move {
        let mut stream = provider.request(call).await.ok()?;
        loop {
            match poll_fn(|cx| stream.as_mut().poll_frame(cx)).await? {
                ProviderFrame::Reply(reply) => break Some(reply),
                ProviderFrame::Failure(_) | ProviderFrame::Classified(_) => break None,
                ProviderFrame::Event(_) | ProviderFrame::Cache(_) | ProviderFrame::Retry { .. } => {
                }
            }
        }
    };
    // A late or failed call keeps the local title.
    let reply = tokio::time::timeout(Duration::from_millis(DEADLINE_MS), reply)
        .await
        .ok()??;
    let answer: String = reply
        .parts
        .iter()
        .filter_map(|part| match &part.content {
            Content::Text { text } => Some(text.as_str()),
            Content::Image { .. }
            | Content::Audio { .. }
            | Content::Document { .. }
            | Content::Thinking { .. }
            | Content::ToolCall(_)
            | Content::ToolResult { .. } => None,
        })
        .collect();
    sanitize(&json_title(&answer)?)
}

/// The `title` field of the JSON object in a model answer. A fence round the
/// object is allowed.
fn json_title(answer: &str) -> Option<String> {
    let start = answer.find('{')?;
    let end = answer.rfind('}')?;
    let object: Value = serde_json::from_str(answer.get(start..=end)?).ok()?;
    object.get("title")?.as_str().map(str::to_owned)
}

/// `Character.isWhitespace` of Java, as `clojure.string/trim` uses it.
fn java_space(c: char) -> bool {
    vis_core::prompt::whitespace(c)
}

fn java_trim(s: &str) -> &str {
    s.trim_matches(java_space)
}

fn blank(s: &str) -> bool {
    s.chars().all(java_space)
}

/// `\s` of a Java regular expression: ASCII white space only.
fn regex_space(c: char) -> bool {
    matches!(c, ' ' | '\t' | '\n' | '\u{b}' | '\u{c}' | '\r')
}

fn placeholder(s: &str) -> bool {
    let lower = java_trim(s).to_lowercase();
    PLACEHOLDERS.contains(&lower.as_str())
}

fn usable(title: Option<&str>) -> Option<&str> {
    title
        .map(java_trim)
        .filter(|t| !t.is_empty() && !placeholder(t))
}

fn strip_code_fence(s: &str) -> &str {
    let t = java_trim(s);
    let Some(rest) = t.strip_prefix("```") else {
        return t;
    };
    let body = rest
        .find('\n')
        .map_or("", |i| rest.get(i.saturating_add(1)..).unwrap_or(""));
    let tail = body.trim_end_matches(regex_space);
    let body = tail
        .strip_suffix("```")
        .map_or(body, |inner| inner.strip_suffix('\n').unwrap_or(inner));
    java_trim(body)
}

fn strip_title_label(line: &str) -> &str {
    let rest = line.trim_start_matches(regex_space);
    let label = ["new title", "title"].iter().find_map(|label| {
        let head = rest.get(..label.len())?;
        head.eq_ignore_ascii_case(label)
            .then(|| rest.get(label.len()..))
            .flatten()
    });
    let Some(after) = label else {
        return line;
    };
    let after = after.trim_start_matches(regex_space);
    after
        .strip_prefix([':', '-', '–', '—'])
        .map_or(line, |value| value.trim_start_matches(regex_space))
}

fn decoration(c: char) -> bool {
    regex_space(c)
        || matches!(
            c,
            '"' | '\'' | '`' | '*' | '_' | '#' | '>' | '-' | '–' | '—'
        )
}

/// Head-clip to `n` UTF-16 units, as Vis `util/truncate`. A cut never splits
/// a surrogate pair: it then keeps one unit less.
fn truncate(s: &str, n: usize) -> &str {
    let mut units = 0_usize;
    for (index, c) in s.char_indices() {
        units = units.saturating_add(c.len_utf16());
        if units > n {
            return s.get(..index).unwrap_or(s);
        }
    }
    s
}

/// Vis `sanitize-auto-title`: the first real line, without a label, quotes or
/// Markdown marks, at most 80 characters.
pub(super) fn sanitize(s: &str) -> Option<String> {
    let line = strip_code_fence(s)
        .split('\n')
        .map(|line| java_trim(line.strip_suffix('\r').unwrap_or(line)))
        .filter(|line| !blank(line))
        .find(|line| !line.starts_with("```"))
        .unwrap_or("");
    let line = strip_title_label(line)
        .trim_start_matches(decoration)
        .trim_end_matches(|c| decoration(c) || c == '.');
    let clipped = truncate(java_trim(line), MAX_CHARS);
    (!blank(clipped) && !placeholder(clipped)).then(|| clipped.to_owned())
}

/// Replace each UUID in the text with a space.
fn without_uuids(s: &str) -> String {
    const GROUPS: [usize; 5] = [8, 4, 4, 4, 12];
    let word = |c: Option<char>| c.is_some_and(|c| c.is_ascii_alphanumeric() || c == '_');
    let matches_at = |rest: &str| -> Option<usize> {
        let bytes = rest.as_bytes();
        let mut at = 0_usize;
        for (index, len) in GROUPS.iter().enumerate() {
            if index > 0 {
                (bytes.get(at) == Some(&b'-')).then_some(())?;
                at = at.saturating_add(1);
            }
            let end = at.saturating_add(*len);
            bytes
                .get(at..end)?
                .iter()
                .all(u8::is_ascii_hexdigit)
                .then_some(())?;
            at = end;
        }
        (!word(rest.get(at..)?.chars().next())).then_some(at)
    };
    let mut out = String::with_capacity(s.len());
    let mut previous = None;
    let mut index = 0_usize;
    while let Some(rest) = s.get(index..) {
        let Some(c) = rest.chars().next() else {
            break;
        };
        if !word(previous)
            && let Some(len) = matches_at(rest)
        {
            out.push(' ');
            index = index.saturating_add(len);
            previous = rest.get(..len).and_then(|m| m.chars().last());
            continue;
        }
        out.push(c);
        previous = Some(c);
        index = index.saturating_add(c.len_utf8());
    }
    out
}

/// Vis `fallback-auto-title`: the first seven words.
fn first_words(request: &str) -> Option<String> {
    let text = without_uuids(request);
    let mut words = Vec::new();
    let mut current: Option<String> = None;
    for c in text.chars() {
        let starts = c.is_alphanumeric();
        match &mut current {
            Some(word) if starts || c == '\'' || c == '-' => word.push(c),
            Some(_) => words.extend(current.take()),
            None if starts => current = Some(c.to_string()),
            None => {}
        }
        if words.len() >= 7 {
            break;
        }
    }
    words.extend(current);
    words.truncate(7);
    sanitize(&words.join(" "))
}

fn line_break(c: char) -> bool {
    matches!(
        c,
        '\n' | '\u{b}' | '\u{c}' | '\r' | '\u{85}' | '\u{2028}' | '\u{2029}'
    )
}

/// Vis `first-sentence-title`: the text up to the first sentence end or line break.
fn first_sentence(request: &str) -> Option<String> {
    let text = without_uuids(request);
    let text = java_trim(&text);
    let mut previous = None;
    let mut end = text.len();
    for (index, c) in text.char_indices() {
        if line_break(c) || (regex_space(c) && matches!(previous, Some('.' | '!' | '?'))) {
            end = index;
            break;
        }
        previous = Some(c);
    }
    sanitize(text.get(..end).unwrap_or(text))
}

fn local_title(settings: &Settings, source: &str) -> Option<String> {
    if settings.mode() == "first_words" {
        first_words(source).or_else(|| first_sentence(source))
    } else {
        first_sentence(source).or_else(|| first_words(source))
    }
}

fn line_start(text: &str, index: usize) -> bool {
    index == 0
        || text
            .get(..index)
            .and_then(|head| head.chars().last())
            .is_some_and(line_break)
}

/// The end of a `vis-*` display fence that opens at `start`, if it closes.
fn fence_end(text: &str, start: usize) -> Option<usize> {
    let rest = text.get(start..)?;
    let indent = rest
        .len()
        .saturating_sub(rest.trim_start_matches([' ', '\t']).len());
    let opener = rest.get(indent..)?;
    let ticks = opener
        .len()
        .saturating_sub(opener.trim_start_matches('`').len());
    if ticks < 3 {
        return None;
    }
    let info = opener.get(ticks..)?.strip_prefix("vis-")?;
    let name = info.len().saturating_sub(
        info.trim_start_matches(|c: char| c.is_ascii_lowercase() || c == '-')
            .len(),
    );
    if name == 0 {
        return None;
    }
    let newline = opener.find('\n')?;
    let fence = opener.get(..ticks)?;
    let body = start
        .saturating_add(indent)
        .saturating_add(newline)
        .saturating_add(1);
    let mut at = body;
    loop {
        if let Some(end) = closing_fence(text, at, fence) {
            return Some(end);
        }
        let c = text.get(at..)?.chars().next()?;
        at = at.saturating_add(c.len_utf8());
    }
}

/// The end of a closing `fence` line that starts at `at`.
fn closing_fence(text: &str, at: usize, fence: &str) -> Option<usize> {
    if !line_start(text, at) {
        return None;
    }
    let after = text
        .get(at..)?
        .trim_start_matches([' ', '\t'])
        .strip_prefix(fence)?
        .trim_start_matches([' ', '\t']);
    after
        .chars()
        .next()
        .is_none_or(line_break)
        .then(|| text.len().saturating_sub(after.len()))
}

fn strip_attachment_fences(request: &str) -> String {
    let mut out = String::with_capacity(request.len());
    let mut index = 0_usize;
    while let Some(rest) = request.get(index..) {
        let Some(c) = rest.chars().next() else {
            break;
        };
        if line_start(request, index)
            && let Some(end) = fence_end(request, index)
        {
            out.push('\n');
            index = end;
            continue;
        }
        out.push(c);
        index = index.saturating_add(c.len_utf8());
    }
    let stripped = java_trim(&out);
    if blank(stripped) {
        request.to_owned()
    } else {
        stripped.to_owned()
    }
}

fn strip_image_references(request: &str) -> String {
    let mut out = String::with_capacity(request.len());
    let mut found = false;
    let mut rest = request;
    while let Some(at) = rest.find("[IMAGE #") {
        let (head, tail) = rest.split_at(at);
        let digits = tail.get(8..).unwrap_or("");
        let count = digits.len().saturating_sub(
            digits
                .trim_start_matches(|c: char| c.is_ascii_digit())
                .len(),
        );
        let valid = count > 0
            && digits.starts_with(|c: char| c != '0')
            && digits.get(count..).is_some_and(|s| s.starts_with(']'));
        out.push_str(head);
        if valid {
            out.push(' ');
            found = true;
            rest = digits.get(count.saturating_add(1)..).unwrap_or("");
        } else {
            out.push('[');
            rest = tail.get(1..).unwrap_or("");
        }
    }
    out.push_str(rest);
    let prose = java_trim(&out);
    if blank(prose) && found {
        "Image attachment".into()
    } else {
        prose.to_owned()
    }
}

fn strip_leading_slash_command(request: &str) -> &str {
    let rest = request.trim_start_matches(regex_space);
    let Some(word) = rest.strip_prefix('/') else {
        return request;
    };
    if !word.starts_with(char::is_alphabetic) {
        return request;
    }
    let after = word.trim_start_matches(|c: char| c.is_alphanumeric() || c == '_' || c == '-');
    if after.chars().next().is_some_and(|c| !regex_space(c)) {
        return request;
    }
    let tail = java_trim(after);
    if blank(tail) { request } else { tail }
}

/// Vis `title-source`: the person's prose without a leading slash command,
/// `vis-*` attachment fences and image tokens.
pub(super) fn title_source(request: &str) -> String {
    let text = strip_image_references(&strip_attachment_fences(request));
    strip_leading_slash_command(&text).to_owned()
}

#[cfg(test)]
mod tests;
