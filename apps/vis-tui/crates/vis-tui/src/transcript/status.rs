//! Live ticker text. The trace body does not depend on the clock.

use serde_json::Value;
use vis_tui_text::truncate_columns;

use crate::state::{Turn, iteration::ProgressPhase};

use super::model::{duration, nonblank, text};

const SPINNER: [char; 10] = ['⠋', '⠙', '⠹', '⠸', '⠼', '⠴', '⠦', '⠧', '⠇', '⠏'];

#[derive(Clone, Debug, Eq, PartialEq)]
struct Marker {
    phase: ProgressPhase,
    data: Value,
    received_ms: u64,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub(super) struct LiveProgress {
    pub started_ms: Option<u64>,
    marker: Option<Marker>,
    pub agent: String,
    pub steps: usize,
    pub cancelling: bool,
    pub retry: Option<Value>,
    pub fallback: String,
}

impl LiveProgress {
    pub(super) fn turn(turn: &Turn, agent: &str, cancelling: bool) -> Self {
        let last = turn.trace.last();
        let fallback = if let Some(cmd) = turn.request.strip_prefix("!&") {
            format!("starting: {}", short_line(cmd, "…"))
        } else if let Some(cmd) = turn.request.strip_prefix('!') {
            format!("running: {}", short_line(cmd, "…"))
        } else if turn.request.starts_with('/') && turn.is_command() {
            format!("running: {}", short_line(&turn.request, "command"))
        } else if last
            .and_then(|entry| entry.thinking.as_deref())
            .and_then(nonblank)
            .is_some()
        {
            "thinking".into()
        } else if last.is_some_and(|entry| !entry.forms.is_empty()) {
            "running code".into()
        } else {
            String::new()
        };
        Self {
            started_ms: turn.started_ms,
            marker: last
                .and_then(|entry| entry.progress.as_ref())
                .map(|p| Marker {
                    phase: p.phase,
                    data: p.data.clone(),
                    received_ms: p.received_ms,
                }),
            agent: agent.into(),
            steps: last.map_or(0, |entry| entry.position.saturating_add(1)),
            cancelling,
            retry: last.and_then(|entry| entry.error.clone()),
            fallback,
        }
    }

    fn phase(&self) -> String {
        let prefix = format!("{} is", nonblank(&self.agent).unwrap_or("Vis"));
        if self.cancelling {
            return format!("{prefix} cancelling");
        }
        if self.retry.is_some() {
            return format!("{prefix} retrying");
        }
        let it = self.steps;
        let Some(marker) = &self.marker else {
            if it == 0 {
                let phrase = nonblank(&self.fallback).unwrap_or("calling the provider");
                return format!("{prefix} {phrase}");
            }
            let phrase = nonblank(&self.fallback).unwrap_or("working");
            return format!("{prefix} {phrase} (iter {it})");
        };
        let data = &marker.data;
        let model = nonblank(text(data, "model")).unwrap_or("the provider");
        match marker.phase {
            ProgressPhase::ExtensionReadiness => {
                let wait = &data["extension_wait"];
                if text(wait, "stage") == "preparing" {
                    nonblank(text(wait, "package")).map_or_else(
                        || "Preparing extensions".into(),
                        |package| format!("Preparing extensions {package}"),
                    )
                } else {
                    "Waiting for extensions".into()
                }
            }
            ProgressPhase::AttachmentTranscription => {
                let t = &data["transcription"];
                let mut phrase = format!("{prefix} transcribing");
                if let Some(total) = t["recordings"].as_u64().filter(|n| *n > 1) {
                    phrase.push_str(&format!(
                        " recording {} of {total}",
                        t["recording"].as_u64().unwrap_or(1)
                    ));
                } else {
                    phrase.push_str(" the recording");
                }
                if let Some(n) = t["percent"].as_u64() {
                    phrase.push_str(&format!(" · {n}%"));
                }
                phrase
            }
            ProgressPhase::ProviderCall => match text(data, "reason") {
                "tool-result" => format!("{prefix} continuing after tool results (iter {it})"),
                "user-submit" => format!("{prefix} calling {model} (user submit, iter {it})"),
                _ => format!("{prefix} calling {model} (iter {it})"),
            },
            ProgressPhase::ProviderWait => format!("{prefix} waiting for {model} (iter {it})"),
            ProgressPhase::RunningBlock => {
                let language = text(data, "display_language");
                let sep = if language.is_empty() { "" } else { " " };
                format!("{prefix} running {language}{sep}code (iter {it})")
            }
            ProgressPhase::ResponseParse => {
                format!("{prefix} parsing the model response (iter {it})")
            }
            ProgressPhase::BashRun | ProgressPhase::BashBackground => {
                let phase = if marker.phase == ProgressPhase::BashRun {
                    "running"
                } else {
                    "starting"
                };
                format!("{prefix} {phase}: {}", short_line(text(data, "cmd"), "…"))
            }
            ProgressPhase::Tool => {
                if let Some(phrase) = nonblank(text(data, "phrase")) {
                    format!("{prefix} {phrase} (iter {it})")
                } else {
                    let op = nonblank(text(data, "op")).unwrap_or("tool");
                    let label = short_line(text(data, "label"), "");
                    let sep = if label.is_empty() { "" } else { " " };
                    format!("{prefix} running: {op}{sep}{label} (iter {it})")
                }
            }
        }
    }

    fn wait_suffix(&self, now: u64) -> String {
        let Some(marker) = &self.marker else {
            return String::new();
        };
        let data = &marker.data;
        let passed = now.saturating_sub(marker.received_ms);
        let mut parts = Vec::new();
        match marker.phase {
            ProgressPhase::ProviderWait => {
                let subject = if data["awaiting_output"] == true {
                    "no response"
                } else {
                    "no new output"
                };
                let silent = data["silent_ms"].as_u64().unwrap_or_default();
                parts.push(format!(
                    "{subject} for {}",
                    wait_clock(silent.saturating_add(passed))
                ));
                if let Some(connection) = data["connection"].as_str() {
                    parts.push(format!("connection {connection}"));
                }
                if let Some(deadline) = data["deadline_in_ms"].as_u64() {
                    let verb = if data["deadline_action"] == "retry" {
                        "retry"
                    } else {
                        "timeout"
                    };
                    parts.push(format!(
                        "{verb} in {}",
                        wait_clock(deadline.saturating_sub(passed))
                    ));
                }
            }
            ProgressPhase::RunningBlock if data["busy_ms"].is_u64() => {
                let busy = data["busy_ms"].as_u64().unwrap_or_default();
                parts.push(format!(
                    "no tool call for {}",
                    wait_clock(busy.saturating_add(passed))
                ));
                if let Some(pct) = data["cpu_percent"].as_f64() {
                    let language = nonblank(text(data, "display_language")).unwrap_or("Runtime");
                    let pct = pct.round() as u64;
                    parts.push(if pct == 0 {
                        format!("{language} is waiting")
                    } else {
                        format!("{language} CPU {pct}%")
                    });
                }
                if let Some(deadline) = data["deadline_in_ms"].as_u64() {
                    parts.push(format!(
                        "stops in {}",
                        wait_clock(deadline.saturating_sub(passed))
                    ));
                }
            }
            _ => (),
        }
        if parts.is_empty() {
            String::new()
        } else {
            format!("  — {}", parts.join(" · "))
        }
    }

    fn retry_suffix(&self) -> String {
        let Some(error) = &self.retry else {
            return String::new();
        };
        let mut parts = Vec::new();
        if let Some(t) = nonblank(text(error, "type")) {
            parts.push(
                t.rsplit('/')
                    .next()
                    .unwrap_or(t)
                    .trim_start_matches(':')
                    .replace('-', " "),
            );
        }
        if let (Some(a), Some(max)) = (error["attempt"].as_u64(), error["max_retries"].as_u64()) {
            parts.push(format!("retry {a}/{max}"));
        }
        if let Some(delay) = error["delay_ms"].as_u64().filter(|delay| *delay > 0) {
            parts.push(format!("next in {}", duration(delay)));
        }
        if parts.is_empty() {
            String::new()
        } else {
            format!("  — {}", parts.join(" · "))
        }
    }

    pub(super) fn runs(&self, now: u64, cols: usize) -> [(String, &'static str); 3] {
        let started = self
            .marker
            .as_ref()
            .and_then(|m| m.data["extension_wait"]["started_at"].as_u64())
            .filter(|_| !self.cancelling)
            .or(self.started_ms);
        let elapsed = match started.map(|ms| now.saturating_sub(ms)) {
            Some(0) => "<1ms".into(),
            Some(ms) => duration(ms),
            None => "0ms".into(),
        };
        let frame = SPINNER[((now / 100) % SPINNER.len() as u64) as usize];
        let mut available = cols;
        let mut take = |s: String| {
            let clipped = truncate_columns(&s, available).into_owned();
            available -= vis_tui_text::width(&clipped);
            clipped
        };
        [
            (
                take(format!("{frame}  {}...  {elapsed}", self.phase())),
                "ai-bubble-fg",
            ),
            (take(self.retry_suffix()), "footer-error-fg"),
            (take(self.wait_suffix(now)), "ai-bubble-fg"),
        ]
    }
}

fn short_line(value: &str, default: &str) -> String {
    let label = nonblank(value.lines().next().unwrap_or_default())
        .unwrap_or(default)
        .trim();
    if label.chars().count() > 64 {
        format!("{}…", label.chars().take(61).collect::<String>())
    } else {
        label.into()
    }
}

fn wait_clock(ms: u64) -> String {
    let s = ms / 1_000;
    if s < 60 {
        format!("{s}s")
    } else {
        format!("{}m {}s", s / 60, s % 60)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::state::{TurnStatus, iteration::IterationEntry};

    #[test]
    fn a_running_snapshot_names_the_iteration_instead_of_counting_rows() {
        let mut turn = Turn::from_wire(&serde_json::json!({"turn_id":"t"}), TurnStatus::Running);
        turn.trace.push(IterationEntry {
            position: 2,
            progress: Some(crate::state::iteration::Progress {
                phase: ProgressPhase::RunningBlock,
                data: Value::Null,
                received_ms: 0,
            }),
            ..IterationEntry::default()
        });
        assert_eq!(
            LiveProgress::turn(&turn, "Vis", false).phase(),
            "Vis is running code (iter 3)"
        );
    }
}
