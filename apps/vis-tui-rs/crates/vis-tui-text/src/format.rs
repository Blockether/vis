//! Display labels. Wire IDs stay unchanged.

pub const META_SEPARATOR: &str = "  ·  ";

pub fn humanize_fact_key(s: &str) -> String {
    if s.trim().is_empty() {
        return s.to_owned();
    }
    if let Some(n) = s
        .strip_prefix("turn_")
        .filter(|n| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
    {
        return format!("Turn {n}");
    }
    let mut previous = false;
    let normalized: String = s
        .chars()
        .filter_map(|ch| {
            let separator = matches!(ch, '-' | '_');
            let out = if separator && previous {
                None
            } else if separator {
                Some(' ')
            } else {
                Some(ch)
            };
            previous = separator;
            out
        })
        .collect();
    let mut chars = normalized.chars();
    let head = chars.next().into_iter().flat_map(char::to_uppercase);
    head.chain(chars).collect()
}

/// The local calendar and time come from the caller's clock or time zone.
pub struct LocalDateTime {
    pub day: u32,
    pub month: u32,
    pub year: i32,
    pub hour: u32,
    pub minute: u32,
    pub second: u32,
}

pub fn format_date(date: Option<LocalDateTime>) -> Option<String> {
    let LocalDateTime {
        day,
        month,
        year,
        hour,
        minute,
        second,
    } = date?;
    Some(format!(
        "{day:02}/{month:02}/{year:04}, {hour:02}:{minute:02}:{second:02}"
    ))
}

// Java Formatter rounds decimal halves away from zero. These labels only
// use positive values in its fixed-decimal branch.
fn fixed(n: f64, places: usize) -> String {
    if !n.is_finite() {
        return if n.is_nan() { "NaN" } else { "Infinity" }.into();
    }
    let scale = 10_f64.powi(places as i32);
    let scaled = n * scale;
    if scaled.is_finite() && scaled < (1u64 << 53) as f64 && scaled.fract() == 0.5 {
        format!("{:.*}", places, scaled.round() / scale)
    } else {
        format!("{n:.places$}")
    }
}

pub fn format_bytes(n: i64, sep: &str) -> String {
    let (amount, unit) = if n >= 1 << 30 {
        (n as f64 / (1 << 30) as f64, "GB")
    } else if n >= 1 << 20 {
        (n as f64 / (1 << 20) as f64, "MB")
    } else if n >= 1 << 10 {
        (n as f64 / (1 << 10) as f64, "KB")
    } else {
        return format!("{n}{sep}B");
    };
    let number = fixed(amount, usize::from(amount < 10.0));
    format!("{number}{sep}{unit}")
}

pub fn format_duration(ms: f64) -> Option<String> {
    if !ms.is_finite() || ms < 0.0 {
        return None;
    }
    let ms = ms as u64;
    Some(match ms {
        0 => "<1ms".into(),
        1..1000 => format!("{ms}ms"),
        1000..60000 => format!("{}s", fixed(ms as f64 / 1000.0, 1)),
        _ => format!("{}m {}s", ms / 60000, ms % 60000 / 1000),
    })
}

pub fn format_iterations(n: i64, silent: Option<i64>) -> String {
    let suffix = if n == 1 { "iter" } else { "iters" };
    if let Some(silent) = silent.filter(|&s| s > 0) {
        format!("{n} {suffix} ({silent} silent)")
    } else {
        format!("{n} {suffix}")
    }
}

fn provider(p: &str) -> Option<&str> {
    p.strip_prefix(':')
        .or_else(|| (!p.trim().is_empty()).then_some(p))
}

pub fn display_model_name(m: &str) -> Option<String> {
    (!m.trim().is_empty()).then(|| m.replace('/', "-"))
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Model<'a> {
    pub provider: Option<&'a str>,
    pub model: Option<&'a str>,
}

impl Model<'_> {
    pub fn label(self) -> Option<String> {
        let provider = self.provider.and_then(provider);
        let model = self.model.and_then(display_model_name);
        match (provider, model) {
            (Some(p), Some(m)) => Some(format!("{p}/{m}")),
            (Some(p), None) => Some(p.to_owned()),
            (_, m) => m,
        }
    }
}

pub fn humanize_count(n: i64) -> String {
    let (scale, unit) = match n {
        ..1000 => return n.to_string(),
        1000..1000000 => (100.0, "k"),
        _ => (100000.0, "M"),
    };
    let tenths = (n as f64 / scale).round() as i64;
    if tenths % 10 == 0 {
        format!("{}{unit}", tenths / 10)
    } else {
        format!("{}.{}{unit}", tenths / 10, tenths % 10)
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Tokens {
    pub input: i64,
    pub output: i64,
    pub cached: i64,
}

pub fn meta_tokens(t: Tokens) -> Option<String> {
    if t.input <= 0 && t.output <= 0 {
        return None;
    }
    let mut text = format!("{}→{}", humanize_count(t.input), humanize_count(t.output));
    if t.cached > 0 {
        text.push_str(&format!(" (cached {})", humanize_count(t.cached)));
    }
    Some(text)
}

pub fn meta_cost(n: f64) -> Option<String> {
    (n > 0.0).then(|| {
        format!(
            "~${}",
            fixed(
                n,
                if n >= 1.0 {
                    2
                } else if n >= 0.0001 {
                    4
                } else {
                    6
                }
            )
        )
    })
}

pub fn meta_throughput(n: f64) -> Option<String> {
    (n > 0.0).then(|| format!("{} tok/s", fixed(n, 1)))
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum EventKind {
    Retry,
    ProviderFallback,
    ModelFallback,
    FormatFallback,
    Other,
}

const fn fallback(kind: EventKind) -> bool {
    matches!(
        kind,
        EventKind::ProviderFallback | EventKind::ModelFallback | EventKind::FormatFallback
    )
}

pub struct RoutingEvent<'a> {
    pub kind: EventKind,
    pub session_pick: bool,
    pub destination: Model<'a>,
    pub status: Option<&'a str>,
    pub reason: Option<&'a str>,
    pub error: Option<&'a str>,
}

pub fn meta_fallback_note(
    selected: Model<'_>,
    fell_back: bool,
    events: &[RoutingEvent<'_>],
) -> Option<String> {
    let retries = events.iter().filter(|e| e.kind == EventKind::Retry).count();
    if !fell_back && retries == 0 {
        return None;
    }
    let from = selected.label().unwrap_or_else(|| "previous model".into());
    let picked = events
        .iter()
        .find(|e| e.session_pick)
        .and_then(|e| e.destination.label());
    let event = events
        .iter()
        .find(|e| !e.session_pick && fallback(e.kind))
        .or_else(|| events.iter().rfind(|e| e.kind == EventKind::Retry));
    let cache_lost = events.iter().any(|e| {
        matches!(
            e.kind,
            EventKind::ProviderFallback | EventKind::ModelFallback
        )
    });
    let reason = event.and_then(|e| {
        e.status
            .or_else(|| {
                e.reason
                    .map(|r| r.rsplit('/').next().unwrap_or(r).trim_start_matches(':'))
            })
            .or(e.error)
    });
    let tail: Vec<_> = [
        reason.map(str::to_owned),
        (retries > 0).then(|| format!("retried {retries}x")),
        cache_lost.then(|| "prompt cache lost".into()),
        picked.map(|m| format!("session now on {m}")),
    ]
    .into_iter()
    .flatten()
    .filter(|s| !s.trim().is_empty())
    .collect();
    if tail.is_empty() {
        Some(format!("↳ from {from}"))
    } else {
        Some(format!("↳ from {from} — {}", tail.join(", ")))
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub enum ModelOverride<'a> {
    #[default]
    Auto,
    Hide,
    Use(&'a str),
}

#[derive(Default)]
pub struct Meta<'a> {
    pub actual: Model<'a>,
    pub declared: Model<'a>,
    pub billed: Model<'a>,
    pub selected: Model<'a>,
    pub fell_back: bool,
    pub trace: &'a [RoutingEvent<'a>],
    pub tokens: Tokens,
    pub tokens_per_second: f64,
    pub cost: f64,
    pub duration_ms: Option<f64>,
}

pub fn meta_summary_line(
    result: &Meta<'_>,
    model: ModelOverride<'_>,
    prefix: &[&str],
    suffix: &[&str],
) -> Option<String> {
    let model = match model {
        ModelOverride::Hide => None,
        ModelOverride::Use(m) => Some(m.to_owned()),
        ModelOverride::Auto => result.actual.label().or_else(|| {
            let m = result.declared.model.or(result.billed.model)?;
            display_model_name(m)?;
            Model {
                model: Some(m),
                provider: result
                    .declared
                    .provider
                    .filter(|p| provider(p).is_some())
                    .or(result.billed.provider),
            }
            .label()
        }),
    };
    let metrics = [
        model,
        meta_tokens(result.tokens),
        meta_throughput(result.tokens_per_second),
        meta_cost(result.cost),
        result.duration_ms.and_then(format_duration),
    ];
    let parts: Vec<_> = prefix
        .iter()
        .copied()
        .chain(metrics.iter().filter_map(Option::as_deref))
        .chain(suffix.iter().copied())
        .collect();
    (!parts.is_empty()).then(|| parts.join(META_SEPARATOR))
}

pub fn format_meta_line(
    result: &Meta<'_>,
    model: ModelOverride<'_>,
    prefix: &[&str],
    suffix: &[&str],
) -> String {
    [
        meta_summary_line(result, model, prefix, suffix),
        meta_fallback_note(result.selected, result.fell_back, result.trace),
    ]
    .into_iter()
    .flatten()
    .collect::<Vec<_>>()
    .join(META_SEPARATOR)
}
