//! Pure schedule arithmetic. The host supplies the time of each pass.

use serde_json::Value;

const DAY: i64 = 86_400_000;
const MINUTE: i64 = 60_000;
const MONTHS: &[&str] = &[
    "JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC",
];
const WEEKDAYS: &[&str] = &["SUN", "MON", "TUE", "WED", "THU", "FRI", "SAT"];
const FIELDS: [(&str, u8, u8, &[&str]); 5] = [
    ("minute", 0, 59, &[]),
    ("hour", 0, 23, &[]),
    ("day of month", 1, 31, &[]),
    ("month", 1, 12, MONTHS),
    ("day of week", 0, 7, WEEKDAYS),
];

#[derive(Debug, PartialEq, Eq)]
pub struct Cron {
    bits: [u64; 5],
    either_day: bool,
}

fn short_number(s: &str) -> Option<u8> {
    (s.len() <= 2 && s.bytes().all(|b| b.is_ascii_digit()))
        .then(|| s.parse().ok())
        .flatten()
}

impl Cron {
    pub fn parse(source: &str) -> Result<Self, String> {
        let source = source.trim();
        let parts = match source.to_ascii_lowercase().as_str() {
            "@yearly" | "@annually" => "0 0 1 1 *",
            "@monthly" => "0 0 1 * *",
            "@weekly" => "0 0 * * 0",
            "@daily" | "@midnight" => "0 0 * * *",
            "@hourly" => "0 * * * *",
            _ if source.starts_with('@') => {
                return Err(format!("Cron macro is not known: {source}"));
            }
            _ if source.is_empty() => return Err("Cron expression is empty".into()),
            _ => source,
        }
        .split_whitespace()
        .collect::<Vec<_>>();
        if parts.len() != FIELDS.len() {
            return Err("Cron expression needs five fields: minute hour day month weekday".into());
        }
        let mut bits = [0; 5];
        for (i, ((label, min, max, names), part)) in FIELDS.into_iter().zip(&parts).enumerate() {
            let value = |s: &str| {
                let n = names
                    .iter()
                    .position(|name| s.eq_ignore_ascii_case(name))
                    .map(|n| n as u8 + min)
                    .or_else(|| short_number(s))
                    .ok_or_else(|| format!("Cron {label} value is not valid: {s}"))?;
                if !(min..=max).contains(&n) {
                    return Err(format!("Cron {label} value is out of range: {s}"));
                }
                Ok(n)
            };
            for item in part.split(',') {
                let (range, step) = item
                    .split_once('/')
                    .map_or((item, None), |(r, s)| (r, Some(s)));
                if range.is_empty() || step.is_some_and(|s| s.is_empty() || s.contains('/')) {
                    return Err(format!("Cron {label} item is not valid: {item}"));
                }
                let stride = match step {
                    None => 1,
                    Some(s) => short_number(s)
                        .ok_or_else(|| format!("Cron {label} step is not valid: {item}"))?,
                };
                if stride == 0 {
                    return Err(format!("Cron {label} step must be positive: {item}"));
                }
                let (first, last) = if range == "*" {
                    (min, max)
                } else if let Some((a, b)) = range.split_once('-') {
                    if a.is_empty() || b.is_empty() || b.contains('-') {
                        return Err(format!("Cron {label} range is not valid: {item}"));
                    }
                    (value(a)?, value(b)?)
                } else {
                    let n = value(range)?;
                    (n, if step.is_some() { max } else { n })
                };
                if first > last {
                    return Err(format!("Cron {label} range is reversed: {item}"));
                }
                for n in (first..=last).step_by(stride.into()) {
                    if let Some(field) = bits.get_mut(i) {
                        *field |= 1_u64 << if i == 4 { n % 7 } else { n };
                    }
                }
            }
        }
        Ok(Self {
            bits,
            either_day: [2, 4]
                .iter()
                .all(|&i| parts.get(i).is_some_and(|p| !p.starts_with('*'))),
        })
    }

    /// The first fire time strictly after `ms` in `zone`: local times in a gap fire at the end of the gap, and a
    /// repeated local time fires once, at its earlier instant.
    pub fn after(&self, ms: i64, zone: &Zone) -> Option<i64> {
        let matches = |field: usize, n: i64| {
            self.bits
                .get(field)
                .is_some_and(|bits| bits & (1_u64 << n) != 0)
        };
        let local = zone.local(ms)?;
        let first = local.div_euclid(DAY);
        let start = local.rem_euclid(DAY) / MINUTE;
        for day in first..first.checked_add(5 * 366)? {
            let (month, date) = month_date(day);
            let a = matches(2, date);
            let b = matches(4, (day + 4).rem_euclid(7));
            if !matches(3, month) || !if self.either_day { a || b } else { a && b } {
                continue;
            }
            let minute = if day == first { start } else { 0 };
            for hour in minute / 60..24 {
                if !matches(1, hour) {
                    continue;
                }
                for min in (minute - hour * 60).max(0)..60 {
                    if !matches(0, min) {
                        continue;
                    }
                    let wall = day
                        .checked_mul(DAY)?
                        .checked_add((hour * 60 + min) * MINUTE)?;
                    if let Some(at) = zone.instant(wall).filter(|at| *at > ms) {
                        return Some(at);
                    }
                }
            }
        }
        None
    }
}

/// The time zone rules of the host. vis-core carries no time zone database: the
/// native gateway fills these rules from its database, and a host without
/// rules (the browser) accepts only fixed offsets.
#[derive(Clone, Copy, Debug)]
pub struct ZoneRules {
    /// The UTC offset of zone `name` at instant `ms`, in milliseconds, or
    /// `None` when the zone is not known.
    pub offset_ms: fn(name: &str, ms: i64) -> Option<i64>,
    /// The name of the zone of the system.
    pub system: fn() -> Option<String>,
}

static RULES: std::sync::OnceLock<ZoneRules> = std::sync::OnceLock::new();

/// Install the time zone rules of the host once.
pub fn install_zone_rules(rules: ZoneRules) {
    let _ = RULES.set(rules);
}

const DAY_MS: i64 = 86_400_000;

/// The time zone of a cron trigger: a fixed offset, or a named zone of the host rules.
#[derive(Clone, Debug)]
pub enum Zone {
    Fixed(i64),
    Named(ZoneRules, String),
}

impl Zone {
    /// The zone for `name`. As in Vis, a blank name is the zone of the system.
    pub fn parse(name: &str) -> Result<Self, String> {
        let rules = RULES.get().copied();
        if name.trim().is_empty() {
            return Ok(rules
                .and_then(|r| Some(Self::Named(r, (r.system)()?)))
                .unwrap_or(Self::Fixed(0)));
        }
        offset(name).map(Self::Fixed).or_else(|error| {
            let name = name.trim();
            rules
                .filter(|r| (r.offset_ms)(name, 0).is_some())
                .map(|r| Self::Named(r, name.to_owned()))
                .ok_or(error)
        })
    }

    fn offset_at(&self, ms: i64) -> Option<i64> {
        match self {
            Self::Fixed(offset) => Some(*offset),
            Self::Named(rules, name) => (rules.offset_ms)(name, ms),
        }
    }

    /// The local wall time of instant `ms`, in milliseconds from the Unix epoch.
    fn local(&self, ms: i64) -> Option<i64> {
        ms.checked_add(self.offset_at(ms)?)
    }

    /// The instant of local wall time `wall`. A gap gives the instant of its
    /// transition; a repeated time gives its earlier instant.
    fn instant(&self, wall: i64) -> Option<i64> {
        let before = self.offset_at(wall.checked_sub(DAY_MS)?)?;
        let after = self.offset_at(wall.checked_add(DAY_MS)?)?;
        let fits = |offset: i64| {
            let at = wall.checked_sub(offset)?;
            (self.offset_at(at)? == offset).then_some(at)
        };
        // In a repeated time both fit; the offset before the change gives the earlier instant.
        if let Some(at) = fits(before).or_else(|| fits(after)) {
            return Some(at);
        }
        // A gap: find the first instant with the later offset.
        let (mut low, mut high) = (wall.checked_sub(after)?, wall.checked_sub(before)?);
        if low > high {
            return None;
        }
        while low < high {
            let middle = low.checked_add(high.checked_sub(low)? / 2)?;
            if self.offset_at(middle)? == after {
                high = middle;
            } else {
                low = middle.checked_add(1)?;
            }
        }
        Some(low)
    }
}

// Convert Unix days using 400-year Gregorian cycles, with March as month zero.
fn month_date(day: i64) -> (i64, i64) {
    let doe = (day + 719_468).rem_euclid(146_097);
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    ((mp + 2) % 12 + 1, doy - (153 * mp + 2) / 5 + 1)
}

fn offset(name: &str) -> Result<i64, String> {
    let name = name.trim();
    let zone = name
        .strip_prefix("UTC")
        .or_else(|| name.strip_prefix("GMT"))
        .or_else(|| name.strip_prefix("UT"))
        .unwrap_or(name);
    if matches!(zone, "" | "Z" | "Etc/UTC" | "Etc/GMT") {
        return Ok(0);
    }
    let bad = || format!("Time zone is not known: {name}");
    let (sign, raw) = if let Some(s) = zone.strip_prefix('+') {
        (1, s)
    } else if let Some(s) = zone.strip_prefix('-') {
        (-1, s)
    } else {
        return Err(bad());
    };
    let (h, m) = if let Some(p) = raw.split_once(':') {
        p
    } else if raw.len() == 4 && raw.is_ascii() {
        raw.split_at(2)
    } else {
        (raw, "0")
    };
    let (h, m) = (
        short_number(h).ok_or_else(bad)?,
        short_number(m).ok_or_else(bad)?,
    );
    if h > 18 || m > 59 || (h == 18 && m != 0) {
        return Err(bad());
    }
    Ok(sign * (i64::from(h) * 60 + i64::from(m)) * MINUTE)
}

pub fn next_fire(trigger: &Value, anchor: i64, from: i64) -> Result<Option<i64>, String> {
    Ok(match trigger["kind"].as_str().unwrap_or_default() {
        "cron" => Cron::parse(trigger["expression"].as_str().unwrap_or_default())?.after(
            from,
            &Zone::parse(trigger["timezone"].as_str().unwrap_or_default())?,
        ),
        "every" => trigger["seconds"].as_i64().and_then(|secs| {
            let duration = secs.checked_mul(1000).filter(|n| *n > 0)?;
            let steps = from.saturating_sub(anchor).max(0) / duration;
            anchor.checked_add(steps.checked_add(1)?.checked_mul(duration)?)
        }),
        "once" => trigger["at"].as_i64().filter(|at| *at > from),
        _ => None,
    })
}

/// One row's input to a pass. At most one occurrence per trigger is admitted.
#[derive(Debug)]
pub struct DueState<'a> {
    pub triggers: &'a [Value],
    pub anchor: i64,
    pub previous: i64,
    pub previous_once: i64,
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct Due {
    pub ready: Vec<(usize, i64)>,
    pub next: Option<i64>,
}

pub fn next_due(now: i64, state: DueState<'_>) -> Due {
    let mut due = Due::default();
    for (index, trigger) in state.triggers.iter().enumerate() {
        let from = if trigger["kind"] == "once" {
            state.previous_once
        } else {
            state.previous
        };
        let mut next = next_fire(trigger, state.anchor, from).ok().flatten();
        if let Some(at) = next.filter(|at| *at <= now) {
            due.ready.push((index, at));
            next = next_fire(trigger, state.anchor, now).ok().flatten();
        }
        due.next = due.next.into_iter().chain(next).min();
    }
    due
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn leap_day_and_weekday_alias() {
        let c = Cron::parse("0 0 29 FEB *").unwrap();
        assert_eq!(
            c.after(1_640_995_200_000, &Zone::Fixed(0)),
            Some(1_709_164_800_000)
        );
        assert_eq!(Cron::parse("@weekly"), Cron::parse("0 0 * * 7"));
        assert!(
            Cron::parse("*/0 0 * * *")
                .unwrap_err()
                .contains("must be positive")
        );
        assert_eq!(
            Cron::parse("0 0 31 FEB *")
                .unwrap()
                .after(0, &Zone::Fixed(0)),
            None
        );
        assert_eq!(
            Cron::parse("@daily")
                .unwrap()
                .after(0, &Zone::Fixed(60 * MINUTE)),
            Some(23 * 60 * MINUTE)
        );
    }

    fn at(text: &str) -> i64 {
        text.parse::<jiff::Timestamp>().unwrap().as_millisecond()
    }

    fn jiff_offset(name: &str, ms: i64) -> Option<i64> {
        let zone = jiff::tz::TimeZone::get(name).ok()?;
        let at = jiff::Timestamp::from_millisecond(ms).ok()?;
        Some(i64::from(zone.to_offset(at).seconds()) * 1000)
    }

    #[test]
    fn a_stored_warsaw_automation_fires_at_local_time_across_daylight_saving() {
        install_zone_rules(ZoneRules {
            offset_ms: jiff_offset,
            system: || None,
        });
        let warsaw = json!({"kind":"cron","expression":"30 2 * * *","timezone":"Europe/Warsaw"});
        let next = |from: &str| next_fire(&warsaw, 0, at(from)).unwrap();
        // Winter (+01:00) and summer (+02:00) local 02:30.
        assert_eq!(
            next("2026-03-20T00:00:00Z"),
            Some(at("2026-03-20T01:30:00Z"))
        );
        assert_eq!(
            next("2026-06-01T00:00:00Z"),
            Some(at("2026-06-01T00:30:00Z"))
        );
        // 2026-03-29 02:30 does not exist: it fires when the gap ends, 03:00 local.
        assert_eq!(
            next("2026-03-28T12:00:00Z"),
            Some(at("2026-03-29T01:00:00Z"))
        );
        // 2026-10-25 02:30 happens twice: it fires once, at the first one.
        let fold = next("2026-10-24T12:00:00Z").unwrap();
        assert_eq!(fold, at("2026-10-25T00:30:00Z"));
        assert_eq!(
            next_fire(&warsaw, 0, fold).unwrap(),
            Some(at("2026-10-26T01:30:00Z"))
        );
        assert_eq!(
            next_fire(
                &json!({"kind":"cron","expression":"0 0 * * *","timezone":"Mars/Base"}),
                0,
                0
            ),
            Err("Time zone is not known: Mars/Base".into())
        );
    }

    #[test]
    fn every_is_anchor_based_and_never_replays_a_window() {
        for seconds in 1..50 {
            let triggers = [
                json!({"kind":"every","seconds":seconds}),
                json!({"kind":"once","at":11}),
            ];
            let period = seconds * 1000;
            for now in [1, 11, period, period + 3, 4 * period + 42] {
                let pass = next_due(
                    now,
                    DueState {
                        triggers: &triggers,
                        anchor: 1,
                        previous: 0,
                        previous_once: 0,
                    },
                );
                let next = pass.next.unwrap();
                assert!(next > now);
                if now >= 11 {
                    assert_eq!((next - 1) % period, 0);
                }
                let adjacent = next_due(
                    now,
                    DueState {
                        triggers: &triggers,
                        anchor: 1,
                        previous: now,
                        previous_once: now,
                    },
                );
                assert!(adjacent.ready.is_empty());
                assert_eq!(adjacent.next, pass.next);
            }
        }
    }
}
