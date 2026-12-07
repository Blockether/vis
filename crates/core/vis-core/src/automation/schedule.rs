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

    pub fn after(&self, ms: i64, offset: i64) -> Option<i64> {
        let matches = |field: usize, n: i64| {
            self.bits
                .get(field)
                .is_some_and(|bits| bits & (1_u64 << n) != 0)
        };
        let local = ms.checked_add(offset)?;
        let first = local.div_euclid(DAY);
        let start = local.rem_euclid(DAY) / MINUTE;
        for day in first..first + 5 * 366 {
            let (month, date) = month_date(day);
            let a = matches(2, date);
            let b = matches(4, (day + 4).rem_euclid(7));
            if !matches(3, month) || !if self.either_day { a || b } else { a && b } {
                continue;
            }
            let minute = if day == first { start + 1 } else { 0 };
            for hour in minute / 60..24 {
                if !matches(1, hour) {
                    continue;
                }
                for min in (minute - hour * 60).max(0)..60 {
                    if matches(0, min) {
                        return day
                            .checked_mul(DAY)?
                            .checked_add((hour * 60 + min) * MINUTE)?
                            .checked_sub(offset);
                    }
                }
            }
        }
        None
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
            offset(trigger["timezone"].as_str().unwrap_or_default())?,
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
        assert_eq!(c.after(1_640_995_200_000, 0), Some(1_709_164_800_000));
        assert_eq!(Cron::parse("@weekly"), Cron::parse("0 0 * * 7"));
        assert!(
            Cron::parse("*/0 0 * * *")
                .unwrap_err()
                .contains("must be positive")
        );
        assert_eq!(Cron::parse("0 0 31 FEB *").unwrap().after(0, 0), None);
        assert_eq!(
            Cron::parse("@daily").unwrap().after(0, 60 * MINUTE),
            Some(23 * 60 * MINUTE)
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
