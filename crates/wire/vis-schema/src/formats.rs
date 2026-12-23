use crate::idn::hostname;
use crate::{regex, uri};
use std::net::{Ipv4Addr, Ipv6Addr};

pub(crate) fn valid(format: &str, text: &str) -> bool {
    match format {
        "date" => date(text.as_bytes()),
        "time" => time(text.as_bytes()),
        "date-time" => {
            text.len() > 11
                && text.as_bytes()[10].eq_ignore_ascii_case(&b't')
                && date(&text.as_bytes()[..10])
                && time(&text.as_bytes()[11..])
        }
        "duration" => duration(text),
        "uuid" => {
            text.len() == 36
                && text.bytes().enumerate().all(|(i, b)| {
                    if [8, 13, 18, 23].contains(&i) {
                        b == b'-'
                    } else {
                        b.is_ascii_hexdigit()
                    }
                })
        }
        "ipv4" => text.parse::<Ipv4Addr>().is_ok(),
        "ipv6" => text.parse::<Ipv6Addr>().is_ok(),
        "uri" | "uri-reference" | "iri" | "iri-reference" => identifier(
            text,
            format.starts_with("iri"),
            format.ends_with("reference"),
        ),
        "uri-template" => template(text),
        "json-pointer" => pointer(text),
        "relative-json-pointer" => relative_pointer(text),
        "hostname" => text.is_ascii() && hostname(text, false),
        "idn-hostname" => hostname(text, true),
        "email" => email(text, false),
        "idn-email" => email(text, true),
        "regex" => regex::valid_format(text),
        _ => true,
    }
}

fn digits(b: &[u8]) -> bool {
    !b.is_empty() && b.iter().all(u8::is_ascii_digit)
}
fn small(b: &[u8]) -> u16 {
    b.iter().fold(0, |n, b| n * 10 + u16::from(b - b'0'))
}

fn date(text: &[u8]) -> bool {
    if text.len() != 10
        || text[4] != b'-'
        || text[7] != b'-'
        || ![&text[..4], &text[5..7], &text[8..]]
            .into_iter()
            .all(digits)
    {
        return false;
    }
    let (year, month, day) = (small(&text[..4]), small(&text[5..7]), small(&text[8..]));
    let leap = year.is_multiple_of(4) && (!year.is_multiple_of(100) || year.is_multiple_of(400));
    let max = match month {
        2 => 28 + u16::from(leap),
        4 | 6 | 9 | 11 => 30,
        1..=12 => 31,
        _ => 0,
    };
    day > 0 && day <= max
}

fn hour_min(text: &[u8]) -> Option<i32> {
    if text.len() != 5 || text[2] != b':' || !digits(&text[..2]) || !digits(&text[3..]) {
        return None;
    }
    let (hour, min) = (small(&text[..2]), small(&text[3..]));
    (hour <= 23 && min <= 59).then_some(i32::from(hour * 60 + min))
}

fn time(text: &[u8]) -> bool {
    if text.len() < 9 || text[5] != b':' || !digits(&text[6..8]) {
        return false;
    }
    let Some(minutes) = hour_min(&text[..5]) else {
        return false;
    };
    let mut zone = &text[8..];
    if let Some(fraction) = zone.strip_prefix(b".") {
        let len = fraction.iter().take_while(|c| c.is_ascii_digit()).count();
        if len == 0 {
            return false;
        }
        zone = &fraction[len..];
    }
    let offset = match zone {
        [b'Z' | b'z'] => 0,
        [sign @ (b'+' | b'-'), rest @ ..] => {
            let Some(mins) = hour_min(rest) else {
                return false;
            };
            if *sign == b'-' { -mins } else { mins }
        }
        _ => return false,
    };
    let seconds = small(&text[6..8]);
    seconds < 60 || seconds == 60 && (minutes - offset).rem_euclid(1440) == 1439
}

fn units(mut s: &str, order: &[u8]) -> bool {
    let mut next = None;
    while !s.is_empty() {
        let n = s.bytes().take_while(u8::is_ascii_digit).count();
        let Some(unit) = s.as_bytes().get(n) else {
            return false;
        };
        let Some(i) = order.iter().position(|u| u == unit) else {
            return false;
        };
        if n == 0 || next.is_some_and(|p| p != i) {
            return false;
        }
        next = Some(i + 1);
        s = s.get(n + 1..).unwrap_or_default();
    }
    next.is_some()
}

fn duration(s: &str) -> bool {
    let Some(s) = s.strip_prefix('P') else {
        return false;
    };
    if let Some((date, time)) = s.split_once('T') {
        (date.is_empty() || units(date, b"YMD")) && units(time, b"HMS")
    } else if let Some(week) = s.strip_suffix('W') {
        digits(week.as_bytes())
    } else {
        units(s, b"YMD")
    }
}

fn pointer(s: &str) -> bool {
    (s.is_empty() || s.starts_with('/'))
        && s.match_indices('~')
            .all(|(i, _)| matches!(s.as_bytes().get(i + 1), Some(b'0' | b'1')))
}

fn relative_pointer(s: &str) -> bool {
    let count = s.bytes().take_while(u8::is_ascii_digit).count();
    count > 0
        && (count == 1 || !s.starts_with('0'))
        && s.get(count..)
            .is_some_and(|rest| rest == "#" || pointer(rest))
}

fn ucs(c: char) -> bool {
    let n = c as u32;
    matches!(n, 0xA0..=0xD7FF | 0xF900..=0xFDCF | 0xFDF0..=0xFFEF | 0xE1000..=0xEFFFD)
        || (0x10000..0xE0000).contains(&n) && n & 0xFFFF <= 0xFFFD
}
fn private(c: char) -> bool {
    matches!(c as u32, 0xE000..=0xF8FF | 0xF0000..=0xFFFFD | 0x100000..=0x10FFFD)
}

fn encoded(mut s: &str, allowed: impl Fn(char) -> bool) -> bool {
    while let Some(c) = s.chars().next() {
        let size = if c == '%' {
            if !s
                .as_bytes()
                .get(1..3)
                .is_some_and(|x| x.iter().all(u8::is_ascii_hexdigit))
            {
                return false;
            }
            3
        } else {
            if !allowed(c) {
                return false;
            }
            c.len_utf8()
        };
        s = s.get(size..).unwrap_or_default();
    }
    true
}

fn identifier(input: &str, iri: bool, relative: bool) -> bool {
    let (has_scheme, tail) = uri::scheme(input).map_or((false, input), |(_, tail)| (true, tail));
    if !has_scheme && !relative {
        return false;
    }
    let (tail, fragment) = tail.split_once('#').unwrap_or((tail, ""));
    let (mut path, query) = tail.split_once('?').unwrap_or((tail, ""));
    let unreserved =
        |c: char| c.is_ascii_alphanumeric() || "-._~!$&'()*+,;=".contains(c) || iri && ucs(c);
    if let Some(after) = path.strip_prefix("//") {
        let (auth, remainder) = after.split_once('/').unwrap_or((after, ""));
        path = remainder;
        let (user, host) = auth.split_once('@').unwrap_or(("", auth));
        if !encoded(user, |c| unreserved(c) || c == ':') {
            return false;
        }
        let port = if let Some(host) = host.strip_prefix('[') {
            let Some((literal, suffix)) = host.split_once(']') else {
                return false;
            };
            let valid = literal.parse::<Ipv6Addr>().is_ok()
                || literal.strip_prefix(['v', 'V']).is_some_and(|s| {
                    s.split_once('.').is_some_and(|(version, body)| {
                        !version.is_empty()
                            && version.bytes().all(|c| c.is_ascii_hexdigit())
                            && !body.is_empty()
                            && body
                                .chars()
                                .all(|c| c.is_ascii() && (unreserved(c) || c == ':'))
                    })
                });
            if !valid {
                return false;
            }
            suffix
        } else {
            let (name, port) = host.split_at(host.find(':').unwrap_or(host.len()));
            if !encoded(name, unreserved) {
                return false;
            }
            port
        };
        if !port.is_empty()
            && !port
                .strip_prefix(':')
                .is_some_and(|p| p.bytes().all(|c| c.is_ascii_digit()))
        {
            return false;
        }
    } else if !has_scheme && path.split('/').next().is_some_and(|p| p.contains(':')) {
        return false;
    }
    let pchar = |c| unreserved(c) || ":@/".contains(c);
    encoded(path, pchar)
        && encoded(fragment, |c| pchar(c) || c == '?')
        && encoded(query, |c| pchar(c) || c == '?' || iri && private(c))
}

fn template(mut s: &str) -> bool {
    while let Some((literal, rest)) = s.split_once('{') {
        if !template_literal(literal) {
            return false;
        }
        let Some((expr, rest)) = rest.split_once('}') else {
            return false;
        };
        let expr = expr
            .strip_prefix(|c| "+#./;?&=,!@|".contains(c))
            .unwrap_or(expr);
        for variable in expr.split(',') {
            let name = if let Some((name, n)) = variable.split_once(':') {
                if n.len() > 4 || n.starts_with('0') || !digits(n.as_bytes()) {
                    return false;
                }
                name
            } else {
                variable.strip_suffix('*').unwrap_or(variable)
            };
            if !name.split('.').all(|part| {
                !part.is_empty() && encoded(part, |c| c.is_ascii_alphanumeric() || c == '_')
            }) {
                return false;
            }
        }
        s = rest;
    }
    template_literal(s)
}

fn template_literal(s: &str) -> bool {
    encoded(s, |c| {
        matches!(c, '!' | '#'..='$' | '&'..=';' | '=' | '?'..='[' | ']' | '_' | 'a'..='z' | '~')
            || ucs(c)
            || private(c)
    })
}

fn email(s: &str, idn: bool) -> bool {
    let Some((local, domain)) = s.rsplit_once('@') else {
        return false;
    };
    let local = if let Some(quoted) = local.strip_prefix('"').and_then(|s| s.strip_suffix('"')) {
        let mut chars = quoted.chars();
        std::iter::from_fn(|| {
            chars.next().map(|c| {
                if c == '\\' {
                    chars.next().is_some_and(|c| (' '..='~').contains(&c))
                } else {
                    (' '..='~').contains(&c) && c != '"' || idn && !c.is_ascii()
                }
            })
        })
        .all(|valid| valid)
    } else {
        local.split('.').all(|a| {
            !a.is_empty()
                && a.chars().all(|c| {
                    c.is_ascii_alphanumeric()
                        || "!#$%&'*+-/=?^_`{|}~".contains(c)
                        || idn && !c.is_ascii()
                })
        })
    };
    local
        && (hostname(domain, idn)
            || domain
                .strip_prefix('[')
                .and_then(|s| s.strip_suffix(']'))
                .is_some_and(|s| match s.split_at_checked(5) {
                    Some((tag, address)) if tag.eq_ignore_ascii_case("ipv6:") => {
                        address.parse::<Ipv6Addr>().is_ok()
                    }
                    _ => s.parse::<Ipv4Addr>().is_ok(),
                }))
}
