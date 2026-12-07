use std::collections::HashSet;

/// Parse UUID text; normalize case and zero-pad short groups. The parser
/// accepts short hexadecimal groups as well as the usual 36-byte form.
pub fn session_id(text: &str) -> Option<String> {
    if text.len() > 36 {
        return None;
    }
    let mut groups = text.split('-');
    let a = hex(groups.next()?)? as u32;
    let b = hex(groups.next()?)? as u16;
    let c = hex(groups.next()?)? as u16;
    let d = hex(groups.next()?)? as u16;
    let e = hex(groups.next()?)? & 0x0000_ffff_ffff_ffff;
    if groups.next().is_some() {
        return None;
    }
    Some(format!("{a:08x}-{b:04x}-{c:04x}-{d:04x}-{e:012x}"))
}

fn hex(text: &str) -> Option<u64> {
    u64::from_str_radix(text, 16)
        .ok()
        .filter(|n| *n <= i64::MAX as u64)
}

pub fn session_cursors(sids: Option<&str>, last_event_id: Option<&str>) -> Vec<(String, i64)> {
    let mut seen = HashSet::new();
    let mut result: Vec<_> = sids
        .into_iter()
        .flat_map(|s| s.split(','))
        .filter_map(|token| {
            let (sid, cursor) = token.trim().split_once(':').unwrap_or((token, ""));
            let sid = session_id(sid.trim())?;
            let pair = (sid, cursor.trim().parse().unwrap_or(0));
            seen.insert(pair.clone()).then_some(pair)
        })
        .collect();
    if let [(_, cursor)] = result.as_mut_slice()
        && let Some(last) = last_event_id.and_then(|s| s.trim().parse().ok())
    {
        *cursor = last;
    }
    result
}

pub fn since_cursor(last_event_id: Option<&str>, cursor: Option<&str>) -> i64 {
    last_event_id
        .and_then(|s| s.parse().ok())
        .or_else(|| cursor.and_then(|s| s.parse().ok()))
        .unwrap_or(0)
}
