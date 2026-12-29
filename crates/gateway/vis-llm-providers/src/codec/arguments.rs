//! Read the arguments text of a tool call.
use serde_json::{Map, Value};

/// How much of bad arguments the model gets back.
const SENT_CHARS: usize = 2000;

/// The arguments of a finished call. Control characters and bad escapes inside strings are
/// repaired, as in Pi. `Err` is the text for the model.
pub(super) fn whole(text: &str) -> Result<Value, String> {
    if text.trim().is_empty() {
        return Ok(Map::new().into());
    }
    let error = match serde_json::from_str(text).or_else(|_| serde_json::from_str(&repair(text))) {
        Ok(input @ Value::Object(_)) => return Ok(input),
        Ok(_) => String::new(),
        Err(error) => format!(" ({error})"),
    };
    let sent: String = text.chars().take(SENT_CHARS).collect();
    Err(format!(
        "This call was not run: its arguments are not a JSON object{error}. Send the call again with valid JSON. Received arguments:\n{sent}"
    ))
}

/// Escape control characters inside strings, and double a backslash that starts no escape.
fn repair(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut in_string = false;
    let mut rest = text;
    while let Some(c) = rest.chars().next() {
        let tail = rest.get(c.len_utf8()..).unwrap_or_default();
        rest = tail;
        match c {
            '"' => in_string = !in_string,
            '\\' if in_string => {
                let escape = match tail.as_bytes() {
                    [b'"' | b'\\' | b'/' | b'b' | b'f' | b'n' | b'r' | b't', ..] => 1,
                    [b'u', hex @ ..]
                        if hex
                            .get(..4)
                            .is_some_and(|hex| hex.iter().all(u8::is_ascii_hexdigit)) =>
                    {
                        5
                    }
                    _ => 0,
                };
                if escape == 0 {
                    out.push('\\');
                }
                out.push('\\');
                out.push_str(tail.get(..escape).unwrap_or_default());
                rest = tail.get(escape..).unwrap_or_default();
                continue;
            }
            '\0'..='\x1f' if in_string => {
                out.push_str(&format!("\\u{:04x}", u32::from(c)));
                continue;
            }
            _ => {}
        }
        out.push(c);
    }
    out
}

/// The arguments that arrived before the output limit, with the open string, lists and
/// objects closed. An empty object when that is not enough.
pub(super) fn cut(args: &str) -> Value {
    let mut open = Vec::new();
    let mut in_string = false;
    // Characters of the running escape that did not arrive yet.
    let mut escape = 0_u8;
    let mut whole = 0;
    for (at, c) in args.char_indices() {
        match (in_string, escape, c) {
            (true, 5, 'u') => escape = 4,
            (true, 5, _) => escape = 0,
            (true, 1.., _) => escape = escape.saturating_sub(1),
            (true, 0, '\\') => escape = 5,
            (_, _, '"') => in_string = !in_string,
            (false, _, '{') => open.push('}'),
            (false, _, '[') => open.push(']'),
            (false, _, '}' | ']') => {
                open.pop();
            }
            _ => {}
        }
        if escape == 0 {
            whole = at.saturating_add(c.len_utf8());
        }
    }
    let mut text = args.get(..whole).unwrap_or_default().to_owned();
    if in_string {
        text.push('"');
    }
    text.extend(open.iter().rev());
    serde_json::from_str(&text)
        .ok()
        .filter(Value::is_object)
        .unwrap_or_else(|| Map::new().into())
}
