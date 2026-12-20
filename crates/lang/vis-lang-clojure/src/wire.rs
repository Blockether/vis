//! Framing of the JSON-lines protocol the Clojure CLI speaks.
//!
//! Request: `{"id","verb","root","session","op","arg"}` on one line in.
//! Answer:  `{"id","ok","result"|"error"}` on one line out.
//! Other lines the JVM writes stay in the log and are not answers.

use serde_json::Value;

/// The id of one request. It is unique inside a worker run.
#[must_use]
pub fn request_id(counter: u64, nanos: u128) -> String {
    format!("{nanos:x}-{counter}")
}

/// The answer with `id` in this text, when the log already holds it.
///
/// The log keeps every line the process wrote, so a request scans it instead of
/// keeping a cursor: an answer is named once by its id, and old answers do not
/// match a new request.
pub fn find_answer(text: &str, id: &str) -> Option<Value> {
    text.lines().find_map(|line| answer(line, id))
}

/// One answer line, when it answers `id`.
fn answer(line: &str, id: &str) -> Option<Value> {
    let line = line.trim();
    if !line.starts_with('{') {
        return None;
    }
    let value: Value = serde_json::from_str(line).ok()?;
    let matches = value.get("id").and_then(Value::as_str) == Some(id)
        && value.get("ok").and_then(Value::as_bool).is_some();
    matches.then_some(value)
}

/// Split a configured command into words, keeping quoted runs whole.
pub fn split_command(text: &str) -> Vec<String> {
    let mut words = Vec::new();
    let mut word = String::new();
    let mut open: Option<char> = None;
    let mut started = false;
    let mut chars = text.chars();
    while let Some(ch) = chars.next() {
        if open == Some(ch) {
            open = None;
            started = true;
        } else if ch == '\\' {
            if let Some(next) = chars.next() {
                word.push(next);
                started = true;
            }
        } else if open.is_none() && ch.is_whitespace() {
            if started {
                words.push(std::mem::take(&mut word));
                started = false;
            }
        } else if open.is_none() && matches!(ch, '"' | '\'') {
            open = Some(ch);
            started = true;
        } else {
            word.push(ch);
            started = true;
        }
    }
    if started {
        words.push(word);
    }
    words
}

const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// Decode the standard base64 that a gateway reply carries.
#[must_use]
pub fn base64_decode(text: &str) -> Option<Vec<u8>> {
    let mut sextets = Vec::new();
    for byte in text.bytes().filter(|byte| !byte.is_ascii_whitespace()) {
        if byte == b'=' {
            break;
        }
        sextets.push(u32::try_from(ALPHABET.iter().position(|&c| c == byte)?).ok()?);
    }
    let mut out = Vec::new();
    for quad in sextets.chunks(4) {
        let keep = match quad.len() {
            4 => 3,
            3 => 2,
            2 => 1,
            _ => return None,
        };
        let word = quad
            .iter()
            .chain(std::iter::repeat(&0))
            .take(4)
            .fold(0_u32, |acc, &sextet| acc << 6 | sextet);
        let [_, first, second, third] = word.to_be_bytes();
        out.extend([first, second, third].into_iter().take(keep));
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_answer_is_found_between_the_lines_the_jvm_prints() {
        let log = "WARNING: Implicit use\n{\"id\":\"a\",\"ok\":true,\"result\":{\"ping\":true}}\n";
        let answer = find_answer(log, "a").unwrap();
        assert_eq!(answer["result"]["ping"], serde_json::json!(true));
    }

    #[test]
    fn another_requests_answer_is_not_ours() {
        assert!(find_answer("{\"id\":\"b\",\"ok\":true}\n", "a").is_none());
        assert!(find_answer("{\"id\":\"a\",\"ok\":tr", "a").is_none());
        assert!(find_answer("", "a").is_none());
    }

    #[test]
    fn a_gateway_reply_decodes_padded_and_bare_base64() {
        assert_eq!(base64_decode("eyJpZCI6MX0=").unwrap(), br#"{"id":1}"#);
        assert_eq!(base64_decode("aGk").unwrap(), b"hi");
        assert_eq!(base64_decode("").unwrap(), b"");
        assert!(base64_decode("a$b").is_none());
    }

    #[test]
    fn a_command_splits_on_quotes_and_escapes() {
        assert_eq!(split_command("java -Xmx1g"), ["java", "-Xmx1g"]);
        assert_eq!(
            split_command("java -Dx=\"a b\" 'c d'"),
            ["java", "-Dx=a b", "c d"]
        );
        assert_eq!(split_command("a\\ b"), ["a b"]);
    }
}
