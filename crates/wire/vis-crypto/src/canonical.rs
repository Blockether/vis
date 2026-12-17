//! RFC 8785 for signed Vis objects. Numbers are safe integers only.
use crate::jws::Invalid;
use std::collections::BTreeMap;

const MAX_BYTES: usize = 64 * 1024;
const MAX_DEPTH: usize = 32;
const MAX_VALUES: usize = 4096;

/// Prepare canonical bytes. The root counts as one value and one container.
/// Array order is significant. Record schemas must validate fields and order sets.
pub fn canonicalize(document: &[u8]) -> Result<Vec<u8>, Invalid> {
    if document.len() > MAX_BYTES {
        return Err(Invalid);
    }
    let mut parser = Parser {
        rest: std::str::from_utf8(document).map_err(|_| Invalid)?,
        remaining: MAX_VALUES,
    };
    if !parser.peek().starts_with('{') {
        return Err(Invalid);
    }
    let output = parser.value(0)?;
    if !parser.peek().is_empty() {
        return Err(Invalid);
    }
    Ok(output.into_bytes())
}

// Read members before any JSON map can collapse duplicates. Parse integer
// tokens directly, independent of serde_json's workspace number features.
struct Parser<'a> {
    rest: &'a str,
    remaining: usize,
}

impl Parser<'_> {
    fn peek(&mut self) -> &str {
        self.rest = self.rest.trim_start_matches([' ', '\n', '\r', '\t']);
        self.rest
    }

    fn take(&mut self, token: char) -> bool {
        self.peek();
        if let Some(tail) = self.rest.strip_prefix(token) {
            self.rest = tail;
            return true;
        }
        false
    }

    fn string(&mut self) -> Result<String, Invalid> {
        if !self.peek().starts_with('"') {
            return Err(Invalid);
        }
        let mut strings = serde_json::Deserializer::from_str(self.rest).into_iter::<String>();
        let text = strings.next().ok_or(Invalid)?.map_err(|_| Invalid)?;
        self.rest = self.rest.get(strings.byte_offset()..).ok_or(Invalid)?;
        Ok(text)
    }

    fn value(&mut self, depth: usize) -> Result<String, Invalid> {
        self.remaining = self.remaining.checked_sub(1).ok_or(Invalid)?;
        match self.peek().as_bytes().first() {
            Some(b'{') if depth < MAX_DEPTH => self.object(depth.saturating_add(1)),
            Some(b'[') if depth < MAX_DEPTH => self.array(depth.saturating_add(1)),
            Some(b'"') => serde_json::to_string(&self.string()?).map_err(|_| Invalid),
            _ => self.atom(),
        }
    }

    fn atom(&mut self) -> Result<String, Invalid> {
        let end = self
            .rest
            .find([',', ']', '}', ' ', '\n', '\r', '\t'])
            .unwrap_or(self.rest.len());
        let (token, rest) = self.rest.split_at(end);
        self.rest = rest;
        if !matches!(token, "true" | "false" | "null") {
            let n = token.parse::<i64>().map_err(|_| Invalid)?;
            if n.unsigned_abs() > 9_007_199_254_740_991 || n.to_string() != token {
                return Err(Invalid);
            }
        }
        Ok(token.to_owned())
    }

    fn array(&mut self, depth: usize) -> Result<String, Invalid> {
        self.take('[');
        let mut out = String::from("[");
        if !self.take(']') {
            loop {
                out.push_str(&self.value(depth)?);
                if self.take(']') {
                    break;
                }
                if !self.take(',') {
                    return Err(Invalid);
                }
                out.push(',');
            }
        }
        out.push(']');
        Ok(out)
    }

    fn object(&mut self, depth: usize) -> Result<String, Invalid> {
        self.take('{');
        let mut members = BTreeMap::new();
        if !self.take('}') {
            loop {
                let key = self.string()?;
                let order: Vec<_> = key.encode_utf16().collect();
                if members.contains_key(&order) || !self.take(':') {
                    return Err(Invalid);
                }
                let name = serde_json::to_string(&key).map_err(|_| Invalid)?;
                members.insert(order, format!("{name}:{}", self.value(depth)?));
                if self.take('}') {
                    break;
                }
                if !self.take(',') {
                    return Err(Invalid);
                }
            }
        }
        Ok(format!(
            "{{{}}}",
            members.into_values().collect::<Vec<_>>().join(",")
        ))
    }
}
