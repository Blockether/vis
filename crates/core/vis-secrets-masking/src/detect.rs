//! Candidate rules. Each rule returns spans; the model filters the uncertain ones.

use crate::Finding;
use crate::model::{self, Features};

/// Find the secrets in `text`, sorted by start, without overlaps.
pub fn scan(text: &str) -> Vec<Finding> {
    let bytes = text.as_bytes();
    let mut found = Vec::new();
    private_keys(text, &mut found);
    prefixed(bytes, &mut found);
    assignments(bytes, &mut found);
    found.sort_by_key(|f| (f.start, std::cmp::Reverse(f.end)));
    let mut out: Vec<Finding> = Vec::with_capacity(found.len());
    for f in found {
        if out.last().is_none_or(|last| f.start >= last.end) {
            out.push(f);
        }
    }
    out
}

fn private_keys(text: &str, out: &mut Vec<Finding>) {
    let mut from = 0;
    while let Some(i) = text[from..].find("-----BEGIN ") {
        let start = from + i;
        let head_end = text[start..].find('\n').map_or(text.len(), |j| start + j);
        let head = &text[start..head_end];
        from = head_end;
        if !head.contains("PRIVATE KEY") {
            continue;
        }
        let end = text[head_end..]
            .find("-----END ")
            .and_then(|j| {
                let e = head_end + j;
                text[e + 9..].find("-----").map(|k| e + 9 + k + 5)
            })
            .unwrap_or(text.len());
        out.push(Finding {
            start,
            end,
            kind: "private-key",
            score: 1.0,
        });
        from = end;
    }
}

fn is_token_byte(b: u8) -> bool {
    b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-')
}

const PREFIXES: &[(&str, &str, usize)] = &[
    ("AKIA", "aws-access-key", 20),
    ("ghp_", "github-token", 40),
    ("gho_", "github-token", 40),
    ("ghs_", "github-token", 40),
    ("github_pat_", "github-token", 82),
    ("sk-ant-", "anthropic-key", 40),
    ("xoxb-", "slack-token", 24),
];

fn prefixed(bytes: &[u8], out: &mut Vec<Finding>) {
    let mut i = 0;
    while i < bytes.len() {
        if (i == 0 || !is_token_byte(bytes[i - 1])) && is_token_byte(bytes[i]) {
            let end = i + bytes[i..].iter().take_while(|&&b| is_token_byte(b)).count();
            let tok = &bytes[i..end];
            if let Some((_, kind, min)) = PREFIXES
                .iter()
                .find(|(p, _, min)| tok.starts_with(p.as_bytes()) && tok.len() >= *min)
            {
                let _ = min;
                out.push(Finding {
                    start: i,
                    end,
                    kind,
                    score: 1.0,
                });
            }
            i = end;
        } else {
            i += 1;
        }
    }
}

const NAMES: &[&str] = &[
    "password",
    "passwd",
    "secret",
    "token",
    "api_key",
    "apikey",
    "access_key",
    "private_key",
];

fn assignments(bytes: &[u8], out: &mut Vec<Finding>) {
    for (i, w) in bytes.windows(1).enumerate() {
        if !matches!(w[0], b'=' | b':') {
            continue;
        }
        let name_start = bytes[..i]
            .iter()
            .rposition(|&b| !(is_token_byte(b) || b == b'.'))
            .map_or(0, |p| p + 1);
        let name = bytes[name_start..i].to_ascii_lowercase();
        if !NAMES
            .iter()
            .any(|n| name.windows(n.len()).any(|x| x == n.as_bytes()))
        {
            continue;
        }
        let mut s = i + 1;
        while s < bytes.len() && matches!(bytes[s], b' ' | b'"' | b'\'') {
            s += 1;
        }
        let e = s + bytes[s..]
            .iter()
            .take_while(|&&b| {
                !matches!(b, b' ' | b'"' | b'\'' | b'\n' | b'\r' | b',' | b';' | b'}')
            })
            .count();
        if e - s < 8 {
            continue;
        }
        let value = &bytes[s..e];
        #[expect(clippy::cast_precision_loss, reason = "candidate lengths are small")]
        let feats = Features {
            entropy: model::entropy(value),
            len: value.len() as f32,
        };
        let score = model::score(&feats);
        if score >= 0.5 {
            out.push(Finding {
                start: s,
                end: e,
                kind: "generic-secret",
                score,
            });
        }
    }
}
