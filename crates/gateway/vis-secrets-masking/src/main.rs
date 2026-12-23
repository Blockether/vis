//! `vis-secrets-masking`: mask stdin, or print findings as JSON lines.
//!
//! `vis-secrets-masking < in > out` writes the masked text.
//! `vis-secrets-masking --findings FILE...` prints one JSON object per finding:
//! `{"path":"...","start":0,"end":20,"kind":"aws-access-key","score":1.0}` with byte offsets.
//! `vis-secrets-masking --candidates FILE...` prints every candidate the model scored,
//! with its features, for `bench/train.py`.
//! `--pii` also masks or reports personal data: emails, phones, cards, IBANs, PESEL, NIP,
//! REGON and SSN.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use std::io::{self, Read, Write};

fn main() -> io::Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let flag = |name: &str| args.iter().any(|a| a == name);
    let candidates = flag("--candidates");
    let findings = candidates || flag("--findings");
    let policy = vis_secrets_masking::Policy { pii: flag("--pii") };
    let paths: Vec<&String> = args.iter().filter(|a| !a.starts_with("--")).collect();
    let mut stdout = io::BufWriter::new(io::stdout().lock());
    if !findings {
        let mut text = String::new();
        io::stdin().read_to_string(&mut text)?;
        let mut vault = vis_secrets_masking::Vault::new().with_policy(policy);
        return stdout.write_all(vault.mask(&text).as_bytes());
    }
    let inputs: Vec<(String, Vec<u8>)> = if paths.is_empty() {
        let mut buf = Vec::new();
        io::stdin().read_to_end(&mut buf)?;
        vec![("-".to_owned(), buf)]
    } else {
        paths
            .iter()
            .map(|p| Ok(((*p).clone(), std::fs::read(p)?)))
            .collect::<io::Result<_>>()?
    };
    for (path, bytes) in inputs {
        let text = String::from_utf8_lossy(&bytes);
        if candidates {
            for c in vis_secrets_masking::candidates(&text).1 {
                let feats: Vec<String> = c.features.0.iter().map(|x| format!("{x:.4}")).collect();
                writeln!(
                    stdout,
                    "{{\"path\":{},\"start\":{},\"end\":{},\"kind\":\"{}\",\"family\":\"{:?}\",\"score\":{:.4},\"features\":[{}]}}",
                    json_string(&path),
                    c.start,
                    c.end,
                    c.kind,
                    c.family,
                    c.score,
                    feats.join(",")
                )?;
            }
            continue;
        }
        for f in vis_secrets_masking::scan_with(&text, policy) {
            writeln!(
                stdout,
                "{{\"path\":{},\"start\":{},\"end\":{},\"kind\":\"{}\",\"score\":{:.4}}}",
                json_string(&path),
                f.start,
                f.end,
                f.kind,
                f.score
            )?;
        }
    }
    stdout.flush()
}

fn json_string(s: &str) -> String {
    let mut out = String::from("\"");
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            c if u32::from(c) < 0x20 => out.push_str(&format!("\\u{:04x}", u32::from(c))),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}
