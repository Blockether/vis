//! Throughput and worst cases. Run with
//! `cargo test --release -p vis-secrets-masking --test throughput -- --ignored --nocapture`.

use std::time::Instant;

use vis_secrets_masking::{pii, scan};

/// About `size` bytes of mixed text: prose, logs, env dumps, code, JSON and a few secrets.
fn mixed(size: usize) -> String {
    let parts = [
        "The deployment finished at 12:04:55 and the service answered with status 200 OK.\n",
        "2026-12-11T10:22:31.442Z INFO request id=7f3c9a2e path=/api/v1/users took=12ms user=alice\n",
        "PATH=/usr/local/bin:/usr/bin:/bin\nHOME=/home/dev\nSHELL=/bin/zsh\nLANG=en_US.UTF-8\n",
        "fn main() { let x = compute(&input, 42); println!(\"{x:?}\"); }\n",
        "{\"name\": \"widget\", \"version\": \"1.4.2\", \"tags\": [\"a\", \"b\"], \"count\": 17}\n",
        "commit 8f3a2c1d9e7b6a5f4c3d2e1f0a9b8c7d6e5f4a3b\nAuthor: Dev <dev@example.org>\n",
        "API_TOKEN=Hq7Lm2Xv9Kp4Rt8Wz3Nc6Yb1Fd5Gs0J\npassword: hunter2Q!\n",
        "see https://docs.example.com/guide?section=3#install for the install steps\n",
    ];
    let mut out = String::with_capacity(size + 256);
    let mut i = 0;
    while out.len() < size {
        out.push_str(parts[i % parts.len()]);
        i += 1;
    }
    out
}

fn rate(name: &str, text: &str) -> f64 {
    let t = Instant::now();
    let n = scan(text).len();
    let secs = t.elapsed().as_secs_f64();
    #[expect(clippy::cast_precision_loss, reason = "sizes are far below 2^52")]
    let mbs = text.len() as f64 / 1e6 / secs;
    println!(
        "{name}: {:.1} MB in {secs:.3} s = {mbs:.0} MB/s, {n} findings",
        text.len() as f64 / 1e6
    );
    mbs
}

#[test]
#[ignore = "timing; run in release"]
fn throughput() {
    let text = mixed(50_000_000);
    let _ = scan(&text[..1000]);
    rate("mixed", &text);
    rate(
        "prose",
        &"the quick brown fox jumps over the lazy dog and keeps running far away. ".repeat(700_000),
    );
    rate("equals", &"=".repeat(1_000_000));
    rate(
        "base64",
        &format!(
            "token: {}",
            "QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVo0NTY3ODkr".repeat(50_000)
        ),
    );
    rate(
        "begins",
        &"-----BEGIN RSA PRIVATE KEY-----\nabc\n".repeat(200_000),
    );
    rate("colons", &"a:".repeat(1_000_000));
    rate("urls", &"x://@".repeat(1_000_000));
    rate("assign", &"password=".repeat(500_000));
    rate("keyspace", &"api_key = ".repeat(500_000));
    rate("prefixes", &"ghp_ AKIA sk-ant- xoxb- eyJ ".repeat(500_000));
    rate("digits", &"1234567890:AA ".repeat(500_000));
    rate("words", &"abandon ".repeat(1_000_000));
    rate("dashes", &" -p -p --password ".repeat(300_000));
    rate("prose-kw", &"password is password is ".repeat(300_000));
}

#[test]
#[ignore = "timing; run in release"]
fn pii_throughput() {
    let rate = |name: &str, text: &str| {
        let t = Instant::now();
        let n = pii::scan(text).len();
        let secs = t.elapsed().as_secs_f64();
        #[expect(clippy::cast_precision_loss, reason = "sizes are far below 2^52")]
        let mbs = text.len() as f64 / 1e6 / secs;
        println!("pii {name}: {mbs:.0} MB/s, {n} findings");
    };
    rate("mixed", &mixed(50_000_000));
    rate("digits", &"1234567890 ".repeat(1_000_000));
    rate("ats", &"a@".repeat(1_000_000));
    rate("local", &format!("{}@x", "a".repeat(5_000_000)));
    rate("plus", &"+1 ".repeat(1_000_000));
    rate("upper", &"GB82 ".repeat(1_000_000));
    rate(
        "people",
        &"jan@firma.pl +48 600 123 456 44051401458 ".repeat(200_000),
    );
}
