//! Personal data: true positives, look-alikes, the opt-in policy and restore.

use vis_secrets_masking::{Policy, Vault, mask, pii, scan_with};

/// The kinds and texts that `pii::scan` finds in `text`.
fn found(text: &str) -> Vec<(&'static str, &str)> {
    pii::scan(text)
        .into_iter()
        .map(|f| (f.kind, &text[f.start..f.end]))
        .collect()
}

/// `text` holds exactly one finding of `kind` with value `value`.
fn one(text: &str, kind: &str, value: &str) {
    assert_eq!(found(text), vec![(kind_static(kind), value)], "in {text:?}");
}

fn kind_static(kind: &str) -> &'static str {
    [
        "email", "phone", "card", "iban", "pesel", "nip", "regon", "ssn",
    ]
    .into_iter()
    .find(|k| *k == kind)
    .unwrap_or("unknown")
}

fn none(text: &str) {
    assert_eq!(found(text), vec![], "in {text:?}");
}

#[test]
fn emails() {
    one(
        "contact: jan.kowalski@firma.pl.",
        "email",
        "jan.kowalski@firma.pl",
    );
    one(
        "<Anna+test@Example.co.uk>",
        "email",
        "Anna+test@Example.co.uk",
    );
    one("mail=123456789@gmail.com", "email", "123456789@gmail.com");
    none("git clone git@github.com:org/repo.git");
    none("From: GitHub <noreply@github.com>");
    none("Author: Dev <12345+dev@users.noreply.github.com>");
    none("background: url(icon@2x.png)");
    none("npm i @scope/pkg@1.2.3 and image@sha256:abcdef");
    none("ssh deploy@10.0.0.1");
    none("https://user:secret@db.example.com/x");
}

#[test]
fn phones() {
    one("call +48 600 123 456 now", "phone", "+48 600 123 456");
    one("+1 (415) 555-2671", "phone", "+1 (415) 555-2671");
    one("number +14155552671", "phone", "+14155552671");
    one("office (415) 555-2671", "phone", "(415) 555-2671");
    one("office 415-555-2671", "phone", "415-555-2671");
    one("tel. 600 123 456", "phone", "600 123 456");
    one("Phone: 600123456", "phone", "600123456");
    one("telefon: 22 123 45 67", "phone", "22 123 45 67");
    none("build 600123456 finished");
    none("version 1.2.3.4 and 10.20.30.40");
    none("2026-12-11 10:22:31.442Z took 1234 ms");
    none("ts=1765432100 ms=1765432100123");
    none("+1.2.3");
    none("call 015-555-2671");
}

#[test]
fn cards() {
    one(
        "card 4111 1111 1111 1111 exp",
        "card",
        "4111 1111 1111 1111",
    );
    one("5500-0000-0000-0004", "card", "5500-0000-0000-0004");
    one("amex 3782 822463 10005", "card", "3782 822463 10005");
    one("pan=6011111111111117;", "card", "6011111111111117");
    none("order 4111 1111 1111 1112");
    none("id 1234567812345670");
    none("snowflake 1765432100123456789");
}

#[test]
fn ibans() {
    one(
        "IBAN GB82 WEST 1234 5698 7654 32.",
        "iban",
        "GB82 WEST 1234 5698 7654 32",
    );
    one("DE89370400440532013000", "iban", "DE89370400440532013000");
    one(
        "konto PL61 1090 1014 0000 0712 1981 2874",
        "iban",
        "PL61 1090 1014 0000 0712 1981 2874",
    );
    one(
        "nr rachunku 61 1090 1014 0000 0712 1981 2874",
        "iban",
        "61 1090 1014 0000 0712 1981 2874",
    );
    one(
        "61109010140000071219812874",
        "iban",
        "61109010140000071219812874",
    );
    none("GB82 WEST 1234 5698 7654 33");
    none("DE89370400440532013001");
    none("AB12 is a part number, GB82WEST");
}

#[test]
fn pesel() {
    one("PESEL: 44051401458", "pesel", "44051401458");
    one("pacjent 02271409867,", "pesel", "02271409867");
    // A valid checksum on 1944-13-31 is no PESEL.
    none("44133101456");
    none("44051401459");
    none("abc44051401458");
    none("44051401458abc");
    none("v1.44051401458");
}

#[test]
fn nip_and_regon() {
    one("NIP 5260250995", "nip", "5260250995");
    one("526-025-09-95", "nip", "526-025-09-95");
    one("774-00-01-419", "nip", "774-00-01-419");
    one("VAT EU: PL5260250995", "nip", "PL5260250995");
    // Ten digits alone are mostly timestamps.
    none("5260250995");
    none("NIP 5260250996");
    one("REGON 123456785", "regon", "123456785");
    one("regon: 12345678512347", "regon", "12345678512347");
    none("123456785");
    none("REGON 123456786");
}

#[test]
fn ssn() {
    one("SSN 123-45-6789", "ssn", "123-45-6789");
    one("social security number: 123456789", "ssn", "123456789");
    none("000-12-3456 666-12-3456 900-12-3456 123-00-4567 123-45-0000");
    none("123456789");
}

#[test]
fn other_look_alikes() {
    none("commit 8f3a2c1d9e7b6a5f4c3d2e1f0a9b8c7d6e5f4a3b");
    none("commit 1234567890abcdef1234567890abcdef12345678");
    none("id 550e8400-e29b-41d4-a716-446655440000");
    none("id 12345678-1234-1234-1234-123456789012");
    none("host 192.168.1.10 and fe80::1ff:fe23:4567:890a");
    none("/var/log/44051401458/app.log");
    none("build #20261211.4 job 600123456");
    one("ąę 44051401458 ź", "pesel", "44051401458");
}

#[test]
fn a_group_after_a_short_number_still_counts() {
    one("id 12 44051401458", "pesel", "44051401458");
}

#[test]
fn off_by_default() {
    let text = "mail jan.kowalski@firma.pl, PESEL 44051401458";
    assert_eq!(mask(text), text);
    assert_eq!(Vault::new(1).mask(text), text);
    assert!(scan_with(text, Policy::default()).is_empty());
}

#[test]
fn mask_and_restore() {
    let text = "Jan <jan.kowalski@firma.pl>, PESEL 44051401458, tel. +48 600 123 456.\n\
                Again: jan.kowalski@firma.pl";
    let mut vault = Vault::new(7).with_policy(Policy {
        pii: true,
        ..Policy::default()
    });
    let masked = vault.mask(text);
    for value in ["jan.kowalski@firma.pl", "44051401458", "600 123 456"] {
        assert!(!masked.contains(value), "{value} in {masked}");
    }
    assert_eq!(masked.matches("[REDACTED:email:").count(), 2);
    assert!(masked.contains("[REDACTED:pesel:"));
    assert!(masked.contains("[REDACTED:phone:"));
    assert_eq!(vault.restore(&masked), text);
    // A remembered address stays hidden in later output.
    let later = vault.mask("sent to jan.kowalski@firma.pl");
    assert!(!later.contains("jan.kowalski"), "{later}");
}

#[test]
fn set_policy_turns_pii_on_and_off() {
    let mut vault = Vault::new(3);
    assert_eq!(vault.mask("PESEL 44051401458"), "PESEL 44051401458");
    vault.set_policy(Policy {
        pii: true,
        ..Policy::default()
    });
    assert!(vault.mask("PESEL 44051401458").contains("[REDACTED:pesel:"));
}

#[test]
fn secrets_and_pii_together() {
    let token = format!("ghp_{}", "aB3dE5gH7jK9mN1pQ3sT5vW7yZ9bC1dE3fG5");
    let text = format!("GITHUB_TOKEN={token}\nowner: anna.nowak@firma.pl\n");
    let findings = scan_with(
        &text,
        Policy {
            pii: true,
            ..Policy::default()
        },
    );
    let kinds: Vec<&str> = findings.iter().map(|f| f.kind).collect();
    assert!(kinds.contains(&"email"), "{kinds:?}");
    assert!(findings.len() >= 2, "{kinds:?}");
    assert!(findings.windows(2).all(|w| w[0].end <= w[1].start));
}

#[test]
fn never_panics_on_edges() {
    for text in [
        "",
        "@",
        "+",
        "(",
        "+(",
        "4",
        "@@@",
        "a@b",
        "PL",
        "GB82",
        "PL12",
        "+48 ",
        "ą@ę.pl",
        "x@y.",
        "@.com",
        "(415) 555-2671)",
        "9".repeat(200).as_str(),
        "1 ".repeat(100).as_str(),
        "-1-1-1-1-1-1-1-1-1-1-1",
        "GB82 WEST 1234",
    ] {
        let _ = pii::scan(text);
    }
}
