//! A value the store holds reaches a model only as `[secret:NAME]`, whatever its length.

use vis_gateway_core::secrets::{Door, SecretRow, Secrets, Source};

const ANY: Door<'static> = Door {
    tool: "bash",
    hosts: None,
};

fn row(name: &str, value: &str) -> SecretRow {
    SecretRow {
        session: Some("a".to_owned()),
        name: name.to_owned(),
        kind: "password".to_owned(),
        source: Source::User,
        value: value.to_owned(),
        hosts: None,
        created_at: 1,
    }
}

fn vault(name: &str, value: &str) -> Secrets {
    let mut secrets = Secrets::default();
    secrets.load("a", vec![row(name, value)]);
    secrets.set_jailed("a", true);
    secrets
}

#[test]
fn a_long_stored_value_is_masked() {
    let mut secrets = vault("DB_PASSWORD", "hunter2-long");
    let masked = secrets.mask("a", "the password is hunter2-long", 1);
    assert_eq!(masked.text, "the password is [secret:DB_PASSWORD]");
    let guarded = secrets.guard("a", "the password is hunter2-long", 1);
    assert_eq!(guarded.text, "the password is [secret:DB_PASSWORD]");
    let back = secrets
        .restore("a", "[secret:DB_PASSWORD]", ANY, false)
        .unwrap();
    assert_eq!(back.text, "hunter2-long");
}

/// Values under 8 bytes were once masked only where a rule found them.
#[test]
fn a_short_stored_value_is_masked_in_both_passes() {
    let mut secrets = vault("DB_PASSWORD", "hunter2");
    let masked = secrets.mask("a", "the password is hunter2", 1);
    assert_eq!(masked.text, "the password is [secret:DB_PASSWORD]");
    let guarded = secrets.guard("a", "the password is hunter2", 1);
    assert_eq!(guarded.text, "the password is [secret:DB_PASSWORD]");
}

#[test]
fn a_short_put_value_is_masked() {
    let mut secrets = Secrets::default();
    secrets.load("a", Vec::new());
    secrets.put(row("PIN", "123456")).unwrap();
    assert_eq!(
        secrets.mask("a", "pin 123456 here", 1).text,
        "pin [secret:PIN] here"
    );
}
