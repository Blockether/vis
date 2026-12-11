//! Vault behavior: markers, restore and remembered values.

use vis_secrets_masking::{Vault, mask};

/// A token of `n` characters after `prefix`, from a small xorshift stream.
fn token(prefix: &str, n: usize, state: &mut u64) -> String {
    const ALPHABET: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789";
    let mut s = prefix.to_owned();
    for _ in 0..n {
        *state ^= *state << 13;
        *state ^= *state >> 7;
        *state ^= *state << 17;
        s.push(char::from(
            ALPHABET[usize::try_from(*state % 62).unwrap_or(0)],
        ));
    }
    s
}

#[test]
fn many_values_never_share_a_marker() {
    // 6000 values in 24 bits: the birthday bound makes a collision likely, so this
    // checks that a taken marker is skipped and restore gives every value back.
    let mut state = 0x9e37_79b9_7f4a_7c15;
    let text: String = (0..6000)
        .map(|i| format!("TOKEN_{i}={}\n", token("ghp_", 36, &mut state)))
        .collect();
    let mut vault = Vault::new(1);
    let masked = vault.mask(&text);
    let markers: std::collections::HashSet<&str> = masked
        .lines()
        .filter_map(|l| l.split_once('=').map(|(_, m)| m))
        .collect();
    assert_eq!(markers.len(), 6000);
    assert_eq!(vault.restore(&masked), text);
}

#[test]
fn a_value_is_masked_where_it_appears_again() {
    let text = "DB_PASSWORD=Tr0ub4dorXq3RXVd6M\n$ psql -W Tr0ub4dorXq3RXVd6M -h db\n";
    let mut vault = Vault::new(2);
    let masked = vault.mask(text);
    assert!(!masked.contains("Tr0ub4dorXq3RXVd6M"), "{masked}");
    assert_eq!(vault.restore(&masked), text);
    // A later output without the name is masked too.
    let later = vault.mask("connected with Tr0ub4dorXq3RXVd6M ok");
    assert!(!later.contains("Tr0ub4dorXq3RXVd6M"), "{later}");
}

#[test]
fn a_literal_marker_in_the_input_survives_the_round_trip() {
    let mut state = 7;
    let secret = token("ghp_", 36, &mut state);
    let mut probe = Vault::new(3);
    let marker = probe.mask(&format!("T={secret}"))[2..].to_owned();
    let text = format!("note: literal {marker} in a log\nT={secret}\n");
    let mut vault = Vault::new(3);
    let masked = vault.mask(&text);
    assert!(!masked.contains(&secret));
    assert_eq!(vault.restore(&masked), text);
}

#[test]
fn default_vaults_use_different_keys() {
    let mut state = 11;
    let text = format!("GITHUB_TOKEN={}\n", token("ghp_", 36, &mut state));
    assert_ne!(mask(&text), mask(&text));
    assert!(!format!("{:?}", Vault::default()).contains("ghp_"));
}

#[test]
fn strict_masks_ids() {
    use vis_secrets_masking::{Policy, scan_with};
    let text = "x-amzn-RequestId: 3f2a9c1e-8b7d-4e6f-a1b2-c3d4e5f60718\n\
                \"RoleId\": \"AROAVKHIJUWPMZPBHZGJR\"\n\
                salt = \"7a6672ebb7ff02d47b45137d7b6055e15902b9da\"\n\
                commit 7a6672ebb7ff02d47b45137d7b6055e15902b9da\n";
    let kinds = |p| -> Vec<&str> { scan_with(text, p).iter().map(|f| f.kind).collect() };
    let plain = kinds(Policy::default());
    assert!(
        !plain.contains(&"uuid") && !plain.contains(&"aws-unique-id"),
        "{plain:?}"
    );
    let strict = Policy {
        strict: true,
        ..Policy::default()
    };
    let all = kinds(strict);
    assert_eq!(all.len(), 3, "{all:?}");
    assert!(
        all.contains(&"uuid") && all.contains(&"aws-unique-id"),
        "{all:?}"
    );
}
