//! Accounts of one provider kind: Vis UUIDs, labels and the fixed order.
//!
//! The first account is the primary one. A route without an account uses it.
//! Order and labels live in `state.yml` under `provider_accounts`. Secrets live
//! in `auth/<provider>/<uuid>.json`.

use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

/// Label of a primary account that has no entry in `state.yml` yet.
pub const PRIMARY_LABEL: &str = "primary";

pub use crate::Account;

/// One row of `provider_accounts.<provider>` in `state.yml`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AccountEntry {
    pub account: String,
    pub label: String,
}

/// Account rows by provider kind, in account order.
pub type AccountOrder = BTreeMap<String, Vec<AccountEntry>>;

fn fnv(seed: u64, bytes: &[u8]) -> u64 {
    bytes.iter().fold(seed, |hash, byte| {
        (hash ^ u64::from(*byte)).wrapping_mul(0x0100_0000_01b3)
    })
}

/// The UUID of the account a provider had before accounts existed.
///
/// It depends only on the kind, so a migration that runs twice moves the
/// file to the same name, and every client sees the same primary.
pub fn legacy_id(provider: &str) -> String {
    let input = [b"vis-account\0", provider.as_bytes()].concat();
    let high = fnv(0xcbf2_9ce4_8422_2325, &input);
    let low = fnv(0x6c62_272e_07bb_0142, &input);
    let mut bytes = [0u8; 16];
    bytes[..8].copy_from_slice(&high.to_be_bytes());
    bytes[8..].copy_from_slice(&low.to_be_bytes());
    // RFC 9562 version 8 (custom), variant 10.
    bytes[6] = (bytes[6] & 0x0f) | 0x80;
    bytes[8] = (bytes[8] & 0x3f) | 0x80;
    format(bytes)
}

pub(crate) fn format(bytes: [u8; 16]) -> String {
    let [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p] = bytes;
    format!(
        "{a:02x}{b:02x}{c:02x}{d:02x}-{e:02x}{f:02x}-{g:02x}{h:02x}-{i:02x}{j:02x}-{k:02x}{l:02x}{m:02x}{n:02x}{o:02x}{p:02x}"
    )
}

/// Whether `id` is a lowercase UUID. Only such ids name files.
pub fn valid_id(id: &str) -> bool {
    id.len() == 36
        && id.bytes().enumerate().all(|(i, b)| match i {
            8 | 13 | 18 | 23 => b == b'-',
            _ => b.is_ascii_digit() || (b'a'..=b'f').contains(&b),
        })
}

/// Whether `provider` can name a directory: a provider kind, no path parts.
pub fn valid_provider(provider: &str) -> bool {
    !provider.is_empty()
        && provider.len() <= 128
        && !provider.starts_with('.')
        && provider
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.'))
}

/// `auth/<provider>` under the Vis home.
pub fn dir(home: &Path, provider: &str) -> PathBuf {
    home.join("auth").join(provider)
}

/// `auth/<provider>/<account>.json` under the Vis home.
pub fn file(home: &Path, provider: &str, account: &str) -> PathBuf {
    dir(home, provider).join(format!("{account}.json"))
}

/// Account ids with a saved file, sorted.
pub fn saved(home: &Path, provider: &str) -> Vec<String> {
    if !valid_provider(provider) {
        return Vec::new();
    }
    saved_in(&dir(home, provider))
}

/// Account ids with a saved file in `dir`, sorted.
pub fn saved_in(dir: &Path) -> Vec<String> {
    let mut ids: Vec<String> = fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|entry| {
            let name = entry.file_name().into_string().ok()?;
            let id = name.strip_suffix(".json")?;
            (valid_id(id) && entry.path().is_file()).then(|| id.to_owned())
        })
        .collect();
    ids.sort();
    ids
}

/// The accounts of `provider`, primary first.
///
/// `state.yml` rows come first, in their order. Saved files that no row
/// names follow, sorted, so a sign-in is never lost. Without rows, the
/// primary is the account with the legacy id.
pub fn ordered(provider: &str, rows: &[AccountEntry], files: &[String]) -> Vec<Account> {
    let mut out: Vec<Account> = Vec::new();
    let push = |out: &mut Vec<Account>, id: &str, label: &str| {
        if valid_id(id) && !out.iter().any(|a| a.id == id) {
            out.push(Account {
                id: id.into(),
                provider: provider.into(),
                label: label.into(),
                provider_account: None,
                is_primary: out.is_empty(),
            });
        }
    };
    for row in rows {
        push(&mut out, &row.account, row.label.trim());
    }
    // Without rows, the account from before accounts is the primary. It also
    // holds keys from the environment and from settings.
    if out.is_empty() {
        push(&mut out, &legacy_id(provider), PRIMARY_LABEL);
    }
    for (n, id) in files.iter().enumerate() {
        push(&mut out, id, &format!("account {}", n + 1));
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(account: &str, label: &str) -> AccountEntry {
        AccountEntry {
            account: account.into(),
            label: label.into(),
        }
    }

    #[test]
    fn the_legacy_id_is_a_stable_uuid_per_kind() {
        let codex = legacy_id("openai-codex");
        assert!(valid_id(&codex), "{codex}");
        assert_eq!(codex, legacy_id("openai-codex"));
        assert_ne!(codex, legacy_id("anthropic-coding-plan"));
        assert_eq!(&codex[14..15], "8");
    }

    #[test]
    fn only_uuids_and_kinds_name_files() {
        assert!(!valid_id("../../etc/passwd"));
        assert!(!valid_id("5F1C0000-0000-4000-8000-000000000000"));
        assert!(valid_id("5f1c0000-0000-4000-8000-000000000000"));
        assert!(!valid_provider(".."));
        assert!(!valid_provider("a/b"));
        assert!(valid_provider("openai-codex"));
    }

    #[test]
    fn a_provider_without_rows_or_files_has_one_legacy_primary() {
        let accounts = ordered("openai-codex", &[], &[]);
        assert_eq!(accounts.len(), 1);
        assert_eq!(accounts[0].id, legacy_id("openai-codex"));
        assert_eq!(accounts[0].label, PRIMARY_LABEL);
        assert!(accounts[0].is_primary);
    }

    #[test]
    fn rows_set_the_order_and_unlisted_files_follow() {
        let a = "aaaaaaaa-0000-4000-8000-000000000000";
        let b = "bbbbbbbb-0000-4000-8000-000000000000";
        let c = "cccccccc-0000-4000-8000-000000000000";
        let accounts = ordered(
            "openai-codex",
            &[row(b, "work"), row(a, "private"), row("bad", "x")],
            &[a.into(), c.into()],
        );
        let ids: Vec<_> = accounts.iter().map(|a| a.id.as_str()).collect();
        assert_eq!(ids, [b, a, c]);
        assert!(accounts[0].is_primary && !accounts[1].is_primary);
        assert_eq!(accounts[0].label, "work");
    }

    #[test]
    fn without_rows_the_legacy_file_stays_primary() {
        let legacy = legacy_id("openai-codex");
        let new = "00000000-0000-4000-8000-000000000000";
        let accounts = ordered("openai-codex", &[], &[new.into(), legacy.clone()]);
        assert_eq!(accounts[0].id, legacy);
        assert_eq!(accounts[1].id, new);
    }

    #[test]
    fn saved_lists_only_uuid_json_files() {
        let home = tempfile::tempdir().unwrap();
        let dir = dir(home.path(), "zai");
        fs::create_dir_all(&dir).unwrap();
        let id = legacy_id("zai");
        fs::write(dir.join(format!("{id}.json")), b"{}").unwrap();
        fs::write(dir.join(format!("{id}.json.lock")), b"").unwrap();
        fs::write(dir.join("notes.json"), b"{}").unwrap();
        assert_eq!(saved(home.path(), "zai"), [id]);
        assert!(saved(home.path(), "..").is_empty());
    }
}
