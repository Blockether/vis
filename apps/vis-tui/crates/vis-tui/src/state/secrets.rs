//! The notice after masking took a secret: names and kinds, never a value.

/// What was taken, for the notice line of the session.
pub fn kept(rows: &[serde_json::Value]) -> Option<String> {
    let names: Vec<String> = rows
        .iter()
        .filter_map(|row| {
            let name = row["name"].as_str()?;
            Some(match row["kind"].as_str() {
                Some(kind) if !kind.is_empty() => format!("{name} ({kind})"),
                _ => name.to_owned(),
            })
        })
        .collect();
    (!names.is_empty()).then(|| format!("secret kept: {}", names.join(", ")))
}

#[cfg(test)]
mod tests {
    use super::kept;
    use serde_json::json;

    #[test]
    fn a_kept_notice_names_the_secret_and_its_kind() {
        let rows = [json!({"name":"GITHUB_TOKEN","kind":"github-pat"})];
        assert_eq!(
            kept(&rows).as_deref(),
            Some("secret kept: GITHUB_TOKEN (github-pat)")
        );
        assert_eq!(kept(&[]), None);
    }
}
