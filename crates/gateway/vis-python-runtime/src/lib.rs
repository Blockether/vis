//! Decode the host's isolated interpreter probe. The host resolves paths on disk.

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

pub mod system;
pub mod virtualenv;
#[cfg(any(windows, test))]
pub mod windows;

use serde::Deserialize;
use std::{io, path::PathBuf};

pub const PROBE: &str = r#"import sys, json
print(json.dumps({
    'implementation': sys.implementation.name,
    'version': list(sys.version_info[:3]),
    'prefix': sys.prefix,
    'base_prefix': sys.base_prefix,
    'executable': sys.executable,
    'gil': getattr(sys, '_is_gil_enabled', lambda: True)(),
}))"#;

/// The answer of [`PROBE`].
#[derive(Debug, Deserialize)]
pub struct Metadata {
    implementation: String,
    pub version: [u32; 3],
    pub executable: PathBuf,
    pub prefix: PathBuf,
    pub base_prefix: PathBuf,
    pub gil: bool,
}

pub fn decode(output: &str, expected: &str) -> io::Result<Metadata> {
    let info: Metadata = serde_json::from_str(output).map_err(io::Error::other)?;
    let named = &info.implementation;
    if named != expected {
        return Err(io::Error::other(format!(
            "expected {expected}, found {named:?}"
        )));
    }
    let paths = [&info.executable, &info.prefix, &info.base_prefix];
    if !paths.iter().all(|path| path.is_absolute()) {
        return Err(io::Error::other("probe returned a relative path"));
    }
    Ok(info)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    fn probe() -> Value {
        let root = std::env::temp_dir();
        json!({
            "implementation":"reference", "version":[3, 14, 6], "gil":false,
            "executable":root.join("interpreter"), "prefix":root.join("env"), "base_prefix":root
        })
    }

    #[test]
    fn keeps_abi_and_distinct_prefixes() {
        let info = decode(&probe().to_string(), "reference").unwrap();
        assert_eq!(info.version, [3, 14, 6]);
        assert!(!info.gil);
        assert_eq!(info.prefix, info.base_prefix.join("env"));
        assert_eq!(info.executable, info.base_prefix.join("interpreter"));
    }

    #[test]
    fn requires_a_complete_matching_probe() {
        assert!(decode("not json", "reference").is_err());
        for (field, invalid) in [
            ("implementation", json!("alternative")),
            ("implementation", json!("Reference")),
            ("version", json!([3, 12])),
            ("gil", json!(1)),
            ("executable", json!("interpreter")),
            ("prefix", json!("env")),
            ("base_prefix", json!(".")),
        ] {
            let mut value = probe();
            value[field] = invalid;
            assert!(decode(&value.to_string(), "reference").is_err(), "{field}");
            value.as_object_mut().unwrap().remove(field);
            assert!(
                decode(&value.to_string(), "reference").is_err(),
                "missing {field}"
            );
        }
    }
}
