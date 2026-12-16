//! Decode the host's isolated CPython probe. The host resolves paths on disk.

use serde_json::Value;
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

#[derive(Debug)]
pub struct Metadata {
    pub version: [u32; 3],
    pub executable: PathBuf,
    pub prefix: PathBuf,
    pub base_prefix: PathBuf,
    pub gil: bool,
}

pub fn decode(output: &str) -> io::Result<Metadata> {
    let mut info: Value = serde_json::from_str(output).map_err(io::Error::other)?;
    let implementation = info
        .get("implementation")
        .and_then(Value::as_str)
        .ok_or_else(|| io::Error::other("missing probe field implementation (expected CPython)"))?;
    if implementation != "cpython" {
        return Err(io::Error::other(format!(
            "expected CPython, found {implementation:?}"
        )));
    }
    let version = serde_json::from_value(info["version"].take()).map_err(io::Error::other)?;
    let path = |key: &str| {
        let path = info
            .get(key)
            .and_then(Value::as_str)
            .map(PathBuf::from)
            .ok_or_else(|| io::Error::other(format!("missing probe field {key}")))?;
        if !path.is_absolute() {
            return Err(io::Error::other("probe returned a relative path"));
        }
        Ok(path)
    };
    Ok(Metadata {
        version,
        executable: path("executable")?,
        prefix: path("prefix")?,
        base_prefix: path("base_prefix")?,
        gil: info
            .get("gil")
            .and_then(Value::as_bool)
            .ok_or_else(|| io::Error::other("missing probe field gil"))?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn probe() -> Value {
        let root = std::env::temp_dir();
        json!({
            "implementation":"cpython", "version":[3, 14, 6], "gil":false,
            "executable":root.join("python"), "prefix":root.join("env"), "base_prefix":root
        })
    }

    #[test]
    fn keeps_abi_and_distinct_prefixes() {
        let info = decode(&probe().to_string()).unwrap();
        assert_eq!(info.version, [3, 14, 6]);
        assert!(!info.gil);
        assert_eq!(info.prefix, info.base_prefix.join("env"));
        assert_eq!(info.executable, info.base_prefix.join("python"));
    }

    #[test]
    fn requires_a_complete_cpython_probe() {
        assert!(decode("not json").is_err());
        for (field, invalid) in [
            ("implementation", json!("micropython")),
            ("implementation", json!("CPython")),
            ("version", json!([3, 12])),
            ("gil", json!(1)),
            ("executable", json!("python")),
            ("prefix", json!("env")),
            ("base_prefix", json!(".")),
        ] {
            let mut value = probe();
            value[field] = invalid;
            assert!(decode(&value.to_string()).is_err(), "{field}");
            value.as_object_mut().unwrap().remove(field);
            assert!(decode(&value.to_string()).is_err(), "missing {field}");
        }
    }
}
