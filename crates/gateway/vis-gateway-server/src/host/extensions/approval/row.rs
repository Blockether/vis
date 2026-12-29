//! The rows of the approval store. A row of another shape approves nothing.

use super::*;
use crate::host::extensions::package::session::grants::Grant;
use serde::Deserialize;
use vis_contract::{open::or_default, package_tool::PreparedArtifact};

/// The package files and the runtime that an approval is for.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub(in super::super) struct Identity {
    pub path: String,
    pub runtime_id: String,
    pub runtime_version: String,
    pub runtime_digest: String,
}

impl Identity {
    pub(crate) fn new(path: &Path, runtime: &str, version: &str, digest: &str) -> io::Result<Self> {
        Ok(Self {
            path: path.to_str().ok_or_else(invalid)?.to_owned(),
            runtime_id: runtime.to_owned(),
            runtime_version: version.to_owned(),
            runtime_digest: digest.to_owned(),
        })
    }
}

/// The part of a row that names its package.
#[derive(Deserialize)]
pub(super) struct Owner {
    path: PathBuf,
    runtime_id: String,
}

impl Owner {
    pub(crate) fn is(&self, runtime: &str, snapshot: &Path) -> bool {
        self.runtime_id == runtime && self.path == snapshot
    }
}

/// How the grants that the code of a package binds got their approval.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub(in super::super) enum BindGrants {
    ReviewedCode,
}

/// What a person approved: these files, for this runtime, with these permissions.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(in super::super) struct Approval {
    pub path: String,
    pub runtime_id: String,
    pub runtime_version: String,
    pub runtime_digest: String,
    pub trust: bool,
    pub bind_grants: BindGrants,
    pub approved_by: String,
    pub revision: Option<String>,
    pub reviewed_digest: Option<String>,
    pub snapshot_digest: String,
    pub grants: Vec<Grant>,
    pub executables: Vec<Program>,
    /// Only the install message shows it.
    #[serde(
        default,
        deserialize_with = "or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub prepared_artifact: Option<PreparedArtifact>,
}

impl Approval {
    pub(crate) fn identity(&self) -> Identity {
        Identity {
            path: self.path.clone(),
            runtime_id: self.runtime_id.clone(),
            runtime_version: self.runtime_version.clone(),
            runtime_digest: self.runtime_digest.clone(),
        }
    }

    /// A person approved exactly `identity`.
    pub(super) fn permits(&self, identity: &Identity) -> bool {
        self.identity() == *identity
            && self.trust
            && self.bind_grants == BindGrants::ReviewedCode
            && !self.approved_by.trim().is_empty()
    }

    /// Name another version of the same runtime, for the same files.
    pub(super) fn carry_to(&mut self, identity: &Identity) {
        self.runtime_version.clone_from(&identity.runtime_version);
        self.runtime_digest.clone_from(&identity.runtime_digest);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    fn row() -> Value {
        json!({"path":"/store/hello/1.0.0","runtime_id":"rt-test","runtime_version":"1.0.0",
            "runtime_digest":"ab","trust":true,"bind_grants":"reviewed_code","approved_by":"user",
            "revision":null,"reviewed_digest":"files","snapshot_digest":"tree",
            "grants":[{"path":"${root}","mode":"read","reason":"Read code."}],"executables":[]})
    }

    fn permits(row: Value) -> bool {
        let identity = Identity::new(Path::new("/store/hello/1.0.0"), "rt-test", "1.0.0", "ab");
        Approval::deserialize(row).is_ok_and(|row| row.permits(&identity.unwrap()))
    }

    #[test]
    fn a_row_keeps_its_bytes() {
        let read = Approval::deserialize(row()).unwrap();
        assert_eq!(json!(read).to_string(), row().to_string());
    }

    #[test]
    fn an_identity_keeps_the_name_of_its_row() {
        let identity = Identity::new(Path::new("/store/hello/1.0.0"), "rt-test", "1.0.0", "ab");
        let text = r#"{"path":"\/store\/hello\/1.0.0","runtime_digest":"ab","runtime_id":"rt-test","runtime_version":"1.0.0"}"#;
        let name = format!("{}.json", vis_codec::etag::sha256_hex(text.as_bytes()));
        assert_eq!(
            receipt_path(Path::new("/a"), &identity.unwrap()),
            Path::new("/a").join(name)
        );
    }

    #[test]
    fn only_a_full_row_of_a_person_is_consent() {
        assert!(permits(row()));
        for (key, values) in [
            (
                "trust",
                vec![json!(false), json!("true"), json!(1), Value::Null],
            ),
            (
                "bind_grants",
                vec![json!("declared"), json!(true), Value::Null],
            ),
            ("approved_by", vec![json!(" "), json!(true), Value::Null]),
            ("path", vec![json!("/store/other/1.0.0"), Value::Null]),
            ("runtime_id", vec![json!("rt-other"), Value::Null]),
            (
                "runtime_version",
                vec![json!("2.0.0"), json!(1), Value::Null],
            ),
            ("runtime_digest", vec![json!("cd"), Value::Null]),
            ("snapshot_digest", vec![json!(1), Value::Null]),
            (
                "executables",
                vec![
                    json!({}),
                    json!([{"name":"git","path":"/usr/bin/git"}]),
                    Value::Null,
                ],
            ),
            (
                "grants",
                vec![json!({}), json!([{"path":"/x"}]), Value::Null],
            ),
        ] {
            for value in values {
                let mut other = row();
                other[key] = value;
                assert!(!permits(other.clone()), "{other}");
            }
            let mut missing = row();
            missing.as_object_mut().unwrap().shift_remove(key);
            assert!(!permits(missing), "{key}");
        }
    }
}
