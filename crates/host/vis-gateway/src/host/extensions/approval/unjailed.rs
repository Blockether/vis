use super::*;
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub(in super::super) enum HomeMode {
    #[default]
    Private,
    User,
}

#[derive(Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
struct Environment {
    #[serde(default)]
    env: BTreeSet<String>,
    #[serde(default)]
    home: HomeMode,
}

#[derive(Deserialize)]
struct Declaration {
    name: String,
    #[serde(flatten)]
    environment: Environment,
}

#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub(in super::super) struct UnjailedProgram {
    pub name: String,
    pub reason: String,
    pub path: PathBuf,
    pub sha256: String,
    pub size: u64,
    pub env: BTreeSet<String>,
    pub home: HomeMode,
}

pub(in super::super) fn allowed_host_env(key: &str) -> bool {
    let valid_name = key.len() <= 128
        && key
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        && key.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_');
    let key = key.to_ascii_uppercase();
    valid_name
        && !["LD_", "DYLD_", "LDR_", "_RLD", "BASH_FUNC_", "XDG_"]
            .iter()
            .any(|prefix| key.starts_with(prefix))
        && !matches!(
            key.as_str(),
            "PATH"
                | "HOME"
                | "USERPROFILE"
                | "APPDATA"
                | "LOCALAPPDATA"
                | "TMPDIR"
                | "TEMP"
                | "TMP"
                | "NODE_OPTIONS"
                | "PYTHONPATH"
                | "PYTHONHOME"
                | "BASH_ENV"
                | "ENV"
                | "SHELLOPTS"
                | "SYSTEMROOT"
                | "COMSPEC"
                | "PATHEXT"
                | "WINDIR"
        )
}

fn environments(declaration: &Value) -> io::Result<BTreeMap<String, Environment>> {
    let rows: Vec<Declaration> = declaration
        .get("unjailed")
        .map_or_else(
            || Ok(Vec::new()),
            |rows| serde_json::from_value(rows.clone()),
        )
        .map_err(io::Error::other)?;
    rows.into_iter()
        .map(|row| {
            let env = &row.environment.env;
            if let Some(key) = env.iter().find(|key| !allowed_host_env(key)) {
                return Err(io::Error::other(format!(
                    "Forbidden environment name {key:?} for host program {:?}.",
                    row.name
                )));
            }
            if env.len() > 32 {
                return Err(invalid());
            }
            Ok((row.name, row.environment))
        })
        .collect()
}

pub(in super::super) fn review_unjailed(declaration: &Value) -> io::Result<Vec<Value>> {
    let names = requested(declaration, "unjailed")?;
    if !cfg!(unix) && !names.is_empty() {
        return Err(io::Error::other(
            "Unjailed extension programs are not supported on this platform.",
        ));
    }
    let policies = environments(declaration)?;
    let path_env = env::var_os("PATH").unwrap_or_default();
    names
        .into_iter()
        .map(|(name, reason)| {
            let (path, digest, size) = env::split_paths(&path_env)
                .filter(|dir| dir.is_absolute())
                .find_map(|dir| executable_pin(&dir.join(name)).ok())
                .ok_or_else(|| missing_program(name, &path_env))?;
            let policy = policies.get(name).ok_or_else(invalid)?;
            Ok(
                json!({"name":name, "reason":reason, "path":path.to_str().ok_or_else(invalid)?,
            "sha256":digest, "size":size, "env":policy.env, "home":policy.home}),
            )
        })
        .collect()
}

pub(in super::super) fn unjailed_receipt(
    declaration: &Value,
    receipt: &Value,
) -> io::Result<BTreeMap<String, UnjailedProgram>> {
    let names = requested(declaration, "unjailed")?;
    let mut policies = environments(declaration)?;
    let rows: Vec<UnjailedProgram> = receipt.get("unjailed").map_or_else(
        || Ok(Vec::new()), |rows| serde_json::from_value(rows.clone()),
    ).map_err(|_| io::Error::other("Unjailed program approval is outdated or invalid. Reinstall the extension to review it again."))?;
    if names.len() != rows.len() {
        return Err(invalid());
    }
    let mut verified = BTreeMap::new();
    for row in rows {
        let policy = policies.remove(&row.name).ok_or_else(invalid)?;
        if !valid_pin(&row, names.get(row.name.as_str()).copied(), &policy) {
            return Err(invalid());
        }
        verified.insert(row.name.clone(), row);
    }
    Ok(verified)
}

fn valid_pin(row: &UnjailedProgram, reason: Option<&str>, policy: &Environment) -> bool {
    reason == Some(&row.reason)
        && row.path.is_absolute()
        && row.size <= EXECUTABLE_LIMIT
        && row.sha256.len() == 64
        && row
            .sha256
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
        && policy.home == row.home
        && policy.env == row.env
}
