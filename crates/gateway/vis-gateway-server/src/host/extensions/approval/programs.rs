//! The host programs of `permissions.executables`: what each may do, and its pin.

use super::*;
use serde::{Deserialize, Serialize};

/// Top-level keys that moved into `permissions`.
const MOVED: [&str; 4] = ["grants", "env", "executables", "unjailed"];
const MAX_PROGRAMS: usize = 64;
const MAX_HOSTS: usize = 64;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub(in super::super) enum HomeMode {
    #[default]
    Private,
    User,
}

/// What the manifest grants one program. An absent field grants nothing.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is one permission that the install review shows"
)]
pub(in super::super) struct Permission {
    pub reason: String,
    #[serde(default = "jailed")]
    pub jail: bool,
    #[serde(default)]
    pub home: HomeMode,
    #[serde(default)]
    pub env: BTreeSet<String>,
    #[serde(default)]
    pub files: Vec<Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub network: Option<Vec<String>>,
    #[serde(default)]
    pub display: bool,
    #[serde(default)]
    pub background: bool,
}

fn jailed() -> bool {
    true
}

/// An approved program: its permission and the pin of the reviewed file.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is one permission that the install review shows"
)]
pub(in super::super) struct Program {
    pub name: String,
    pub path: PathBuf,
    pub sha256: String,
    pub size: u64,
    pub reason: String,
    pub jail: bool,
    pub home: HomeMode,
    pub env: BTreeSet<String>,
    pub files: Vec<Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub network: Option<Vec<String>>,
    pub display: bool,
    pub background: bool,
}

impl Program {
    fn new(
        name: &str,
        (path, sha256, size): (PathBuf, String, u64),
        permission: Permission,
    ) -> Self {
        let Permission {
            reason,
            jail,
            home,
            env,
            files,
            network,
            display,
            background,
        } = permission;
        Self {
            name: name.to_owned(),
            path,
            sha256,
            size,
            reason,
            jail,
            home,
            env,
            files,
            network,
            display,
            background,
        }
    }

    pub(crate) fn permission(&self) -> Permission {
        Permission {
            reason: self.reason.clone(),
            jail: self.jail,
            home: self.home,
            env: self.env.clone(),
            files: self.files.clone(),
            network: self.network.clone(),
            display: self.display,
            background: self.background,
        }
    }

    /// Every network host, or None when the program may reach any host.
    #[cfg(unix)]
    pub(crate) fn hosts(&self) -> Option<&[String]> {
        match self.network.as_deref() {
            Some([all]) if all == "*" => None,
            Some(hosts) => Some(hosts),
            None => Some(&[]),
        }
    }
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
                | "MAC_CHROMIUM_TMPDIR"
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

/// Refuse a manifest that still uses the top-level permission keys.
pub(in super::super) fn check_moved(declaration: &Value) -> io::Result<()> {
    if MOVED.iter().any(|key| declaration.get(key).is_some()) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "grants/env/executables/unjailed moved into permissions (files/env/executables). Update vis-extension.json.",
        ));
    }
    Ok(())
}

fn refused(name: &str, why: &str) -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        format!("Host program {name:?}: {why}"),
    )
}

fn valid_name(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= 100
        && !matches!(name, "." | "..")
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b"_.-".contains(&b))
}

fn valid_host(host: &str) -> bool {
    let host = host.strip_prefix("*.").unwrap_or(host);
    !host.is_empty()
        && host.len() <= 253
        && host.split('.').all(|label| {
            !label.is_empty()
                && label.len() <= 63
                && label
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'-')
        })
}

/// The program permissions that the manifest declares, by name.
pub(in super::super) fn permissions(
    declaration: &Value,
) -> io::Result<BTreeMap<String, Permission>> {
    check_moved(declaration)?;
    let Some(rows) = declaration.pointer("/permissions/executables") else {
        return Ok(BTreeMap::new());
    };
    let rows = rows
        .as_object()
        .filter(|rows| rows.len() <= MAX_PROGRAMS)
        .ok_or_else(|| {
            bad_data("Use an object of at most 64 programs in permissions.executables.")
        })?;
    let mut programs = BTreeMap::new();
    for (name, row) in rows {
        if !valid_name(name) {
            return Err(refused(name, "use a plain program name."));
        }
        let permission: Permission = serde_json::from_value(row.clone())
            .map_err(|error| refused(name, &error.to_string()))?;
        check(name, &permission)?;
        programs.insert(name.clone(), permission);
    }
    Ok(programs)
}

fn bad_data(message: &str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message.to_owned())
}

fn check(name: &str, permission: &Permission) -> io::Result<()> {
    if permission.reason.trim().is_empty() {
        return Err(refused(name, "give a reason."));
    }
    if let Some(key) = permission.env.iter().find(|key| !allowed_host_env(key)) {
        return Err(refused(
            name,
            &format!("forbidden environment name {key:?}."),
        ));
    }
    if permission.env.len() > 32 {
        return Err(refused(name, "ask for at most 32 environment names."));
    }
    crate::host::extensions::package::session::grants::list(Some(&json!(permission.files)))?;
    if let Some(hosts) = &permission.network {
        let all = hosts.iter().any(|host| host == "*");
        if hosts.is_empty()
            || hosts.len() > MAX_HOSTS
            || all && hosts.len() != 1
            || !all && !hosts.iter().all(|host| valid_host(host))
        {
            return Err(refused(
                name,
                "network is [\"*\"] or a list of host names, such as api.example.com or *.example.com.",
            ));
        }
        if permission.background && !all {
            return Err(refused(
                name,
                "a background program can have no network or every host, not a host list.",
            ));
        }
    }
    if !permission.jail && (!permission.files.is_empty() || permission.network.is_some()) {
        return Err(refused(
            name,
            "a program outside the jail already has every file and host; remove files and network.",
        ));
    }
    Ok(())
}

/// Find and pin each declared program on the shell `PATH`.
pub(in super::super) fn review_executables(declaration: &Value) -> io::Result<Vec<Value>> {
    let programs = permissions(declaration)?;
    if !cfg!(unix) && !programs.is_empty() {
        return Err(io::Error::other(
            "Extension host programs are not supported on this platform.",
        ));
    }
    let path_env = env::join_paths(crate::shell_profile::paths()).map_err(io::Error::other)?;
    programs
        .into_iter()
        .map(|(name, permission)| {
            let pin = env::split_paths(&path_env)
                .filter(|dir| dir.is_absolute())
                .find_map(|dir| executable_pin(&dir.join(&name)).ok())
                .ok_or_else(|| missing_program(&name, &path_env))?;
            serde_json::to_value(Program::new(&name, pin, permission)).map_err(io::Error::other)
        })
        .collect()
}

/// The approved programs of `receipt`, when they match the manifest. The
/// worker can run a jailed program directly, so its file is checked now too.
/// Each host call checks the file again before it starts it.
pub(in super::super) fn verify_executables(
    declaration: &Value,
    receipt: &Value,
) -> io::Result<BTreeMap<String, Program>> {
    let mut declared = permissions(declaration)?;
    let rows: Vec<Program> = receipt.get("executables").map_or_else(
        || Ok(Vec::new()),
        |rows| serde_json::from_value(rows.clone()),
    ).map_err(|_| io::Error::other("The host program approval is outdated or invalid. Reinstall the extension to review it again."))?;
    if declared.len() != rows.len() {
        return Err(invalid());
    }
    let mut verified = BTreeMap::new();
    for row in rows {
        let permission = declared.remove(&row.name).ok_or_else(invalid)?;
        if !valid_pin(&row) || row.permission() != permission {
            return Err(invalid());
        }
        if row.jail {
            let (real, digest) = executable(&row.path).map_err(|_| changed(&row))?;
            if real != row.path || digest != row.sha256 {
                return Err(changed(&row));
            }
        }
        verified.insert(row.name.clone(), row);
    }
    Ok(verified)
}

/// An approved program file moved or changed, for example after its own update.
/// The pin stays: the person reviews the new file before the package runs it.
fn changed(row: &Program) -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        format!(
            "Host program {:?} changed or moved since you approved this extension: {}. Review it again with `vis-agent extension update SOURCE --trust`, then reload.",
            row.name,
            row.path.display()
        ),
    )
}

/// The jailed programs the worker may run itself, by name.
pub(in super::super) fn worker_programs(
    programs: &BTreeMap<String, Program>,
) -> BTreeMap<String, PathBuf> {
    programs
        .iter()
        .filter(|(_, program)| program.jail)
        .map(|(name, program)| (name.clone(), program.path.clone()))
        .collect()
}

/// A list for the review, or `empty` when it has no items.
fn listed(items: &[String], empty: &str) -> String {
    if items.is_empty() {
        empty.to_owned()
    } else {
        items.join(", ")
    }
}

/// The install review of one program row: every permission, one per line.
/// A program outside the jail and the real user home are warnings.
pub(crate) fn describe(row: &Value) -> String {
    let at = |key: &str| row.get(key).unwrap_or(&Value::Null);
    let text = |value: &Value| value.as_str().unwrap_or_default().to_owned();
    let flag = |key: &str| if at(key) == true { "yes" } else { "no" };
    let strings =
        |key: &str| -> Vec<String> { at(key).as_array().into_iter().flatten().map(text).collect() };
    let jail = if at("jail") == false {
        "  WARNING: runs outside the jail. It is not sandboxed: it can read and change every file of your user and reach any host."
    } else {
        "  jail: yes"
    };
    let home = if at("home") == "user" {
        "  WARNING: home is your real home folder, not a private one."
    } else {
        "  home: private"
    };
    let files = at("files").as_array().into_iter().flatten().map(|file| {
        format!(
            "{} {} ({})",
            text(file.get("mode").unwrap_or(&Value::Null)),
            text(file.get("path").unwrap_or(&Value::Null)),
            text(file.get("reason").unwrap_or(&Value::Null))
        )
    });
    let network = match at("network").as_array().map(Vec::as_slice) {
        None => "none".to_owned(),
        Some([all]) if all == "*" => "every host".to_owned(),
        Some(_) => strings("network").join(", "),
    };
    format!(
        "Host program {}: {} (sha256 {}, {} bytes)\n  reason: {}\n{jail}\n{home}\n  env: {}\n  files: {}\n  network: {network}\n  display: {}, background: {}\n",
        text(at("name")),
        text(at("path")),
        text(at("sha256")),
        at("size"),
        text(at("reason")),
        listed(&strings("env"), "none"),
        listed(&files.collect::<Vec<_>>(), "private home and temp only"),
        flag("display"),
        flag("background"),
    )
}

fn valid_pin(row: &Program) -> bool {
    row.path.is_absolute()
        && row.size <= EXECUTABLE_LIMIT
        && row.sha256.len() == 64
        && row
            .sha256
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn old_top_level_keys_are_refused_with_the_new_place() {
        for key in MOVED {
            let error = permissions(&json!({ key: [] })).unwrap_err();
            assert!(
                error.to_string().contains("moved into permissions"),
                "{error}"
            );
        }
    }

    #[test]
    fn absent_fields_grant_nothing() {
        let programs = permissions(&json!({"permissions":{"executables":{
            "tool":{"reason":"Run the tool."}}}}))
        .unwrap();
        let tool = &programs["tool"];
        assert!(tool.jail && tool.env.is_empty() && tool.files.is_empty());
        assert!(tool.network.is_none() && !tool.display && !tool.background);
        assert_eq!(tool.home, HomeMode::Private);
    }

    #[test]
    fn refuses_bad_network_env_and_grants_outside_the_jail() {
        for row in [
            json!({"reason":"x","network":[]}),
            json!({"reason":"x","network":["*","a.com"]}),
            json!({"reason":"x","network":["http://a.com"]}),
            json!({"reason":"x","network":["a.com"],"background":true}),
            json!({"reason":"x","env":["PATH"]}),
            json!({"reason":"x","jail":false,"network":["*"]}),
            json!({"reason":"x","jail":false,"files":[{"path":"/tmp","mode":"read","reason":"r"}]}),
            json!({"reason":" "}),
            json!({"reason":"x","unknown":true}),
        ] {
            let declaration = json!({"permissions":{"executables":{"tool":row}}});
            assert!(permissions(&declaration).is_err(), "{row}");
        }
        let ok = json!({"permissions":{"executables":{"tool":{"reason":"x",
            "network":["api.github.com","*.example.com"]}}}});
        assert!(permissions(&ok).is_ok());
    }

    #[cfg(unix)]
    #[test]
    fn a_receipt_pins_the_file_and_every_permission() {
        let declaration = json!({"permissions":{"executables":{
            "true":{"reason":"Check review.","network":["*"],"display":true}}}});
        let mut receipt = json!({"executables": review_executables_at(&declaration, "/usr/bin")});
        let programs = verify_executables(&declaration, &receipt).unwrap();
        assert_eq!(programs["true"].hosts(), None);
        assert_eq!(worker_programs(&programs)["true"], programs["true"].path);
        receipt["executables"][0]["display"] = json!(false);
        assert!(verify_executables(&declaration, &receipt).is_err());
        receipt["executables"][0]["display"] = json!(true);
        receipt["executables"][0]["sha256"] = json!("0".repeat(64));
        assert!(verify_executables(&declaration, &receipt).is_err());
        let mut renamed = json!({"executables": review_executables_at(&declaration, "/usr/bin")});
        renamed["executables"][0]["name"] = json!("false");
        assert!(verify_executables(&declaration, &renamed).is_err());
    }

    // User report: after a Spel CLI update, vis-spel did not load and the doctor only said
    // "The extension snapshot changed or exceeds its limits."
    #[cfg(unix)]
    #[test]
    fn a_changed_program_names_itself_and_the_review_step() {
        let declaration =
            json!({"permissions":{"executables":{"true":{"reason":"Check review."}}}});
        let mut receipt = json!({"executables": review_executables_at(&declaration, "/usr/bin")});
        receipt["executables"][0]["sha256"] = json!("0".repeat(64));
        let error = verify_executables(&declaration, &receipt)
            .unwrap_err()
            .to_string();
        assert!(error.contains("Host program \"true\" changed"), "{error}");
        assert!(error.contains("/usr/bin/true"), "{error}");
        assert!(error.contains("vis-agent extension update"), "{error}");
    }

    #[test]
    fn the_review_warns_about_programs_outside_the_jail_and_the_user_home() {
        let row = json!({"name":"spel","path":"/bin/spel","sha256":"ab","size":3,"reason":"Drive a browser.",
            "jail":false,"home":"user","env":["SPEL_X"],"files":[],"display":true,"background":true});
        let text = describe(&row);
        assert!(
            text.contains("WARNING: runs outside the jail") && text.contains("not sandboxed"),
            "{text}"
        );
        assert!(text.contains("WARNING: home is your real home"), "{text}");
        assert!(
            text.contains("env: SPEL_X") && text.contains("network: none"),
            "{text}"
        );
        assert!(text.contains("display: yes, background: yes"), "{text}");
        let jailed = json!({"name":"t","path":"/t","sha256":"ab","size":1,"reason":"r","jail":true,
            "home":"private","env":[],"files":[{"path":"${root}","mode":"read","reason":"Read code."}],
            "network":["*"],"display":false,"background":false});
        let text = describe(&jailed);
        assert!(
            !text.contains("WARNING") && text.contains("network: every host"),
            "{text}"
        );
        assert!(text.contains("read ${root} (Read code.)"), "{text}");
    }

    #[cfg(unix)]
    fn review_executables_at(declaration: &Value, dir: &str) -> Vec<Value> {
        permissions(declaration)
            .unwrap()
            .into_iter()
            .map(|(name, permission)| {
                let pin = executable_pin(&Path::new(dir).join(&name)).unwrap();
                serde_json::to_value(Program::new(&name, pin, permission)).unwrap()
            })
            .collect()
    }
}
