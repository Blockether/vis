//! Resolve static grant paths before the worker starts.

use super::super::{bad, expand};
use crate::server::Canonical;
use serde_json::Value;
use std::{
    io,
    path::{Component, Path},
};
use vis_policy::{Policy, extension_grant_permitted};

/// The session root in a grant path. Packages released before the rename
/// of the session workspace to the session root use `${workspace}`.
const ROOTS: [&str; 2] = ["${root}", "${workspace}"];

/// The part of a grant path after the session root, or None.
pub(in super::super) fn root_tail(path: &Path) -> Option<&Path> {
    ROOTS.iter().find_map(|root| path.strip_prefix(root).ok())
}

/// The package state directory in a host program grant. The gateway keeps the
/// program's private directories in its `host` subdirectory.
const STATE: &str = "${state}";

/// The part of a grant path after the package state directory, or None.
fn state_tail(path: &Path) -> Option<&Path> {
    path.strip_prefix(STATE).ok()
}

/// True when the grant path is the session root itself.
pub(in super::super) fn is_root(path: &str) -> bool {
    ROOTS.contains(&path)
}

/// The file permissions of the extension worker itself.
pub(in super::super) fn rows(declaration: &Value) -> io::Result<&[Value]> {
    let rows = list(declaration.get("permissions").and_then(|p| p.get("files")))?;
    if rows.iter().any(|row| {
        row["path"]
            .as_str()
            .map(Path::new)
            .and_then(state_tail)
            .is_some()
    }) {
        return Err(bad(
            "Only a host program grant can name ${state}. The worker already owns its state directory.",
        ));
    }
    Ok(rows)
}

/// Check a list of file permission rows: path, mode and reason.
pub(in crate::host::extensions) fn list(value: Option<&Value>) -> io::Result<&[Value]> {
    let Some(value) = value else {
        return Ok(&[]);
    };
    let rows = value
        .as_array()
        .ok_or_else(|| bad("Use a list of filesystem grants."))?;
    for row in rows {
        let map = row
            .as_object()
            .filter(|row| row.len() == 3)
            .ok_or_else(invalid)?;
        let path = map
            .get("path")
            .and_then(Value::as_str)
            .filter(|p| !p.trim().is_empty())
            .ok_or_else(invalid)?;
        let path = Path::new(path);
        if !path.is_absolute()
            && !path.starts_with("~")
            && root_tail(path).is_none()
            && state_tail(path).is_none()
        {
            return Err(invalid());
        }
        if map
            .get("reason")
            .and_then(Value::as_str)
            .is_none_or(|s| s.trim().is_empty())
            || !matches!(
                map.get("mode").and_then(Value::as_str),
                Some("read" | "read_write")
            )
        {
            return Err(invalid());
        }
    }
    Ok(rows)
}

fn invalid() -> io::Error {
    bad(
        "Give an absolute path, or one that starts with ~, ${root} or ${state}, a mode of read or read_write, and a reason for each filesystem grant.",
    )
}

/// Check the grants that a worker bound. A grant that the package declared
/// repeats a reviewed row. With `host_paths`, an installed and approved package
/// can also grant a host path that depends on the host, such as a toolchain or
/// a cache, as the manual says. A session root grant must always be declared.
/// Returns the undeclared host grants.
pub(super) fn check_bound(
    declaration: &Value,
    requests: &[vis_guest::runtime::Object],
    host_paths: bool,
) -> io::Result<Vec<Value>> {
    if requests.is_empty() {
        return Ok(Vec::new());
    }
    let declared = rows(declaration)?;
    let mut host = Vec::new();
    for request in requests {
        let reason = request.get("reason").and_then(Value::as_str);
        let path = request.get("path");
        let mode = request.get("mode");
        if request.len() != 3 || reason.is_none_or(|value| value.trim().is_empty()) {
            return Err(undeclared());
        }
        let repeated = declared.iter().any(|row| {
            row.get("path") == path
                && row.get("mode") == mode
                && (!path.and_then(Value::as_str).is_some_and(is_root)
                    || row["reason"].as_str() == reason)
        });
        if repeated {
            continue;
        }
        let row = Value::Object(request.clone());
        let rooted = path.and_then(Value::as_str).is_some_and(|path| {
            root_tail(Path::new(path)).is_none() && state_tail(Path::new(path)).is_none()
        });
        if !host_paths || !rooted || list(Some(&serde_json::json!([&row]))).is_err() {
            return Err(undeclared());
        }
        host.push(row);
    }
    Ok(host)
}

fn undeclared() -> io::Error {
    bad("Declare every runtime filesystem grant before review.")
}

/// Resolve the host grants of an approved package for its jailed children.
/// A path that does not exist yet resolves through its parent. A grant cannot
/// cover the root, the user home or gateway state.
pub(super) fn host_roots(
    rows: &[Value],
    user: &Path,
    home: &Path,
) -> io::Result<(Vec<String>, Vec<String>)> {
    let (mut read, mut read_write) = (Vec::new(), Vec::new());
    for row in rows {
        let requested = expand(Path::new(row["path"].as_str().ok_or_else(invalid)?), user);
        let resolved = match requested.canonical() {
            Ok(path) => path,
            Err(_) => match (requested.parent(), requested.file_name()) {
                (Some(parent), Some(name)) => parent.canonical()?.join(name),
                _ => return Err(invalid()),
            },
        };
        if !extension_grant_permitted(&resolved, user, home) || resolved.starts_with(home) {
            return Err(bad(
                "A filesystem grant cannot cover the root, the user home or gateway state.",
            ));
        }
        let path = resolved.to_string_lossy().into_owned();
        if row["mode"] == "read" {
            read.push(path);
        } else {
            read_write.push(path);
        }
    }
    Ok((read, read_write))
}

fn add_root(policy: &mut Policy, resolved: std::path::PathBuf, read_only: bool) {
    let roots = if read_only {
        &mut policy.read_only
    } else {
        &mut policy.read_write
    };
    if !roots.contains(&resolved) {
        roots.push(resolved);
    }
}

/// What a grant that covers the root, the user home or gateway state does.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Covering {
    /// The package does not load. Its author must ask for less.
    Refuse,
    /// The package loads without the grant. A built-in package cannot know where
    /// the gateway home is, such as below `~/.local`.
    Skip,
}

/// Resolve the grant rows of a jail. `state` is the package state directory of
/// a host program; a worker has none and cannot use `${state}`.
pub(super) fn policy(
    rows: &[Value],
    root_dir: Option<&Path>,
    state: Option<&Path>,
    user: &Path,
    home: &Path,
) -> io::Result<Policy> {
    policy_with(rows, root_dir, state, user, home, Covering::Refuse)
}

/// [`policy`] with a choice for a grant that covers too much.
pub(super) fn policy_with(
    rows: &[Value],
    root_dir: Option<&Path>,
    state: Option<&Path>,
    user: &Path,
    home: &Path,
    covering: Covering,
) -> io::Result<Policy> {
    let mut policy = Policy {
        enabled: true,
        ..Default::default()
    };
    for row in rows {
        let requested = Path::new(row["path"].as_str().ok_or_else(invalid)?);
        if let Some(tail) = state_tail(requested) {
            let state = state.ok_or_else(|| bad("Only a host program grant can name ${state}."))?;
            let resolved = state_dir(state, tail)?;
            add_root(&mut policy, resolved, row["mode"] == "read");
            continue;
        }
        let workspace_grant = root_tail(requested).is_some();
        let resolved = if let Some(tail) = root_tail(requested) {
            // A scope without a session root, such as the global scope of a reload,
            // has nothing to grant. The package still loads.
            let Some(root_dir) = root_dir else {
                continue;
            };
            let root_dir = root_dir
                .canonical()
                .map_err(crate::host::extensions::approval::at(root_dir))?;
            if tail
                .components()
                .any(|part| !matches!(part, Component::Normal(_)))
            {
                return Err(invalid());
            }
            let path = root_dir.join(tail);
            let path = path
                .canonical()
                .map_err(crate::host::extensions::approval::at(&path))?;
            if !path.starts_with(&root_dir) {
                return Err(bad("A session root grant cannot leave the session root."));
            }
            path
        } else {
            // Landlock grants only existing paths. Resolve a missing folder through
            // its parent and create it below. If the parent is missing, skip the
            // grant so the package can still load.
            let requested = expand(requested, user);
            match requested.canonical() {
                Ok(path) => path,
                Err(error) if error.kind() == io::ErrorKind::NotFound => {
                    match (
                        requested.parent().map(Canonical::canonical),
                        requested.file_name(),
                    ) {
                        (Some(Ok(parent)), Some(name)) => parent.join(name),
                        _ => continue,
                    }
                }
                Err(error) => return Err(error),
            }
        };
        if !extension_grant_permitted(&resolved, user, home) || resolved.starts_with(home) {
            // A session can start in the user home. The package still loads: its
            // jailed worker does not get the session root, and without the jail it
            // runs as the user.
            if workspace_grant || covering == Covering::Skip {
                skipped(&resolved);
                continue;
            }
            return Err(bad(
                "A filesystem grant cannot cover the root, the user home or gateway state.",
            ));
        }
        let read_only = row["mode"] == "read";
        if !read_only && !workspace_grant {
            match std::fs::create_dir(&resolved) {
                Ok(()) => {}
                Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {}
                Err(error) => return Err(error),
            }
        }
        add_root(&mut policy, resolved, read_only);
    }
    Ok(policy)
}

/// Create and resolve a private directory under the package state directory.
/// It cannot be the state directory itself or reach the gateway's `host`
/// directory, which holds the program's home and its host-only call files.
fn state_dir(state: &Path, tail: &Path) -> io::Result<std::path::PathBuf> {
    let mut parts = tail.components();
    let first = parts.next();
    if !tail
        .components()
        .all(|part| matches!(part, Component::Normal(_)))
        || first.is_none_or(|part| part.as_os_str() == "host")
    {
        return Err(bad(
            "A ${state} grant names a subdirectory of the package state, not the state itself or its host directory.",
        ));
    }
    let state = state.canonical()?;
    let path = state.join(tail);
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        std::fs::DirBuilder::new()
            .recursive(true)
            .mode(0o700)
            .create(&path)?;
    }
    #[cfg(not(unix))]
    std::fs::create_dir_all(&path)?;
    let path = path.canonical()?;
    if !path.starts_with(&state) || path.starts_with(state.join("host")) {
        return Err(bad("A ${state} grant cannot leave the package state."));
    }
    Ok(path)
}

/// Tell the gateway log that a session root grant was skipped.
fn skipped(path: &Path) {
    glog!(
        "Skipped the file grant {}: it covers the root, the user home or gateway state.",
        path.display()
    );
}

#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(unix)]
    use crate::server::NativeRandom;
    use serde_json::json;
    #[cfg(unix)]
    use vis_gateway_core::ports::Random;
    use vis_testkit::assert_schema;

    #[test]
    fn a_bind_can_only_repeat_reviewed_permissions() {
        let decl = json!({"permissions":{"files":[{"path":"${root}/note.txt","mode":"read","reason":"Read the note."}]}});
        let mut request =
            json!({"path":"${root}/note.txt","mode":"read","reason":"Read a note for the report."})
                .as_object()
                .unwrap()
                .clone();
        assert_schema("extension", "grant", &Value::Object(request.clone()));
        assert!(check_bound(&decl, std::slice::from_ref(&request), true).is_ok());
        request.insert("mode".into(), json!("read_write"));
        assert!(check_bound(&decl, std::slice::from_ref(&request), true).is_err());
        request.insert("mode".into(), json!("read"));
        request.insert("path".into(), json!("${root}/new.txt"));
        assert!(check_bound(&decl, &[request], true).is_err());
    }

    #[test]
    fn an_approved_package_can_grant_a_host_toolchain_path() {
        let decl = json!({"permissions":{"files":[{"path":"${root}","mode":"read_write","reason":"Fix files."}]}});
        let tool = json!({"path":"/opt/homebrew/bin/uv","mode":"read","reason":"Run uv."})
            .as_object()
            .unwrap()
            .clone();
        let cache = json!({"path":"~/.cache/uv","mode":"read_write","reason":"Share the cache."})
            .as_object()
            .unwrap()
            .clone();
        let host = check_bound(&decl, &[tool.clone(), cache.clone()], true).unwrap();
        assert_eq!(host, [Value::Object(tool.clone()), Value::Object(cache)]);
        // A worker that nobody approved cannot add a path.
        assert!(check_bound(&decl, std::slice::from_ref(&tool), false).is_err());
        let relative = json!({"path":"bin/uv","mode":"read","reason":"Run uv."})
            .as_object()
            .unwrap()
            .clone();
        assert!(check_bound(&decl, &[relative], true).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn a_workspace_grant_in_the_user_home_is_skipped_and_the_package_loads() {
        // User report: vis-lang-clojure did not load in a session whose root is `~`.
        let base =
            std::env::temp_dir().join(format!("vis-home-grant-{}", NativeRandom.uuid().unwrap()));
        let user = base.join("user");
        let home = user.join(".vis");
        let project = user.join("project");
        for path in [&home, &project] {
            std::fs::create_dir_all(path).unwrap();
        }
        let _scratch = super::super::super::Scratch(base);
        let (user, home) = (user.canonical().unwrap(), home.canonical().unwrap());
        let rows = [json!({"path":"${root}","mode":"read_write","reason":"Fix files."})];
        let policy = policy(&rows, Some(&user), None, &user, &home).unwrap();
        assert!(policy.read_write.is_empty());
        let policy = policy_of(&rows, &project, &user, &home);
        assert_eq!(policy.read_write, [project.canonical().unwrap()]);
        // User report: vis-graphify did not load in the global scope of a reload.
        let policy = super::policy(&rows, None, None, &user, &home).unwrap();
        assert!(policy.read_write.is_empty());
        // An explicit host path that covers the user home is still an error.
        let home_grant = [json!({"path":"~","mode":"read","reason":"Read all."})];
        assert!(super::policy(&home_grant, Some(&project), None, &user, &home).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn a_released_package_with_the_old_root_name_loads() {
        // Live report: four released packages declare `${workspace}` and
        // did not load after the rename to `${root}`.
        let base =
            std::env::temp_dir().join(format!("vis-old-root-{}", NativeRandom.uuid().unwrap()));
        let (user, project) = (base.join("user"), base.join("project"));
        let home = user.join(".vis");
        for path in [&home, &project.join("notes")] {
            std::fs::create_dir_all(path).unwrap();
        }
        let _scratch = super::super::super::Scratch(base);
        let (user, home) = (user.canonical().unwrap(), home.canonical().unwrap());
        let declaration = json!({"permissions":{"files":[
            {"path":"${workspace}","mode":"read_write","reason":"Fix files."},
            {"path":"${workspace}/notes","mode":"read","reason":"Read notes."}]}});
        let rows = rows(&declaration).unwrap();
        let policy = policy_of(rows, &project, &user, &home);
        let project = project.canonical().unwrap();
        assert_eq!(policy.read_write, std::slice::from_ref(&project));
        assert_eq!(policy.read_only, [project.join("notes")]);
    }

    #[cfg(unix)]
    fn policy_of(rows: &[Value], root_dir: &Path, user: &Path, home: &Path) -> Policy {
        super::policy(rows, Some(root_dir), None, user, home).unwrap()
    }

    #[cfg(unix)]
    #[test]
    fn a_missing_user_folder_grant_still_loads() {
        let base =
            std::env::temp_dir().join(format!("vis-user-site-{}", NativeRandom.uuid().unwrap()));
        let (user, home) = (base.join("user"), base.join("user/.vis"));
        std::fs::create_dir_all(&home).unwrap();
        let _scratch = super::super::super::Scratch(base);
        let (user, home) = (user.canonical().unwrap(), home.canonical().unwrap());
        let grant = |path: &str| json!({"path":path,"mode":"read_write","reason":"Install tools."});
        let rows = [grant("~/.local"), grant("~/Library/UserSite")];
        let policy = super::policy(&rows, None, None, &user, &home).unwrap();
        // Landlock grants only existing paths, so the approved folder is created.
        assert_eq!(policy.read_write, [user.join(".local")]);
        assert!(user.join(".local").is_dir());
        assert!(!user.join("Library").exists());
    }

    #[cfg(unix)]
    #[test]
    fn host_grants_resolve_outside_the_home_and_state() {
        let base =
            std::env::temp_dir().join(format!("vis-host-grant-{}", NativeRandom.uuid().unwrap()));
        let user = base.join("user");
        let home = user.join("state");
        let tools = base.join("tools");
        for path in [&home, &tools, &user.join("cache")] {
            std::fs::create_dir_all(path).unwrap();
        }
        let _scratch = super::super::super::Scratch(base);
        let (user, home) = (user.canonical().unwrap(), home.canonical().unwrap());
        let grant = |path: String, mode| json!({"path":path,"mode":mode,"reason":"Run the tool."});
        let (read, read_write) = host_roots(
            &[
                grant(tools.to_string_lossy().into_owned(), "read"),
                grant("~/cache/uv".into(), "read_write"),
            ],
            &user,
            &home,
        )
        .unwrap();
        assert_eq!(read, [tools.canonical().unwrap().to_string_lossy()]);
        assert_eq!(read_write, [user.join("cache/uv").to_string_lossy()]);
        for path in ["~", "~/state/x", "/"] {
            assert!(
                host_roots(&[grant(path.into(), "read")], &user, &home).is_err(),
                "{path}"
            );
        }
    }

    #[cfg(unix)]
    #[test]
    fn grant_paths_do_not_expand_past_the_reviewed_roots() {
        let base =
            std::env::temp_dir().join(format!("vis-grant-test-{}", NativeRandom.uuid().unwrap()));
        let user = base.join("user");
        let home = user.join("state");
        let root_dir = base.join("work");
        for path in [
            home.join("extension-approvals"),
            user.join("cache"),
            root_dir.join("data"),
        ] {
            std::fs::create_dir_all(path).unwrap();
        }
        let _scratch = super::super::super::Scratch(base);
        let grant = |path, mode| json!({"path":path,"mode":mode,"reason":"Read the example data."});
        let declaration = json!({"permissions":{"files":[grant("~/cache", "read_write"), grant("${root}/data", "read")]}});
        let checked = rows(&declaration).unwrap();
        for row in checked {
            assert_schema("extension", "grant", row);
        }
        let applied = policy(
            checked,
            Some(&root_dir),
            None,
            &user.canonical().unwrap(),
            &home.canonical().unwrap(),
        )
        .unwrap();
        assert_eq!(
            applied.read_write,
            [user.join("cache").canonical().unwrap()]
        );
        assert_eq!(
            applied.read_only,
            [root_dir.join("data").canonical().unwrap()]
        );
        std::os::unix::fs::symlink(&home, root_dir.join("outside")).unwrap();
        for path in [
            "/",
            "~",
            "~/state",
            "~/state/extension-approvals",
            "${root}/outside",
            "${root}/../user",
        ] {
            let row = grant(path, "read");
            assert!(
                policy(
                    &[row],
                    Some(&root_dir),
                    None,
                    &user.canonical().unwrap(),
                    &home.canonical().unwrap()
                )
                .is_err(),
                "{path}"
            );
        }
        // Without a session root, only the host grant applies.
        let bare = policy(checked, None, None, &user, &home).unwrap();
        assert_eq!(bare.read_write.len(), 1);
        assert!(bare.read_only.is_empty());
        assert!(
            rows(&json!({"permissions":{"files":[{"path":"/tmp","mode":"read","reason":""}]}}))
                .is_err()
        );
    }

    // User report: spel profiles failed with EPERM, because the jailed program
    // could not reach the profile directory in the package state.
    #[cfg(unix)]
    #[test]
    fn state_grants_open_a_private_subdirectory_of_the_package_state() {
        use std::os::unix::fs::PermissionsExt;
        let base =
            std::env::temp_dir().join(format!("vis-state-grant-{}", NativeRandom.uuid().unwrap()));
        let user = base.join("user");
        let home = user.join(".vis");
        let state = home.join("extension-state/pkg");
        std::fs::create_dir_all(state.join("host/spel/io")).unwrap();
        let _scratch = super::super::super::Scratch(base);
        let (user, home, state) = (
            user.canonical().unwrap(),
            home.canonical().unwrap(),
            state.canonical().unwrap(),
        );
        let grant = |path: &str| json!({"path":path,"mode":"read_write","reason":"Keep profiles."});
        let declared = json!({"permissions":{"files":[grant("${state}/spel/profiles")]}});
        assert!(
            rows(&declared).is_err(),
            "a worker grant cannot name ${{state}}"
        );
        let rows = [grant("${state}/spel/profiles")];
        assert!(list(Some(&json!(rows))).is_ok());
        let applied = policy(&rows, None, Some(&state), &user, &home).unwrap();
        let profiles = state.join("spel/profiles");
        assert_eq!(applied.read_write, std::slice::from_ref(&profiles));
        let mode = std::fs::metadata(&profiles).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o700);
        assert!(policy(&rows, None, None, &user, &home).is_err());
        std::os::unix::fs::symlink(&user, state.join("out")).unwrap();
        for path in [
            "${state}",
            "${state}/host",
            "${state}/host/spel/io",
            "${state}/../x",
            "${state}/out",
        ] {
            assert!(
                policy(&[grant(path)], None, Some(&state), &user, &home).is_err(),
                "{path}"
            );
        }
    }
}
