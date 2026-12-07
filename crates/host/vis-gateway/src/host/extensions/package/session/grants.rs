//! Resolve static grant paths before the worker starts.

use super::super::{bad, expand};
use crate::server::Canonical;
use serde_json::Value;
use std::{
    io,
    path::{Component, Path},
};
use vis_policy::{Policy, extension_grant_permitted};

pub(in super::super) fn rows(declaration: &Value) -> io::Result<&[Value]> {
    let Some(value) = declaration.get("grants") else {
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
        if !path.is_absolute() && !path.starts_with("~") && !path.starts_with("${workspace}") {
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
        "Give an absolute or rooted path, a mode of read or read_write, and a reason for each filesystem grant.",
    )
}

pub(super) fn check_bound(
    declaration: &Value,
    requests: &[vis_guest::runtime::Object],
) -> io::Result<()> {
    if requests.is_empty() {
        return Ok(());
    }
    let declared = rows(declaration)?;
    for request in requests {
        let reason = request.get("reason").and_then(Value::as_str);
        let path = request.get("path");
        let mode = request.get("mode");
        if request.len() != 3
            || reason.is_none_or(|value| value.trim().is_empty())
            || !declared.iter().any(|row| {
                row.get("path") == path
                    && row.get("mode") == mode
                    && (path.and_then(Value::as_str) != Some("${workspace}")
                        || row["reason"].as_str() == reason)
            })
        {
            return Err(bad("Declare every runtime filesystem grant before review."));
        }
    }
    Ok(())
}

pub(super) fn policy(
    rows: &[Value],
    workspace: Option<&Path>,
    user: &Path,
    home: &Path,
) -> io::Result<Policy> {
    let mut policy = Policy {
        enabled: true,
        ..Default::default()
    };
    for row in rows {
        let requested = Path::new(row["path"].as_str().ok_or_else(invalid)?);
        let resolved = if let Ok(tail) = requested.strip_prefix("${workspace}") {
            let workspace = workspace
                .ok_or_else(|| bad("A workspace grant requires a session workspace."))?
                .canonical()?;
            if tail
                .components()
                .any(|part| !matches!(part, Component::Normal(_)))
            {
                return Err(invalid());
            }
            let path = workspace.join(tail).canonical()?;
            if !path.starts_with(&workspace) {
                return Err(bad("A workspace grant cannot leave the workspace."));
            }
            path
        } else {
            expand(requested, user).canonical()?
        };
        if !extension_grant_permitted(&resolved, user, home) || resolved.starts_with(home) {
            return Err(bad(
                "A filesystem grant cannot cover the root, the user home or gateway state.",
            ));
        }
        let roots = if row["mode"] == "read" {
            &mut policy.read_only
        } else {
            &mut policy.read_write
        };
        if !roots.contains(&resolved) {
            roots.push(resolved);
        }
    }
    Ok(policy)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(unix)]
    use crate::server::NativeRandom;
    use serde_json::json;
    #[cfg(unix)]
    use vis_core::ports::Random;
    use vis_testkit::assert_schema;

    #[test]
    fn a_bind_can_only_repeat_reviewed_permissions() {
        let decl = json!({"grants":[{"path":"${workspace}/note.txt","mode":"read","reason":"Read the note."}]});
        let mut request = json!({"path":"${workspace}/note.txt","mode":"read","reason":"Read a note for the report."})
            .as_object().unwrap().clone();
        assert_schema("extension", "grant", &Value::Object(request.clone()));
        assert!(check_bound(&decl, std::slice::from_ref(&request)).is_ok());
        request.insert("mode".into(), json!("read_write"));
        assert!(check_bound(&decl, std::slice::from_ref(&request)).is_err());
        request.insert("mode".into(), json!("read"));
        request.insert("path".into(), json!("${workspace}/new.txt"));
        assert!(check_bound(&decl, &[request]).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn grant_paths_do_not_expand_past_the_reviewed_roots() {
        let base =
            std::env::temp_dir().join(format!("vis-grant-test-{}", NativeRandom.uuid().unwrap()));
        let user = base.join("user");
        let home = user.join("state");
        let workspace = base.join("work");
        for path in [
            home.join("extension-approvals"),
            user.join("cache"),
            workspace.join("data"),
        ] {
            std::fs::create_dir_all(path).unwrap();
        }
        let _scratch = super::super::super::Scratch(base);
        let grant = |path, mode| json!({"path":path,"mode":mode,"reason":"Read the example data."});
        let declaration =
            json!({"grants":[grant("~/cache", "read_write"), grant("${workspace}/data", "read")]});
        let checked = rows(&declaration).unwrap();
        for row in checked {
            assert_schema("extension", "grant", row);
        }
        let applied = policy(
            checked,
            Some(&workspace),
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
            [workspace.join("data").canonical().unwrap()]
        );
        std::os::unix::fs::symlink(&home, workspace.join("outside")).unwrap();
        for path in [
            "/",
            "~",
            "~/state",
            "~/state/extension-approvals",
            "${workspace}/outside",
            "${workspace}/../user",
        ] {
            let row = grant(path, "read");
            assert!(
                policy(
                    &[row],
                    Some(&workspace),
                    &user.canonical().unwrap(),
                    &home.canonical().unwrap()
                )
                .is_err(),
                "{path}"
            );
        }
        assert!(policy(checked, None, &user, &home).is_err());
        assert!(rows(&json!({"grants":[{"path":"/tmp","mode":"read","reason":""}]})).is_err());
    }
}
