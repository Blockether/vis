use serde_json::{Value, json};
use std::{
    io,
    path::Path,
    process::{Command, Output, Stdio},
};
use vis_core::ApiError;

fn git(root: &Path, args: &[&str]) -> io::Result<Output> {
    let mut command = Command::new("git");
    for (name, _) in std::env::vars_os() {
        if name.to_string_lossy().starts_with("GIT_") {
            command.env_remove(name);
        }
    }
    let null = if cfg!(windows) { "NUL" } else { "/dev/null" };
    command
        .current_dir(root)
        .env("GIT_CONFIG_NOSYSTEM", "1")
        .env("GIT_CONFIG_GLOBAL", null)
        .env("GIT_TERMINAL_PROMPT", "0")
        .env("LC_ALL", "C")
        .args([
            "-c",
            "core.fsmonitor=false",
            "-c",
            "submodule.recurse=false",
        ])
        .arg("-c")
        .arg(format!("core.hooksPath={null}"))
        .args(args)
        .stdin(Stdio::null())
        .output()
}

pub(crate) fn workspace_files(root: &Path) -> Option<Vec<String>> {
    let output = git(
        root,
        &[
            "--no-optional-locks",
            "ls-files",
            "-z",
            "--cached",
            "--others",
            "--exclude-standard",
        ],
    )
    .ok()?;
    output.status.success().then(|| {
        String::from_utf8_lossy(&output.stdout)
            .split('\0')
            .filter(|name| !name.trim().is_empty() && !name.contains('\n'))
            .map(|name| root.join(name).to_string_lossy().into_owned())
            .collect()
    })
}

fn list(root: &Path) -> Option<(Option<String>, Vec<String>)> {
    let response = git(
        root,
        &[
            "for-each-ref",
            "--sort=-committerdate",
            "--format=%(refname)",
            "refs/heads",
        ],
    )
    .ok()?;
    if !response.status.success() {
        return None;
    }
    let rows = String::from_utf8_lossy(&response.stdout)
        .lines()
        .filter_map(|line| line.strip_prefix("refs/heads/"))
        .map(str::to_owned)
        .collect();
    let head = git(root, &["symbolic-ref", "--quiet", "HEAD"])
        .ok()
        .filter(|x| x.status.success())
        .and_then(|x| {
            String::from_utf8_lossy(&x.stdout)
                .trim()
                .strip_prefix("refs/heads/")
                .map(str::to_owned)
        });
    Some((head, rows))
}

pub(super) fn branches(root: &Path, branch: Option<&str>) -> Result<Value, ApiError> {
    let known = list(root);
    let Some(branch) = branch else {
        let (head, rows) = known.unwrap_or_default();
        return Ok(json!({"branch":head,"branches":rows}));
    };
    let (_, rows) = known.ok_or_else(|| {
        ApiError::new(
            409,
            "not-a-repository",
            "The session workspace is not a git repository.",
        )
    })?;
    if !rows.iter().any(|name| name == branch) || branch.starts_with('-') || branch == "@{-1}" {
        return Err(ApiError::new(
            400,
            "unknown-branch",
            format!("No local branch named {branch}."),
        ));
    }
    let failure = |msg: &str| ApiError::new(409, "branch-switch-failed", msg);
    // Checkout may execute repository-configured filters. Refuse them instead.
    let config = git(
        root,
        &[
            "config",
            "--includes",
            "--name-only",
            "--get-regexp",
            "^(filter[.]|core[.]sshcommand$)",
        ],
    )
    .map_err(|_| failure("Cannot check repository configuration."))?;
    if config.status.code() != Some(1) {
        return Err(failure(
            "Cannot switch branches in a repository with external filters.",
        ));
    }
    let result = git(root, &["switch", "--no-guess", "--", branch])
        .map_err(|_| failure("git switch failed."))?;
    if !result.status.success() {
        let output = String::from_utf8_lossy(&result.stderr);
        let message = output.trim();
        return Err(failure(if message.is_empty() {
            "git switch failed."
        } else {
            message
        }));
    }
    let (head, rows) = list(root).unwrap_or_default();
    Ok(json!({"branch":head,"branches":rows}))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn branch_list_and_switch_in_disposable_repository() {
        use crate::server::NativeRandom;
        use vis_core::ports::Random;
        let dir =
            std::env::temp_dir().join(format!("vis-branch-test-{}", NativeRandom.uuid().unwrap()));
        std::fs::create_dir(&dir).unwrap();
        struct Clean(std::path::PathBuf);
        impl Drop for Clean {
            fn drop(&mut self) {
                let _ = std::fs::remove_dir_all(&self.0);
            }
        }
        let cleanup = Clean(dir);
        let root = cleanup.0.as_path();
        assert_eq!(
            branches(root, None).unwrap(),
            json!({"branch":null,"branches":[]})
        );
        for args in [
            &["init", "-b", "trunk"][..],
            &[
                "-c",
                "user.name=Test",
                "-c",
                "user.email=test@example.invalid",
                "commit",
                "--allow-empty",
                "-m",
                "seed",
            ],
            &["branch", "topic"],
        ] {
            let out = git(root, args).unwrap();
            assert!(
                out.status.success(),
                "{}",
                String::from_utf8_lossy(&out.stderr)
            );
        }
        std::fs::write(root.join("tracked"), "").unwrap();
        std::fs::write(root.join("untracked space"), "").unwrap();
        std::fs::write(root.join("ignored"), "").unwrap();
        std::fs::write(root.join(".git/info/exclude"), "ignored\n").unwrap();
        assert!(
            git(root, &["add", "--", "tracked"])
                .unwrap()
                .status
                .success()
        );
        let files = workspace_files(root).unwrap();
        assert_eq!(
            files,
            ["untracked space", "tracked"]
                .map(|name| root.join(name).to_string_lossy().into_owned())
        );
        vis_testkit::assert_schema(
            "extension-host",
            "workspace-files_service",
            &json!({"payload":null,"result":files}),
        );
        assert_eq!(branches(root, None).unwrap()["branch"], "trunk");
        assert_eq!(branches(root, Some("topic")).unwrap()["branch"], "topic");
        assert!(branches(root, Some("absent")).is_err());
        assert!(
            git(root, &["config", "filter.local.clean", "false"])
                .unwrap()
                .status
                .success()
        );
        assert!(branches(root, Some("trunk")).is_err());
    }
}
