use std::{
    io,
    path::Path,
    process::{Command, Output, Stdio},
};
use vis_contract::env::Var;

fn git(root: &Path, args: &[&str]) -> io::Result<Output> {
    vis_gateway_core::host_helpers::require()?;
    let mut command = Command::new("git");
    for (name, _) in vis_contract::env::all() {
        if name.to_string_lossy().starts_with("GIT_") {
            command.env_remove(name);
        }
    }
    let null = if cfg!(windows) { "NUL" } else { "/dev/null" };
    command
        .current_dir(root)
        .env(Var::GitConfigNoSystem, "1")
        .env(Var::GitConfigGlobal, null)
        .env(Var::GitTerminalPrompt, "0")
        .env(Var::LcAll, "C")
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

#[cfg(all(test, unix))]
#[test]
fn identity_blocks_git() {
    if !crate::login_env::tests::is_own_process(std::thread::current().name().unwrap()) {
        return;
    }
    vis_gateway_core::host_helpers::disable();
    let error = git(Path::new("/"), &["--version"]).unwrap_err();
    assert_eq!(error.kind(), io::ErrorKind::PermissionDenied);
}

pub(crate) fn vc_files(root: &Path) -> Option<Vec<String>> {
    // Git runs outside the jail and follows a `.git` file to any repository.
    #[cfg(feature = "identity-bootstrap")]
    if crate::host::runtime::member::owns(root) {
        return None;
    }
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

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn vc_files_in_disposable_repository() {
        use crate::server::NativeRandom;
        use vis_gateway_core::ports::Random;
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
        let files = vc_files(root).unwrap();
        assert_eq!(
            files,
            ["untracked space", "tracked"]
                .map(|name| root.join(name).to_string_lossy().into_owned())
        );
        vis_testkit::assert_schema(
            "extension-host",
            "vc-files_service",
            &json!({"payload":null,"result":files}),
        );
    }

    /// A `.git` file of a member can name a repository outside the project.
    #[cfg(feature = "identity-bootstrap")]
    #[test]
    fn git_never_reads_the_project_of_a_member() {
        let (_, home) = crate::host::runtime::scratch::create("vis-member-git-").unwrap();
        let area = home.join("personal");
        let files = area.join("bob/files");
        std::fs::create_dir_all(&files).unwrap();
        let made = std::process::Command::new("git")
            .args(["init", "-q"])
            .arg(&files)
            .status();
        assert!(made.unwrap().success());
        std::fs::write(files.join("note.md"), "x").unwrap();
        let before = vc_files(&files);
        crate::host::runtime::member::reserve(&area).unwrap();
        let after = vc_files(&files);
        std::fs::remove_dir_all(&home).unwrap();
        assert_eq!(before.map(|files| files.len()), Some(1));
        assert_eq!(after, None);
    }
}
