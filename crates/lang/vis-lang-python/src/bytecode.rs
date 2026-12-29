//! Compiled source files, kept between the test runs of one session.
//!
//! Without them each run compiles the project and all its packages again.
//! A run moves the folder into its own workspace and back, so runs at the same
//! time never share it. It holds code that a run executes, so sessions do not share
//! it either.

use std::{
    path::{Path, PathBuf},
    time::{Duration, SystemTime, UNIX_EPOCH},
};
use vis_lang::fs::PathExt as _;

/// The variable with the folder of the compiled files.
pub(crate) const FOLDER: &str = "PYTHONPYCACHEPREFIX";
/// The variable that stops the writing of compiled files.
pub(crate) const REFUSED: &str = "PYTHONDONTWRITEBYTECODE";

/// The compiled files that one run reads and writes.
pub(crate) struct Bytecode {
    kept: PathBuf,
    used: PathBuf,
    started: SystemTime,
}

impl Bytecode {
    /// Take the folder from the scratch of the session for a run in `workspace`.
    /// Vis removes the temporary folder of a call when the call ends.
    pub(crate) fn take(session: &Path, workspace: &Path) -> Self {
        let taken = Self {
            kept: session.join("bytecode"),
            used: workspace.join("bytecode"),
            started: SystemTime::now(),
        };
        // Without earlier files the run is slower, not wrong.
        vis_lang::fs::rename(&taken.kept, &taken.used).ok();
        taken
    }

    /// The folder for [`FOLDER`].
    pub(crate) fn path(&self) -> &Path {
        &self.used
    }

    /// Give the folder back after a run that ended.
    pub(crate) fn keep(self) {
        if remove_unsettled(&self.used, self.started).is_ok() {
            vis_lang::fs::rename(&self.used, &self.kept).ok();
        }
    }
}

/// Remove each file that a run since `started` compiled from a source as new as the run.
///
/// The interpreter compares the size of a source and its time in whole seconds. A later edit
/// in the same second can look unchanged. One second more covers a coarse file clock.
/// Nobody edits installed packages between two runs, so the walk skips them.
fn remove_unsettled(directory: &Path, started: SystemTime) -> std::io::Result<()> {
    let recent = started - Duration::from_secs(1);
    let seconds = recent
        .duration_since(UNIX_EPOCH)
        .map_or(0, |since| since.as_secs());
    let mut pending = vec![directory.to_owned()];
    while let Some(folder) = pending.pop() {
        for entry in vis_lang::fs::read_dir(&folder)? {
            let path = entry?.path();
            let meta = path.link_meta()?;
            if meta.is_dir() {
                if !path.ends_with("site-packages") {
                    pending.push(path);
                }
            } else if meta.modified()? >= recent
                && source_seconds(&vis_lang::fs::read(&path)?).is_none_or(|at| at >= seconds)
            {
                vis_lang::fs::remove_file(&path)?;
            }
        }
    }
    Ok(())
}

/// The time of the source that a compiled file names. `None` for another file.
fn source_seconds(compiled: &[u8]) -> Option<u64> {
    let word = |at: usize| -> Option<u32> {
        let bytes = compiled.get(at..at.checked_add(4)?)?;
        Some(u32::from_le_bytes(bytes.try_into().ok()?))
    };
    // Flags other than zero mean that the interpreter compares a hash.
    (word(4)? == 0).then(|| word(8).map(u64::from)).flatten()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::process::Command;

    struct Scratch(PathBuf);

    impl Drop for Scratch {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    fn scratch(name: &str) -> Scratch {
        let dir = std::env::temp_dir().join(format!("vis-py-code-{name}-{}", std::process::id()));
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(&dir).unwrap();
        Scratch(std::fs::canonicalize(&dir).unwrap())
    }

    fn compiled(path: &Path, source: SystemTime) {
        let seconds = source.duration_since(UNIX_EPOCH).unwrap().as_secs();
        let mut bytes = vec![0; 16];
        bytes[8..12].copy_from_slice(&u32::try_from(seconds).unwrap().to_le_bytes());
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, bytes).unwrap();
    }

    #[test]
    fn the_next_run_gets_the_compiled_files_and_a_run_beside_it_does_not() {
        let root = scratch("take");
        let workspaces = ["one", "two", "three"].map(|name| root.0.join(name));
        for workspace in &workspaces {
            std::fs::create_dir(workspace).unwrap();
        }
        let old = SystemTime::now() - Duration::from_secs(60);
        let first = Bytecode::take(&root.0, &workspaces[0]);
        compiled(&first.path().join("project/a.pyc"), old);
        first.keep();
        let second = Bytecode::take(&root.0, &workspaces[1]);
        assert!(second.path().join("project/a.pyc").is_file());
        assert!(!Bytecode::take(&root.0, &workspaces[2]).path().exists());
    }

    #[test]
    fn a_file_compiled_from_a_fresh_edit_is_compiled_again() {
        let root = scratch("fresh");
        let now = SystemTime::now();
        let old = now - Duration::from_secs(60);
        let (fresh, settled) = (root.0.join("p/fresh.pyc"), root.0.join("p/settled.pyc"));
        let package = root.0.join("lib/site-packages/dep.pyc");
        compiled(&fresh, now);
        compiled(&settled, old);
        compiled(&package, now);
        remove_unsettled(&root.0, now).unwrap();
        assert!(!fresh.exists());
        assert!(settled.exists() && package.exists());
    }

    /// Two edits of the same size in one second must both reach the interpreter.
    #[test]
    fn each_of_two_edits_in_one_second_runs() {
        let Some(program) = ["python3", "python"].into_iter().find(|name| {
            let run = Command::new(name).arg("--version").output();
            run.is_ok_and(|done| done.status.success())
        }) else {
            return;
        };
        let root = scratch("edits");
        let source = root.0.join("answer.py");
        let run = |step: usize| {
            let workspace = root.0.join(format!("run-{step}"));
            std::fs::create_dir(&workspace).unwrap();
            std::fs::write(&source, format!("print({step})\n")).unwrap();
            let bytecode = Bytecode::take(&root.0, &workspace);
            let done = Command::new(program)
                .args(["-c", "import answer"])
                .current_dir(&root.0)
                .env(FOLDER, bytecode.path())
                .env_remove(REFUSED)
                .output()
                .unwrap();
            bytecode.keep();
            String::from_utf8(done.stdout).unwrap().trim().to_owned()
        };
        assert_eq!([1, 2, 3, 4].map(run), ["1", "2", "3", "4"]);
    }
}
