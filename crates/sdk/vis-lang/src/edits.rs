//! What a formatter changes in files, and the one way to write it.
use std::{io, path::PathBuf};

use vis_extension::{Error, Result};

use crate::{FormatResult, line_changes};

/// One file, the text that a formatter read and the text to write.
#[derive(Debug)]
pub struct FileEdit {
    /// The name of the file in the answer.
    pub name: String,
    /// The real path, without symbolic links.
    pub path: PathBuf,
    pub before: String,
    pub after: String,
}

impl FileEdit {
    #[must_use]
    pub fn is_change(&self) -> bool {
        self.before != self.after
    }

    /// Whether the file still is what the formatter read.
    fn is_current(&self) -> io::Result<bool> {
        Ok(crate::fs::canonicalize(&self.path)? == self.path
            && crate::fs::read_to_string(&self.path)? == self.before)
    }
}

/// Report `edits` in `result`, and write the changed files unless `dry`.
///
/// # Errors
/// A file changed after the formatter read it: then no file is written. Or a file cannot be
/// read or written.
pub fn apply_edits(edits: &[FileEdit], dry: bool, result: &mut FormatResult) -> Result<()> {
    let changes = || edits.iter().filter(|edit| edit.is_change());
    if !dry {
        for edit in changes() {
            if !edit.is_current()? {
                let name = &edit.name;
                let message =
                    format!("{name} changed while its formatter ran. No file was written.");
                return Err(Error::fault("file-changed", message, None));
            }
        }
        for edit in changes() {
            crate::fs::write(&edit.path, &edit.after)?;
            result.is_written = true;
        }
    }
    for edit in edits {
        count_lines(result, &edit.before, &edit.after);
        let names = if edit.is_change() {
            &mut result.changed
        } else {
            &mut result.unchanged
        };
        names.push(edit.name.clone());
    }
    Ok(())
}

/// Add the lines between `before` and `after` to the counts of `result`.
pub fn count_lines(result: &mut FormatResult, before: &str, after: &str) {
    let (added, removed) = line_changes(before, after);
    result.lines_added = result.lines_added.saturating_add(added);
    result.lines_removed = result.lines_removed.saturating_add(removed);
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Files(PathBuf);

    impl Files {
        fn new(name: &str) -> Self {
            let path =
                std::env::temp_dir().join(format!("vis-edits-{name}-{}", std::process::id()));
            std::fs::create_dir_all(&path).unwrap();
            Self(path.canonicalize().unwrap())
        }

        fn edit(&self, name: &str, before: &str, after: &str) -> FileEdit {
            let path = self.0.join(name);
            std::fs::write(&path, before).unwrap();
            FileEdit {
                name: name.into(),
                path,
                before: before.into(),
                after: after.into(),
            }
        }

        fn text(&self, name: &str) -> String {
            std::fs::read_to_string(self.0.join(name)).unwrap()
        }
    }

    impl Drop for Files {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    #[test]
    fn a_preview_reports_the_same_and_writes_nothing() {
        let files = Files::new("preview");
        let edits = [
            files.edit("a", "x\ny\n", "x\nz\n"),
            files.edit("b", "k\n", "k\n"),
        ];
        for (dry, text) in [(true, "x\ny\n"), (false, "x\nz\n")] {
            let mut result = FormatResult::default();
            apply_edits(&edits, dry, &mut result).unwrap();
            assert_eq!(
                (&result.changed[..], &result.unchanged[..]),
                (&["a".into()][..], &["b".into()][..])
            );
            assert_eq!((result.lines_added, result.lines_removed), (1, 1));
            assert_eq!(result.is_written, !dry);
            assert_eq!(files.text("a"), text);
        }
    }

    #[test]
    fn a_file_that_changed_meanwhile_stops_every_write() {
        let files = Files::new("race");
        let edits = [files.edit("a", "a\n", "A\n"), files.edit("b", "b\n", "B\n")];
        std::fs::write(&edits[1].path, "mine\n").unwrap();
        let mut result = FormatResult::default();
        let Err(Error::Handler(fault)) = apply_edits(&edits, false, &mut result) else {
            panic!("the write must stop")
        };
        assert_eq!(fault.code, "file-changed");
        assert!(fault.message.starts_with("b changed"));
        assert_eq!(
            (files.text("a").as_str(), files.text("b").as_str()),
            ("a\n", "mine\n")
        );
        assert_eq!(result, FormatResult::default());
    }

    #[cfg(unix)]
    #[test]
    fn a_file_that_became_a_link_is_not_written() {
        let files = Files::new("link");
        let edit = files.edit("a", "a\n", "A\n");
        let other = files.edit("other", "a\n", "a\n");
        std::fs::remove_file(&edit.path).unwrap();
        std::os::unix::fs::symlink(&other.path, &edit.path).unwrap();
        assert!(apply_edits(&[edit], false, &mut FormatResult::default()).is_err());
        assert_eq!(files.text("other"), "a\n");
    }
}
