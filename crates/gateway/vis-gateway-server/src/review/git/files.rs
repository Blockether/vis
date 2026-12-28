use super::{Repository, checked};
use std::{collections::HashMap, path::Path};
use vis_contract::files::{FileStatus, FileSuggestion};

/// Git is optional. Only decorate files that the file picker already authorized.
pub(crate) fn file_badges(root: &Path, files: &mut [FileSuggestion]) {
    // Git runs outside the jail and follows a `.git` file to any repository.
    #[cfg(feature = "identity-bootstrap")]
    if crate::host::runtime::member::owns(root) {
        return;
    }
    if files.is_empty() {
        return;
    }
    let Some(statuses) = statuses(root, files) else {
        return;
    };
    for file in files {
        if let Some(status) = statuses.get(&file.name) {
            file.status = *status;
        }
    }
}

fn statuses(root: &Path, files: &[FileSuggestion]) -> Option<HashMap<String, FileStatus>> {
    let mut repo = Repository::find(root).ok()??;
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .ok()?;
    repo.prepare(root, &runtime).ok()?;
    let git = repo.git(root, &runtime);
    let mut args = vec![
        "--no-optional-locks",
        "status",
        "--porcelain",
        "-z",
        "--no-renames",
        "--ignored=matching",
        "--untracked-files=normal",
        "--ignore-submodules=all",
        "--",
    ];
    args.extend(files.iter().map(|file| file.name.as_str()));
    let bytes = checked(git.run(&args).ok()?, "Git status").ok()?;
    let mut statuses = HashMap::new();
    for record in bytes.split(|byte| *byte == 0) {
        let [x, y, b' ', name @ ..] = record else {
            continue;
        };
        let status = match (*x, *y) {
            (b'?', b'?') => FileStatus::Untracked,
            (b'!', b'!') => FileStatus::Ignored,
            (b'U', _) | (_, b'U') | (b'A', b'A') | (b'D', b'D') => FileStatus::Conflicted,
            (b'A', _) => FileStatus::Added,
            (_, b'D') | (b'D', _) => continue,
            _ => FileStatus::Modified,
        };
        let Ok(name) = std::str::from_utf8(name) else {
            continue;
        };
        let full = git.top().join(name);
        let Ok(relative) = full.strip_prefix(root) else {
            continue;
        };
        let mut path = relative.to_str()?.to_owned();
        #[cfg(windows)]
        {
            path = path.replace('\\', "/");
        }
        if name.ends_with('/') && !path.ends_with('/') {
            path.push('/');
        }
        statuses.insert(path, status);
    }
    Some(statuses)
}
