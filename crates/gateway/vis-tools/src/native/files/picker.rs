use super::*;
use crate::native::index;

impl FileGrant {
    /// Open `path` in the opener `editor` of this host, or in `VIS_FILE_EDITOR`.
    pub(super) fn open_editor(
        &self,
        path: &str,
        editor: Option<&str>,
        line: Option<u64>,
    ) -> FileResult {
        let path = self.path(path, Access::Read, false)?;
        let (_file, expected) = self.read(&path)?;
        index::accessed(&path);
        let failure = || {
            ApiError::new(400, "open-failed", "that file could not be opened")
                .extra("path", json!(path))
        };
        // Do not invoke a shell or run a program supplied by a caller.
        let mut command = match editor {
            Some(id) => openers::command(id, &path, line).ok_or_else(failure)?,
            None => std::process::Command::new(
                std::env::var_os("VIS_FILE_EDITOR")
                    .map(PathBuf::from)
                    .filter(|editor| editor.is_absolute())
                    .ok_or_else(failure)?,
            ),
        };
        if editor.is_none() {
            command.arg(&path);
        }
        if !self
            .stat(&path, Access::Read)?
            .is_some_and(|stat| same(&stat, &expected))
        {
            return Err(failure());
        }
        let mut child = command
            .current_dir("/")
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .spawn()
            .map_err(|_| failure())?;
        // Reap the editor without blocking the request. It opened, also without a thread.
        let _ = thread::Builder::new().spawn(move || {
            let _ = child.wait();
        });
        Ok(json!({"path":path,"is_open":true}))
    }

    pub(super) fn folder_rows(&self, folder: &str, hidden: bool, limit: usize) -> FileResult {
        let path = self.path(folder, Access::Read, true)?;
        let dir = directory(&path).map_err(sys)?;
        self.authorize(&path, Access::Read, Some(&fs::fstat(&dir).map_err(sys)?))?;
        let mut names = entries(&dir)?;
        names.sort();
        let mut rows = Vec::new();
        for name in names {
            let Some(label) = name.to_str() else { continue };
            if !hidden && label.starts_with('.') {
                continue;
            }
            let Ok(stat) = checked_stat(&dir, &name) else {
                continue;
            };
            let child = path.join(&name);
            if self.authorize(&child, Access::Read, Some(&stat)).is_err() {
                continue;
            }
            let mut relative = child
                .strip_prefix(&self.scope.root)
                .map_err(|_| denied())?
                .to_string_lossy()
                .into_owned();
            #[cfg(windows)]
            {
                relative = relative.replace('\\', "/");
            }
            let file_type = kind(&stat);
            let bytes = if file_type == FileType::Directory {
                relative.push('/');
                String::new()
            } else if file_type == FileType::RegularFile {
                size(stat.st_size.cast_unsigned())
            } else {
                continue;
            };
            rows.push(json!({"name":relative, "size":bytes, "age":"", "status":""}));
            if rows.len() == limit {
                break;
            }
        }
        Ok(Value::Array(rows))
    }

    pub(super) fn suggest(&self, query: &str, limit: usize, now_ms: u64, hidden: bool) -> Value {
        let settings = index::settings(&self.scope.root);
        self.suggest_with(query, limit, now_ms, hidden, &settings)
    }

    /// Fuzzy file names from the warm index of the session root. The index skips
    /// each path that Git ignores, as the search tools do, and ranks the files
    /// that were opened or attached higher.
    pub(super) fn suggest_with(
        &self,
        query: &str,
        limit: usize,
        now_ms: u64,
        hidden: bool,
        settings: &index::Settings,
    ) -> Value {
        let root = &self.scope.root;
        let Ok(index) = index::index(root, settings) else {
            return json!([]);
        };
        if !index.ready(READY) {
            return json!([]);
        }
        let found = index.fuzzy(query, "", limit.saturating_mul(4).saturating_add(64));
        Value::Array(
            found
                .into_iter()
                .filter(|file| {
                    hidden || !file.relative.split('/').any(|part| part.starts_with('.'))
                })
                .filter(|file| {
                    self.authorize(&root.join(&file.relative), Access::Read, None)
                        .is_ok()
                })
                .take(limit)
                .map(|file| {
                    let age = now_ms.saturating_sub(file.modified.saturating_mul(1000)) / 60_000;
                    let age = match age {
                        0 => "now".into(),
                        1..60 => format!("{age}m"),
                        60..1440 => format!("{}h", age / 60),
                        _ => format!("{}d", age / 1440),
                    };
                    json!({"name":file.relative,"size":size(file.size),"age":age,"status":"clean"})
                })
                .collect(),
        )
    }
}

/// How long a picker request waits for the first scan of a cold index.
const READY: Duration = Duration::from_secs(5);

fn size(size: u64) -> String {
    if size < 1024 {
        return format!("{size}B");
    }
    let (div, label) = if size < 1024 * 1024 {
        (1024, "KB")
    } else if size < 1024 * 1024 * 1024 {
        (1024 * 1024, "MB")
    } else {
        (1024 * 1024 * 1024, "GB")
    };
    let amount = size as f64 / div as f64;
    if amount < 10.0 {
        format!("{amount:.1}{label}")
    } else {
        format!("{amount:.0}{label}")
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use vis_guest::jail::files::Identity;
    use vis_policy::Policy;

    struct Open;
    impl vis_guest::jail::files::Authority for Open {
        fn policy(&self) -> Policy {
            Policy::default()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
    }

    #[test]
    fn file_index_skips_paths_that_git_ignores() {
        let temp = std::env::temp_dir().join(format!("vis-picker-ignore-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&temp);
        std::fs::create_dir_all(&temp).unwrap();
        let temp = temp.canonicalize().unwrap();
        let fixture = vis_testkit::IgnoreFixture::write(&temp).unwrap();
        let repo = temp.join("repo");
        let grant = FileGrant {
            scope: Scope {
                session: "s".into(),
                namespace: vis_guest::Namespace("s".into()),
                root: repo.clone(),
                scratch: None,
                home: temp.clone(),
            },
            live: Arc::new(Open),
        };
        let settings = index::Settings {
            global: index::Global::File(fixture.global.clone()),
            ..index::Settings::default()
        };
        std::fs::create_dir(repo.join(".config")).unwrap();
        std::fs::write(repo.join(".config/test.txt"), "test").unwrap();
        std::fs::create_dir(repo.join(".empty")).unwrap();
        let all = grant.suggest_with("", 100, 0, true, &settings);
        assert!(
            all.as_array()
                .unwrap()
                .iter()
                .any(|row| row["name"] == ".config/test.txt")
        );
        let listing = grant.folder_rows(".", true, 100).unwrap();
        assert!(
            listing
                .as_array()
                .unwrap()
                .iter()
                .any(|row| row["name"] == ".empty/")
        );
        assert!(
            !grant
                .folder_rows(".", false, 100)
                .unwrap()
                .as_array()
                .unwrap()
                .iter()
                .any(|row| row["name"] == ".empty/")
        );
        assert_eq!(
            grant.folder_rows(".config", true, 100).unwrap()[0]["name"],
            ".config/test.txt"
        );
        assert!(grant.folder_rows("..", true, 100).is_err());
        let rows = grant.suggest_with("", 100, 0, false, &settings);
        let mut names: Vec<_> = rows
            .as_array()
            .unwrap()
            .iter()
            .map(|row| row["name"].as_str().unwrap().to_owned())
            .collect();
        names.sort();
        std::fs::remove_dir_all(&temp).unwrap();
        assert_eq!(names, vis_testkit::IgnoreFixture::VISIBLE);
    }
}
