use super::*;
use vis_tools::native::{Ignores, ignores::global_excludes};

impl FileGrant {
    pub(super) fn open_editor(&self, path: &str) -> FileResult {
        let path = self.path(path, Access::Read, false)?;
        let (_file, expected) = self.read(&path)?;
        let failure = || {
            ApiError::new(400, "open-failed", "that file could not be opened")
                .extra("path", json!(path))
        };
        // Do not invoke a shell or select an editor supplied by a caller.
        let editor = std::env::var_os("VIS_FILE_EDITOR")
            .map(PathBuf::from)
            .filter(|editor| editor.is_absolute())
            .ok_or_else(failure)?;
        if !self
            .stat(&path, Access::Read)?
            .is_some_and(|stat| same(&stat, &expected))
        {
            return Err(failure());
        }
        let mut child = std::process::Command::new(editor)
            .arg(&path)
            .current_dir("/")
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .spawn()
            .map_err(|_| failure())?;
        // Reap the editor without blocking the request.
        thread::spawn(move || {
            let _ = child.wait();
        });
        Ok(json!({"path":path,"is_open":true}))
    }

    pub(super) fn suggest(&self, query: &str, limit: usize, now_ms: u64) -> Value {
        self.suggest_with(query, limit, now_ms, global_excludes().as_deref())
    }

    /// `global` is the global Git excludes file. The file index skips each
    /// path that Git ignores, as the search tools do.
    pub(super) fn suggest_with(
        &self,
        query: &str,
        limit: usize,
        now_ms: u64,
        global: Option<&Path>,
    ) -> Value {
        let root = &self.scope.workspace;
        let Ok(dir) = directory(root) else {
            return json!([]);
        };
        let mut rows = Vec::new();
        let mut budget = 32_768;
        let query = query.to_lowercase();
        let mut ignores = Ignores::new(global, root, root, &|path| self.rules(path));
        self.scan(&dir, root, &query, &mut rows, &mut budget, 0, &mut ignores);
        rows.sort_unstable_by(|a, b| a.0.cmp(&b.0).then(b.1.cmp(&a.1)).then(a.2.cmp(&b.2)));
        Value::Array(
            rows.into_iter()
                .take(limit)
                .map(|(_, mtime, name, size)| {
                    let age = now_ms.saturating_sub(mtime) / 60_000;
                    let age = match age {
                        0 => "now".into(),
                        1..60 => format!("{age}m"),
                        60..1440 => format!("{}h", age / 60),
                        _ => format!("{}d", age / 1440),
                    };
                    let size = if size < 1024 {
                        format!("{size}B")
                    } else {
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
                    };
                    json!({"name":name,"size":size,"age":age,"status":"clean"})
                })
                .collect(),
        )
    }

    fn rules(&self, path: &Path) -> Option<Vec<u8>> {
        let (file, _) = self.read(path).ok()?;
        bounded(file, 1024 * 1024).ok()
    }

    #[expect(clippy::too_many_arguments, reason = "one recursive walk")]
    fn scan(
        &self,
        fd: &OwnedFd,
        path: &Path,
        query: &str,
        rows: &mut Vec<(usize, u64, String, u64)>,
        budget: &mut usize,
        depth: u8,
        ignores: &mut Ignores,
    ) {
        if depth > 24
            || !fs::fstat(fd).is_ok_and(|s| self.authorize(path, Access::Read, Some(&s)).is_ok())
        {
            return;
        }
        let Ok(mut dir) = Dir::read_from(fd) else {
            return;
        };
        let mark = ignores.push(path, &|rule| self.rules(rule));
        while *budget > 0 {
            let Some(Ok(entry)) = dir.read() else {
                break;
            };
            *budget -= 1;
            let name = entry_name(&entry);
            if name.to_string_lossy().starts_with('.') {
                continue;
            }
            let name = name.as_os_str();
            let next = path.join(name);
            let Ok(stat) = fs::statat(fd, name, AtFlags::SYMLINK_NOFOLLOW) else {
                continue;
            };
            let folder = kind(&stat) == FileType::Directory;
            if ignores.is_ignored(&next, folder) {
                continue;
            }
            match kind(&stat) {
                FileType::Directory => {
                    if let Ok(child) = dir_at(fd, name) {
                        self.scan(&child, &next, query, rows, budget, depth + 1, ignores);
                    }
                }
                FileType::RegularFile
                    if self.authorize(&next, Access::Read, Some(&stat)).is_ok() =>
                {
                    // The scan starts at the workspace, so each entry is under it.
                    let Ok(name) = next.strip_prefix(&self.scope.workspace) else {
                        continue;
                    };
                    let name = name.to_string_lossy();
                    if let Some(rank) = score(&name, query) {
                        rows.push((
                            rank,
                            (stat.st_mtime.max(0) as u64).saturating_mul(1000),
                            name.into_owned(),
                            stat.st_size.max(0) as u64,
                        ));
                    }
                }
                _ => {}
            }
        }
        ignores.truncate(mark);
    }
}

fn score(name: &str, query: &str) -> Option<usize> {
    let name = name.to_lowercase();
    if let Some(at) = name.find(query) {
        return Some(at);
    }
    let mut tail = name.as_str();
    for c in query.chars() {
        tail = tail.get(tail.find(c)? + c.len_utf8()..)?;
    }
    Some(name.len() - tail.len() + 1024)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use vis_jail_native::files::Identity;
    use vis_policy::Policy;

    struct Open;
    impl vis_jail_native::files::Authority for Open {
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
                workspace: repo.clone(),
                scratch: None,
                home: temp.clone(),
            },
            live: Arc::new(Open),
        };
        let rows = grant.suggest_with("", 100, 0, Some(&fixture.global));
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
