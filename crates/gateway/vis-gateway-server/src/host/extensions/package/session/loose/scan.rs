//! Resolve loose source names without executing runtime code.

use super::*;
use crate::host::extensions::package::{legacy, record::declared};
use crate::server::Canonical;
use serde::Deserialize;
use std::{borrow::Cow, io::Read, path::Component};
use vis_config::Tier;
use vis_contract::foreign;
use vis_guest::runtime::{DISCOVER_BYTES, discovery_entry, package::Discovery};

const MAX_SOURCES: usize = 256;
const MAX_BYTES: usize = 32 * DISCOVER_BYTES;

pub(super) struct Source {
    pub path: PathBuf,
    pub directory: PathBuf,
    pub entry: String,
    pub bytes: Vec<u8>,
    pub project: bool,
}

fn children(path: &Path, keep: impl Fn(&Path) -> bool) -> BTreeSet<PathBuf> {
    let mut files = BTreeSet::new();
    for child in fs::read_dir(path)
        .into_iter()
        .flatten()
        .filter_map(Result::ok)
    {
        let file = child.path();
        if keep(&file) {
            files.insert(file);
            if files.len() > MAX_SOURCES + 1 {
                files.pop_last();
            }
        }
    }
    files
}

/// A missing directory has no extensions. One that Vis cannot read fails the load:
/// its hooks must not disappear in silence.
fn readable(path: &Path) -> io::Result<()> {
    match fs::read_dir(path) {
        Err(error) if !matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            Err(io::Error::other(format!(
                "Cannot read the extension directory {}: {error}",
                path.display()
            )))
        }
        _ => Ok(()),
    }
}

fn matches(discovery: &Discovery, path: &Path, implicit: bool) -> bool {
    path.file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| (!implicit || !name.starts_with('.')) && discovery.matches_name(name))
}

fn expand_glob(path: &Path) -> io::Result<Vec<PathBuf>> {
    if !path.is_absolute() || text(path)?.chars().count() > 4096 {
        return Err(bad(
            "Use an absolute extension glob of at most 4096 characters.",
        ));
    }
    let mut paths = vec![PathBuf::from("/")];
    for component in path.components() {
        let Component::Normal(segment) = component else {
            match component {
                Component::RootDir | Component::CurDir => continue,
                Component::ParentDir => {
                    paths.iter_mut().for_each(|path| {
                        path.pop();
                    });
                    continue;
                }
                _ => return Err(bad("Use a local extension glob.")),
            }
        };
        let segment = segment
            .to_str()
            .ok_or_else(|| bad("Use UTF-8 extension paths."))?;
        if !segment.contains(['*', '?', '[']) {
            paths.iter_mut().for_each(|path| path.push(segment));
            paths.retain(|path| path.exists());
            continue;
        }
        if segment.contains("**") {
            return Err(bad("Name each directory level in an extension glob."));
        }
        let glob = vis_tools::PathGlob::new(segment).map_err(|_| bad("Invalid extension glob."))?;
        paths = paths
            .iter()
            .flat_map(|path| {
                children(path, |candidate| {
                    candidate
                        .file_name()
                        .and_then(|name| name.to_str())
                        .is_some_and(|name| {
                            (segment.starts_with('.') || !name.starts_with('.'))
                                && glob.matches(name)
                        })
                })
            })
            .take(MAX_SOURCES + 1)
            .collect();
    }
    Ok(paths)
}

fn directory_entry(discovery: &Discovery, root: &Path) -> Option<PathBuf> {
    let root = root.canonical().ok()?;
    discovery
        .directory_entries
        .iter()
        .flatten()
        .find_map(|path| {
            let file = root.join(path);
            (matches(discovery, &file, false)
                && file.is_file()
                && file.canonical().is_ok_and(|resolved| resolved == file))
            .then_some(file)
        })
}

/// A declaration whose source can name many files.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Glob<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    source: Option<Cow<'a, str>>,
}

fn globs(config: &[Value; 4], user: &Path, tiers: &[(Tier, &Path)]) -> Vec<io::Result<PathBuf>> {
    let mut map = BTreeMap::new();
    for &(tier, base) in tiers {
        for (name, spec) in config.get(tier as usize).into_iter().flat_map(declared) {
            map.insert(name, (base, spec));
        }
    }
    map.into_values()
        .filter_map(|(base, spec)| {
            let value = foreign::view::<Glob<'_>>(spec).source?;
            if value.contains("://") || !value.contains(['*', '?', '[']) {
                return None;
            }
            Some(if spec.as_object().is_some_and(|row| row.len() == 1) {
                let path = expand(Path::new(&*value), user);
                Ok(base.join(path))
            } else {
                Err(bad("A glob source cannot have other extension keys."))
            })
        })
        .collect()
}

fn read(path: &Path, user: &Path, home: &Path, project: bool) -> io::Result<Source> {
    let entry = path
        .file_name()
        .and_then(|name| name.to_str())
        .filter(|name| discovery_entry(name))
        .ok_or_else(|| bad("Use a valid loose extension name."))?
        .to_owned();
    let directory = path
        .parent()
        .ok_or_else(|| bad("Use a loose extension directory."))?
        .canonical()?;
    if !vis_policy::extension_grant_permitted(&directory, user, home) {
        return Err(bad(
            "The loose extension source directory is not permitted.",
        ));
    }
    let path = directory.join(&entry);
    let mut bytes = vec![];
    approval::open_regular(&path)?
        .take((DISCOVER_BYTES + 1) as u64)
        .read_to_end(&mut bytes)?;
    if bytes.len() > DISCOVER_BYTES {
        return Err(bad("A loose extension exceeds 1 MiB."));
    }
    Ok(Source {
        path,
        directory,
        entry,
        bytes,
        project,
    })
}

pub(super) fn scan(
    home: &Path,
    user: &Path,
    root_dir: Option<&Path>,
    realm: ConfigSources,
    config: &[Value; 4],
    discovery: &Discovery,
) -> io::Result<(Vec<Source>, Vec<LoadFailure>)> {
    let mut candidates = Vec::new();
    let mut expanded = Vec::new();
    let mut failed = Vec::new();
    let catalog = home.join("extension-approvals");
    let mut moved = BTreeSet::new();
    for (layer, directory) in directories(home, user, root_dir) {
        moved.append(&mut legacy::moved_roots(&catalog, &directory));
        let project = layer == "project";
        if !(if project { realm.project } else { realm.global }) {
            continue;
        }
        readable(&directory)?;
        candidates.extend(
            children(&directory, |path| {
                !path.is_dir() && matches(discovery, path, true)
            })
            .into_iter()
            .map(|path| (project, path)),
        );
        let globs = match (project, root_dir) {
            (true, Some(root)) => globs(
                config,
                user,
                &[
                    (Tier::ProjectYaml, root),
                    (Tier::Overlay, &root.join(".vis")),
                ],
            ),
            _ => globs(
                config,
                user,
                &[(Tier::GlobalYaml, home), (Tier::State, home)],
            ),
        };
        for pattern in globs {
            match pattern.and_then(|path| expand_glob(&path)) {
                Ok(paths) => expanded.extend(
                    paths
                        .into_iter()
                        .filter_map(|path| {
                            if path.is_dir() {
                                directory_entry(discovery, &path)
                            } else {
                                matches(discovery, &path, false).then_some(path)
                            }
                        })
                        .take((MAX_SOURCES + 1usize).saturating_sub(expanded.len()))
                        .map(|path| (project, path)),
                ),
                Err(error) => failed.push(LoadFailure::new(None, None, &error)),
            }
        }
    }
    let mut seen = BTreeSet::new();
    let mut inputs = Vec::new();
    let mut total = 0;
    for (project, path) in candidates.into_iter().chain(expanded) {
        if seen.len() == MAX_SOURCES || total >= MAX_BYTES {
            failed.push(LoadFailure::new(
                None,
                Some(path),
                &bad("The loose extension sources exceed their limit."),
            ));
            break;
        }
        if !seen.insert((project, path.clone())) {
            continue;
        }
        match read(&path, user, home, project) {
            // A migrated package loads from the runtime store only.
            Ok(source) if moved.contains(&source.directory) => (),
            Ok(source) if total + source.bytes.len() <= MAX_BYTES => {
                total += source.bytes.len();
                inputs.push(source);
            }
            Ok(_) => failed.push(LoadFailure::new(
                None,
                Some(path),
                &bad("The loose extension sources exceed their limit."),
            )),
            Err(error) => failed.push(LoadFailure::new(None, Some(path), &error)),
        }
    }
    Ok((inputs, failed))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_source_that_does_not_load_keeps_its_file_and_reason() {
        let base = env::temp_dir().canonical().unwrap().join(format!(
            "vis-scan-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        let (home, user, root_dir) = (base.join("home"), base.join("user"), base.join("project"));
        let local = root_dir.join(".vis/extensions");
        for dir in [&home, &user, &local] {
            fs::create_dir_all(dir).unwrap();
        }
        fs::write(local.join("good.py"), "pass\n").unwrap();
        fs::write(local.join("big.py"), vec![b'#'; DISCOVER_BYTES + 1]).unwrap();
        let discovery: Discovery = serde_json::from_value(json!({"include": ["*.py"]})).unwrap();
        let config = [Value::Null, Value::Null, Value::Null, Value::Null];
        let realm = ConfigSources {
            global: false,
            project: true,
        };
        let (inputs, failed) =
            scan(&home, &user, Some(&root_dir), realm, &config, &discovery).unwrap();
        let _ = fs::remove_dir_all(&base);
        assert_eq!(inputs.len(), 1);
        assert_eq!(
            failed,
            [LoadFailure {
                extension: None,
                file: Some(local.join("big.py")),
                error: "A loose extension exceeds 1 MiB.".into(),
            }]
        );
        assert_eq!(
            failed[0].label(),
            local.join("big.py").display().to_string()
        );
    }

    #[test]
    fn a_migrated_old_link_is_not_loaded_again() {
        let base = env::temp_dir().canonical().unwrap().join(format!(
            "vis-scan-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        let (home, user, root_dir) = (base.join("home"), base.join("user"), base.join("project"));
        let local = root_dir.join(".vis/extensions");
        let source = base.join("source");
        for dir in [&home, &user, &local.join("hello"), &source] {
            fs::create_dir_all(dir).unwrap();
        }
        fs::write(source.join("extension.py"), "pass\n").unwrap();
        symlink(&source, local.join("hello/1.0.0")).unwrap();
        symlink("1.0.0", local.join("hello/current")).unwrap();
        let discovery: Discovery = serde_json::from_value(json!({"include": ["*.py"]})).unwrap();
        let mut config = [Value::Null, Value::Null, Value::Null, Value::Null];
        let glob = local.join("*/current/extension.py");
        config[Tier::ProjectYaml as usize] = json!({"extensions": {"old": {"source": glob}}});
        let realm = ConfigSources {
            global: false,
            project: true,
        };
        let count = || {
            scan(&home, &user, Some(&root_dir), realm, &config, &discovery)
                .unwrap()
                .0
                .len()
        };
        assert_eq!(count(), 1);
        let catalog = home.join("extension-approvals");
        fs::create_dir(&catalog).unwrap();
        let key = vis_codec::wire::ordered_json_str(&json!([local, "hello"]));
        fs::write(
            catalog.join(format!("{}.migration", sha256_hex(key.as_bytes()))),
            r#"{"runtime_id":"test","project_path":""}"#,
        )
        .unwrap();
        let moved = count();
        let _ = fs::remove_dir_all(&base);
        assert_eq!(moved, 0);
    }
}
