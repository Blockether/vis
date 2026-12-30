//! Resolve loose source names without executing runtime code.

use super::*;
use crate::host::extensions::package::record::declared;
use crate::server::Canonical;
use serde::Deserialize;
use std::{borrow::Cow, io::Read, path::Component};
use vis_config::Tier;
use vis_contract::{
    foreign,
    package::Discovery,
    worker::{DISCOVER_BYTES, discovery_entry},
};

const MAX_SOURCES: usize = 256;
// Keep one extra path to report overflow and preserve the ordinary glob width.
const MAX_PATHS: usize = MAX_SOURCES + 1;
const MAX_BYTES: usize = 32 * DISCOVER_BYTES;

pub(super) struct Source {
    pub path: PathBuf,
    pub directory: PathBuf,
    pub entry: String,
    pub bytes: Vec<u8>,
    pub project: bool,
}

fn source_limit() -> io::Error {
    bad("The loose extension sources exceed their limit.")
}

fn children(
    path: &Path,
    keep: impl Fn(&Path) -> io::Result<bool>,
) -> io::Result<(BTreeSet<PathBuf>, bool)> {
    let rows = match fs::read_dir(path) {
        Ok(rows) => rows,
        Err(error) if matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            return Ok((BTreeSet::new(), false));
        }
        Err(error) => return Err(error),
    };
    let mut files = BTreeSet::new();
    let mut truncated = false;
    for child in rows {
        let file = child?.path();
        if keep(&file)? {
            files.insert(file);
            if files.len() > MAX_PATHS {
                files.pop_last();
                truncated = true;
            }
        }
    }
    Ok((files, truncated))
}

fn matches(discovery: &Discovery, path: &Path, implicit: bool) -> bool {
    path.file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| (!implicit || !name.starts_with('.')) && discovery.matches_name(name))
}

fn expand_glob(path: &Path) -> io::Result<(Vec<PathBuf>, bool)> {
    if !path.is_absolute() || text(path)?.chars().count() > 4096 {
        return Err(bad(
            "Use an absolute extension glob of at most 4096 characters.",
        ));
    }
    let mut paths = vec![PathBuf::from("/")];
    let mut truncated = false;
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
            let mut existing = Vec::new();
            for mut path in paths {
                path.push(segment);
                if metadata(&path)?.is_some() {
                    existing.push(path);
                }
            }
            paths = existing;
            continue;
        }
        if segment.contains("**") {
            return Err(bad("Name each directory level in an extension glob."));
        }
        let glob = vis_tools::PathGlob::new(segment).map_err(|_| bad("Invalid extension glob."))?;
        let mut expanded = Vec::new();
        for path in paths {
            let (matches, overflow) = children(&path, |candidate| {
                Ok(candidate
                    .file_name()
                    .and_then(|name| name.to_str())
                    .is_some_and(|name| {
                        (segment.starts_with('.') || !name.starts_with('.')) && glob.matches(name)
                    }))
            })?;
            truncated |= overflow;
            expanded.extend(matches);
            if expanded.len() > MAX_PATHS {
                expanded.sort_unstable();
                expanded.truncate(MAX_PATHS);
                truncated = true;
            }
        }
        paths = expanded;
    }
    Ok((paths, truncated))
}

fn metadata(path: &Path) -> io::Result<Option<fs::Metadata>> {
    match fs::metadata(path) {
        Ok(meta) => Ok(Some(meta)),
        Err(error) if matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) => {
            Ok(None)
        }
        Err(error) => Err(error),
    }
}

fn directory_entry(discovery: &Discovery, root: &Path) -> io::Result<Option<PathBuf>> {
    let root = root.canonical()?;
    for path in discovery.directory_entries.iter().flatten() {
        let file = root.join(path);
        if matches(discovery, &file, false)
            && metadata(&file)?.is_some_and(|meta| meta.is_file())
            && file.canonical()? == file
        {
            return Ok(Some(file));
        }
    }
    Ok(None)
}

fn glob_source(discovery: &Discovery, path: PathBuf) -> io::Result<Option<PathBuf>> {
    let Some(meta) = metadata(&path)? else {
        return Ok(None);
    };
    if meta.is_dir() {
        directory_entry(discovery, &path)
    } else {
        Ok(matches(discovery, &path, false).then_some(path))
    }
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
    for (layer, directory) in layers(home, user, root_dir) {
        let project = layer == ExtensionLayer::Project;
        if !reads(realm, layer) {
            continue;
        }
        // The extra implicit path reports overflow at the source limit below.
        let (paths, _) =
            children(&directory, |path| {
                Ok(matches(discovery, path, true)
                    && !metadata(path)?.is_some_and(|meta| meta.is_dir()))
            })?;
        candidates.extend(paths.into_iter().map(|path| (project, path)));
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
                Ok((paths, truncated)) => {
                    if truncated {
                        failed.push(LoadFailure::new(None, None, &source_limit()));
                    }
                    for path in paths {
                        if let Some(path) = glob_source(discovery, path)? {
                            if expanded.len() == MAX_PATHS {
                                failed.push(LoadFailure::new(None, Some(path), &source_limit()));
                                break;
                            }
                            expanded.push((project, path));
                        }
                    }
                }
                Err(error) => failed.push(LoadFailure::new(None, None, &error)),
            }
        }
    }
    let mut seen = BTreeSet::new();
    let mut inputs = Vec::new();
    let mut total = 0;
    for (project, path) in candidates.into_iter().chain(expanded) {
        if seen.len() == MAX_SOURCES || total >= MAX_BYTES {
            failed.push(LoadFailure::new(None, Some(path), &source_limit()));
            break;
        }
        if !seen.insert((project, path.clone())) {
            continue;
        }
        match read(&path, user, home, project) {
            Ok(source) if total + source.bytes.len() <= MAX_BYTES => {
                total += source.bytes.len();
                inputs.push(source);
            }
            Ok(_) => failed.push(LoadFailure::new(None, Some(path), &source_limit())),
            Err(error) => failed.push(LoadFailure::new(None, Some(path), &error)),
        }
    }
    Ok((inputs, failed))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn a_project_glob_is_scanned_even_without_an_extension_directory() {
        let base = env::temp_dir()
            .canonical()
            .unwrap()
            .join(crate::server::NativeRandom.uuid().unwrap());
        fs::create_dir(&base).unwrap();
        let scratch = Scratch(base);
        let (home, user, root) = (
            scratch.0.join("home"),
            scratch.0.join("user"),
            scratch.0.join("project"),
        );
        for dir in [&home, &user, &root.join("code")] {
            fs::create_dir_all(dir).unwrap();
        }
        fs::write(root.join("code/fixture.py"), "raise AssertionError()\n").unwrap();
        let discovery: Discovery = serde_json::from_value(json!({"include": ["*.py"]})).unwrap();
        let config = [
            Value::Null,
            Value::Null,
            json!({"extensions": {"fixture": {"source": "code/*.py"}}}),
            Value::Null,
        ];
        let realm = ConfigSources {
            global: false,
            project: true,
        };
        let (sources, failed) =
            scan(&home, &user, Some(&root), realm, &config, &discovery).unwrap();
        assert!(failed.is_empty());
        assert_eq!(sources.len(), 1);
        assert_eq!(sources[0].path, root.join("code/fixture.py"));
    }

    #[cfg(unix)]
    #[test]
    fn a_project_glob_keeps_the_first_257_branches_and_reports_truncation() {
        let base = env::temp_dir()
            .canonical()
            .unwrap()
            .join(crate::server::NativeRandom.uuid().unwrap());
        let scratch = Scratch(base);
        let (home, user, root) = (
            scratch.0.join("home"),
            scratch.0.join("user"),
            scratch.0.join("project"),
        );
        for dir in [&home, &user] {
            fs::create_dir_all(dir).unwrap();
        }
        for i in (0..257).rev() {
            fs::create_dir_all(root.join(format!("code/branch-{i:03}"))).unwrap();
        }
        let fixture = root.join("code/branch-256/fixture.py");
        fs::write(&fixture, "pass\n").unwrap();
        let discovery: Discovery = serde_json::from_value(json!({"include": ["*.py"]})).unwrap();
        let config = [
            Value::Null,
            Value::Null,
            json!({"extensions": {"fixture": {"source": "code/branch-*/fixture.py"}}}),
            Value::Null,
        ];
        let run = || {
            let realm = ConfigSources {
                global: false,
                project: true,
            };
            scan(&home, &user, Some(&root), realm, &config, &discovery).unwrap()
        };
        let (sources, failed) = run();
        assert!(failed.is_empty(), "{failed:?}");
        assert_eq!(sources.len(), 1);
        assert_eq!(sources[0].path, fixture);

        fs::create_dir(root.join("code/branch-257")).unwrap();
        fs::write(root.join("code/branch-257/fixture.py"), "pass\n").unwrap();
        let (sources, failed) = run();
        assert_eq!(sources.len(), 1);
        assert_eq!(sources[0].path, fixture);
        assert_eq!(failed.len(), 1);
        assert_eq!(
            failed[0].error,
            "The loose extension sources exceed their limit."
        );
    }

    #[test]
    fn implicit_scan_keeps_the_first_256_sources_and_reports_the_257th() {
        let scratch = Scratch(env::temp_dir().canonical().unwrap().join(format!(
            "vis-scan-{}",
            crate::server::NativeRandom.uuid().unwrap()
        )));
        let (home, user, root) = (
            scratch.0.join("home"),
            scratch.0.join("user"),
            scratch.0.join("project"),
        );
        let local = root.join(".vis/extensions");
        for dir in [&home, &user, &local] {
            fs::create_dir_all(dir).unwrap();
        }
        let expected: Vec<_> = (0..257)
            .map(|i| local.join(format!("fixture-{i:03}.py")))
            .collect();
        for path in expected.iter().rev() {
            fs::write(path, "pass\n").unwrap();
        }
        let discovery: Discovery = serde_json::from_value(json!({"include": ["*.py"]})).unwrap();
        let config = [Value::Null, Value::Null, Value::Null, Value::Null];
        let realm = ConfigSources {
            global: false,
            project: true,
        };
        let (sources, failed) =
            scan(&home, &user, Some(&root), realm, &config, &discovery).unwrap();
        assert_eq!(
            sources
                .into_iter()
                .map(|source| source.path)
                .collect::<Vec<_>>(),
            expected[..256]
        );
        assert_eq!(
            failed,
            [LoadFailure {
                extension: None,
                file: Some(expected[256].clone()),
                error: "The loose extension sources exceed their limit.".into(),
            }]
        );
    }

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
}
