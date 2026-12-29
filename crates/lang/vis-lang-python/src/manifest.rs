//! What `pyproject.toml` says about the packages of a project.

use std::{
    collections::BTreeMap,
    path::{Component, Path, PathBuf},
};
use vis_lang::fs::PathExt as _;

use serde::Deserialize;
use serde::de::IgnoredAny;

/// The parts of `pyproject.toml` that decide an install.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub(crate) struct Manifest {
    pub project: Option<Metadata>,
    build_system: Option<IgnoredAny>,
    dependency_groups: BTreeMap<String, Vec<Grouped>>,
    pub tool: Tool,
}

/// The `[project]` table.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub(crate) struct Metadata {
    name: Option<String>,
    requires_python: Option<String>,
    dependencies: Vec<String>,
}

/// One row of a dependency group.
#[derive(Clone, Debug, Deserialize)]
#[serde(untagged)]
enum Grouped {
    Requirement(String),
    Group {
        #[serde(rename = "include-group")]
        include: String,
    },
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub(crate) struct Tool {
    pub uv: Option<Uv>,
    pub poetry: Option<Poetry>,
    hatch: Hatch,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub(crate) struct Uv {
    package: Option<bool>,
    sources: BTreeMap<String, Sources>,
    workspace: Option<Workspace>,
    dev_dependencies: Vec<String>,
    default_groups: Option<Groups>,
}

/// The dependency groups that `uv sync` installs.
#[derive(Clone, Debug, Deserialize)]
#[serde(untagged)]
enum Groups {
    Names(Vec<String>),
    /// The text `all`.
    All(IgnoredAny),
}

/// uv takes one source, or one for each marker.
#[derive(Clone, Debug, Deserialize)]
#[serde(untagged)]
enum Sources {
    Many(Vec<Source>),
    One(Source),
}

#[derive(Clone, Debug, Deserialize)]
struct Source {
    path: Option<PathBuf>,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct Workspace {
    members: Vec<String>,
    exclude: Vec<String>,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub(crate) struct Poetry {
    name: Option<String>,
    package_mode: Option<bool>,
    dependencies: BTreeMap<String, Wanted>,
    dev_dependencies: BTreeMap<String, Wanted>,
    group: BTreeMap<String, PoetryGroup>,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct PoetryGroup {
    dependencies: BTreeMap<String, Wanted>,
}

/// What Poetry and Pipenv write beside the name of a package.
#[derive(Clone, Debug, Deserialize)]
#[serde(untagged)]
enum Wanted {
    Table {
        #[serde(default)]
        optional: bool,
    },
    Version(String),
    /// One table for each platform.
    Many(IgnoredAny),
}

/// The names of the packages that an install takes. Their versions have a form of their own.
fn names(table: &BTreeMap<String, Wanted>) -> impl Iterator<Item = String> {
    table
        .iter()
        .filter(|(name, wanted)| {
            *name != "python" && !matches!(wanted, Wanted::Table { optional: true })
        })
        .map(|(name, _)| name.clone())
}

/// The packages of a `Pipfile`.
#[derive(Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub(crate) struct Pipfile {
    packages: BTreeMap<String, Wanted>,
    dev_packages: BTreeMap<String, Wanted>,
    requires: Requires,
}

/// The Python of a `Pipfile`.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
struct Requires {
    python_version: Option<String>,
    python_full_version: Option<String>,
}

impl Pipfile {
    pub(crate) fn read(root: &Path) -> Self {
        vis_lang::fs::read_to_string(root.join("Pipfile"))
            .ok()
            .and_then(|text| toml::from_str(&text).ok())
            .unwrap_or_default()
    }

    pub(crate) fn requires_python(self) -> Option<String> {
        let Requires {
            python_version,
            python_full_version,
        } = self.requires;
        python_full_version.or(python_version)
    }

    pub(crate) fn packages(&self) -> Vec<String> {
        names(&self.packages)
            .chain(names(&self.dev_packages))
            .collect()
    }
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct Hatch {
    build: HatchBuild,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct HatchBuild {
    hooks: HatchHooks,
    targets: HatchTargets,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct HatchHooks {
    custom: Option<HatchHook>,
}

#[derive(Clone, Debug, Default, Deserialize)]
struct HatchHook {
    path: Option<PathBuf>,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct HatchTargets {
    wheel: HatchWheel,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
struct HatchWheel {
    packages: Vec<PathBuf>,
}

impl Manifest {
    /// The manifest in `root`. A missing or broken one declares nothing.
    pub(crate) fn read(root: &Path) -> Self {
        vis_lang::fs::read_to_string(root.join("pyproject.toml"))
            .ok()
            .and_then(|text| toml::from_str(&text).ok())
            .unwrap_or_default()
    }

    /// Whether the project is itself a package that an install puts in the environment.
    pub(crate) fn is_package(&self) -> bool {
        if let Some(poetry) = &self.tool.poetry {
            return poetry.package_mode != Some(false);
        }
        let said = self.tool.uv.as_ref().and_then(|uv| uv.package);
        said.unwrap_or(self.build_system.is_some() && self.project.is_some())
    }

    pub(crate) fn is_workspace(&self) -> bool {
        self.tool
            .uv
            .as_ref()
            .is_some_and(|uv| uv.workspace.is_some())
    }

    /// The limits that the project sets for its Python.
    pub(crate) fn requires_python(&self) -> Option<String> {
        let own = self.project.as_ref();
        let own = own.and_then(|project| project.requires_python.clone());
        own.or_else(|| {
            // Poetry lists the interpreter as one of the packages.
            // ast-grep-ignore: json-read-by-name
            let python = self.tool.poetry.as_ref()?.dependencies.get("python")?;
            match python {
                Wanted::Version(limits) => Some(limits.clone()),
                Wanted::Table { .. } | Wanted::Many(_) => None,
            }
        })
    }

    /// The requirements that a developer of the project gets beside its dependencies.
    pub(crate) fn development(&self) -> Vec<String> {
        let groups = self
            .tool
            .uv
            .as_ref()
            .and_then(|uv| uv.default_groups.as_ref());
        let names: Vec<&str> = match groups {
            None => vec!["dev"],
            Some(Groups::Names(names)) => names.iter().map(String::as_str).collect(),
            Some(Groups::All(_)) => {
                let all = self.dependency_groups.keys().map(String::as_str);
                all.collect()
            }
        };
        let mut found: Vec<String> = Vec::new();
        for row in names.into_iter().flat_map(|name| self.group(name)) {
            if !found.contains(&row) {
                found.push(row);
            }
        }
        found
    }

    /// The dependencies of `[project]` and of Poetry.
    pub(crate) fn dependencies(&self) -> Vec<String> {
        let project = self
            .project
            .iter()
            .flat_map(|project| &project.dependencies);
        let poetry = self.tool.poetry.iter();
        project
            .cloned()
            .chain(poetry.flat_map(|poetry| names(&poetry.dependencies)))
            .collect()
    }

    /// The requirements of a dependency group and of the groups that it includes.
    fn group(&self, name: &str) -> Vec<String> {
        let mut found = Vec::new();
        let mut pending = vec![name];
        let mut seen = Vec::new();
        while let Some(name) = pending.pop() {
            if seen.contains(&name) {
                continue;
            }
            seen.push(name);
            for row in self.dependency_groups.get(name).into_iter().flatten() {
                match row {
                    Grouped::Requirement(text) => found.push(text.clone()),
                    Grouped::Group { include } => pending.push(include),
                }
            }
        }
        if let Some(uv) = self.tool.uv.as_ref().filter(|_| name == "dev") {
            found.extend(uv.dev_dependencies.iter().cloned());
        }
        if let Some(poetry) = &self.tool.poetry {
            let group = poetry.group.get(name);
            found.extend(
                group
                    .into_iter()
                    .flat_map(|group| names(&group.dependencies)),
            );
            if name == "dev" {
                found.extend(names(&poetry.dev_dependencies));
            }
        }
        found
    }
}

/// A folder with a `pyproject.toml`.
#[derive(Debug)]
pub(crate) struct Package {
    pub folder: PathBuf,
    pub manifest: Manifest,
}

impl Package {
    pub(crate) fn new(folder: PathBuf, manifest: Manifest) -> Self {
        Self { folder, manifest }
    }

    pub(crate) fn at(folder: PathBuf) -> Self {
        let manifest = Manifest::read(&folder);
        Self { folder, manifest }
    }

    pub(crate) fn name(&self) -> Option<&str> {
        let project = self.manifest.project.as_ref();
        let poetry = self.manifest.tool.poetry.as_ref();
        project
            .and_then(|project| project.name.as_deref())
            .or(poetry.and_then(|poetry| poetry.name.as_deref()))
    }

    /// The files that decide how the package is built.
    pub(crate) fn files(&self) -> Vec<PathBuf> {
        let hook = &self.manifest.tool.hatch.build.hooks.custom;
        let hook = hook.as_ref().map(|hook| {
            let path = hook.path.as_deref();
            self.folder
                .join(path.unwrap_or_else(|| Path::new("hatch_build.py")))
        });
        ["pyproject.toml", "setup.py", "setup.cfg"]
            .iter()
            .map(|name| self.folder.join(name))
            .chain(hook)
            .collect()
    }

    /// The folders that `[tool.uv.sources]` names.
    pub(crate) fn sources(&self) -> Vec<PathBuf> {
        let sources = self
            .manifest
            .tool
            .uv
            .iter()
            .flat_map(|uv| uv.sources.values());
        sources
            .flat_map(|sources| match sources {
                Sources::Many(rows) => rows.as_slice(),
                Sources::One(row) => std::slice::from_ref(row),
            })
            .filter_map(|source| source.path.as_ref())
            .map(|path| plain(&self.folder.join(path)))
            .filter(|path| path.dir_exists())
            .collect()
    }

    /// The module that proves an install, and its folder. `None` when the layout does not
    /// name one.
    pub(crate) fn module(&self) -> Option<(String, PathBuf)> {
        let normal = self
            .name()
            .unwrap_or_default()
            .replace(['-', '.'], "_")
            .to_lowercase();
        let wheel = &self.manifest.tool.hatch.build.targets.wheel.packages;
        let mut folder = match wheel.first() {
            Some(package) => self.folder.join(package),
            None => [self.folder.join("src"), self.folder.clone()]
                .into_iter()
                .map(|base| base.join(&normal))
                .find(|folder| !normal.is_empty() && folder.dir_exists())?,
        };
        let mut module = folder.file_name()?.to_str()?.to_owned();
        // A namespace package has no `__init__.py`, and its import proves nothing.
        while !folder.join("__init__.py").file_exists() {
            let mut inner = vis_lang::fs::read_dir(&folder)
                .ok()?
                .filter_map(Result::ok)
                .map(|entry| entry.path())
                .filter(|path| path.dir_exists() && !path.ends_with("__pycache__"));
            let (only, other) = (inner.next()?, inner.next());
            if other.is_some() {
                return None;
            }
            module = format!("{module}.{}", only.file_name()?.to_str()?);
            folder = only;
        }
        Some((module, folder))
    }
}

/// `path` without `.` and `..`. The project root has no links, so the text is enough.
pub(crate) fn plain(path: &Path) -> PathBuf {
    let mut found = PathBuf::new();
    for part in path.components() {
        match part {
            Component::ParentDir => {
                found.pop();
            }
            Component::CurDir => {}
            Component::Prefix(_) | Component::RootDir | Component::Normal(_) => found.push(part),
        }
    }
    found
}

/// The member folders of the uv workspace at `root`, without the root itself.
pub(crate) fn members(root: &Path, manifest: &Manifest) -> Vec<PathBuf> {
    let workspace = manifest
        .tool
        .uv
        .as_ref()
        .and_then(|uv| uv.workspace.as_ref());
    let Some(workspace) = workspace else {
        return Vec::new();
    };
    let all = |patterns: &[String]| -> Vec<PathBuf> {
        patterns
            .iter()
            .flat_map(|pattern| expand(root, pattern))
            .collect()
    };
    let left_out = all(&workspace.exclude);
    let mut found = all(&workspace.members);
    found.retain(|folder| {
        folder != root && !left_out.contains(folder) && folder.join("pyproject.toml").file_exists()
    });
    found.sort();
    found.dedup();
    found
}

/// The folders that `pattern` names. A `*` stands for a part of one name.
fn expand(root: &Path, pattern: &str) -> Vec<PathBuf> {
    let mut found = vec![root.to_owned()];
    for part in pattern.split('/').filter(|part| !matches!(*part, "" | ".")) {
        found = found
            .into_iter()
            .flat_map(|folder| match part {
                ".." => vec![plain(&folder.join(part))],
                part if part.contains('*') => vis_lang::fs::read_dir(&folder)
                    .into_iter()
                    .flatten()
                    .filter_map(Result::ok)
                    .filter(|entry| fits(part, &entry.file_name().to_string_lossy()))
                    .map(|entry| entry.path())
                    .collect(),
                part => vec![folder.join(part)],
            })
            .collect();
    }
    found
}

fn fits(pattern: &str, name: &str) -> bool {
    match pattern.split_once('*') {
        None => pattern == name,
        Some((head, tail)) => name.strip_prefix(head).is_some_and(|rest| {
            (0..=rest.len())
                .filter_map(|at| rest.get(at..))
                .any(|rest| fits(tail, rest))
        }),
    }
}
