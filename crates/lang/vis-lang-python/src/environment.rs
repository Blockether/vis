//! The environment of a project: which tool installs it, and what decides that.
//!
//! [`prepare`] runs before the tests, the check and the REPL. On a ready project it reads
//! a few small files and starts no program. Nothing in an environment is ever removed:
//! `provision` puts pytest and ruff there, and a person can add packages too.

use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
    time::Duration,
};
use vis_lang::fs::PathExt as _;

use serde::Deserialize;
use vis_extension::{CallContext, Error};
use vis_lang::{
    Prepared, Recipe,
    prepare::{Argv, STAMP},
};

use crate::{
    interpreter::{self, Chosen},
    manifest::{Manifest, Package, Pipfile, members, plain},
    shell,
    version::{Version, Wanted},
};

/// The setting that turns installs off. Its ID is saved in the config of people.
pub const SETTING: &str = "sync_dependencies";
/// How long one upgrade step may take.
const UPGRADE_TIMEOUT: Duration = Duration::from_secs(1800);
/// How long Poetry or Pipenv may take to name its virtualenv.
const PROBE_TIMEOUT: Duration = Duration::from_secs(20);
/// The names of a virtualenv in a project, in the order the tools try them.
const FOLDERS: [&str; 2] = [".venv", "venv"];
/// Requirements of the program, then those of its development.
const REQUIREMENTS: [&str; 3] = [
    "requirements.txt",
    "requirements-dev.txt",
    "dev-requirements.txt",
];
/// Where a virtualenv keeps its interpreter.
const PYTHON: &str = if cfg!(windows) {
    "Scripts/python.exe"
} else {
    "bin/python"
};
/// `poetry install` refuses a lock file that is behind `pyproject.toml`. This makes a new one
/// and keeps the locked versions: Poetry 1 needs `--no-update` for that, and Poetry 2 has no
/// such option.
const POETRY_LOCK: &str = if cfg!(windows) {
    "poetry check --lock -q || poetry lock --no-update -q --no-interaction 2>nul || poetry lock --no-interaction"
} else {
    "poetry check --lock -q || poetry lock --no-update -q --no-interaction 2>/dev/null || poetry lock --no-interaction"
};

/// Imports each module that argv names, each with its folder.
///
/// It fails only for a file that is missing from the package itself: a build hook did not
/// run, or the package is not installed. A new install heals that. Any other error comes
/// from the code of the project. The timer ends an import that never returns.
const IMPORTS: &str = r"import importlib, os, sys, threading
timer = threading.Timer(60, os._exit, (0,))
timer.daemon = True
timer.start()
for name, folder in zip(sys.argv[1::2], sys.argv[2::2]):
    try:
        importlib.import_module(name)
    except ModuleNotFoundError as error:
        lost = error.name or '?'
        if (name + '.').startswith(lost + '.') or lost.startswith(name + '.'):
            raise
    except FileNotFoundError as error:
        if str(error.filename).startswith(folder + os.sep):
            raise
    except BaseException:
        pass
os._exit(0)";

/// Prints each requirement in argv that this Python does not have, and fails for one.
///
/// Many Pythons have `packaging` only inside pip. Without it only the names count, and a
/// requirement with a marker counts as there.
const MISSING: &str = r"import importlib.metadata as metadata, re, sys
try:
    from packaging.requirements import Requirement
except ImportError:
    try:
        from pip._vendor.packaging.requirements import Requirement
    except ImportError:
        Requirement = None

def has(text):
    if Requirement is None:
        if ';' in text:
            return True
    else:
        try:
            row = Requirement(text)
        except Exception:
            row = None
        if row is not None:
            try:
                if row.marker and not row.marker.evaluate({'extra': ''}):
                    return True
            except Exception:
                return True
            found = version(row.name)
            return found is not None and row.specifier.contains(found, prereleases=True)
    name = re.match(r'[\w.-]+', text)
    return name is not None and version(name[0]) is not None

def version(name):
    try:
        return metadata.version(name)
    except metadata.PackageNotFoundError:
        return None

lost = [text for text in sys.argv[1:] if not has(text)]
print(', '.join(lost))
sys.exit(1 if lost else 0)";

/// The program that installs. Its name is in the stamp.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Manager {
    Uv,
    Pip,
    Poetry,
    Pipenv,
}

impl Manager {
    const ALL: [Self; 4] = [Self::Uv, Self::Pip, Self::Poetry, Self::Pipenv];

    const fn name(self) -> &'static str {
        match self {
            Self::Uv => "uv",
            Self::Pip => "pip",
            Self::Poetry => "poetry",
            Self::Pipenv => "pipenv",
        }
    }

    /// The installer that made the environment, from its stamp.
    fn of(environment: &Path) -> Option<Self> {
        /// The part of the stamp that names the installer.
        #[derive(Deserialize)]
        struct Stamp {
            manager: String,
        }
        let bytes = vis_lang::fs::read(environment.join(STAMP)).ok()?;
        let stamp: Stamp = serde_json::from_slice(&bytes).ok()?;
        Self::ALL
            .into_iter()
            .find(|manager| manager.name() == stamp.manager)
    }
}

/// What the project declares.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kind {
    /// A uv project: `uv.lock` or `[tool.uv]`.
    Uv,
    Poetry,
    /// Only `[project]`. Its installer must not leave a lock file.
    Declared,
    Requirements,
    Pipenv,
}

/// The commands of one installer.
#[derive(Default)]
struct Steps {
    /// Puts a new virtualenv into the project.
    env: Option<(&'static str, &'static str)>,
    install: Vec<Argv>,
    repair: Vec<Argv>,
}

impl Steps {
    fn poetry() -> Self {
        let lock = if cfg!(windows) {
            ["cmd", "/D", "/C", POETRY_LOCK].as_slice()
        } else {
            &["sh", "-c", POETRY_LOCK]
        };
        Self {
            env: Some(("POETRY_VIRTUALENVS_IN_PROJECT", "true")),
            install: vec![
                words(lock),
                words(&["poetry", "install", "--no-interaction"]),
            ],
            repair: Vec::new(),
        }
    }
}

/// A project with dependency files.
#[derive(Debug)]
struct Project {
    /// The root of the uv workspace for a member of one.
    root: PathBuf,
    kind: Kind,
    manifest: Manifest,
}

impl Project {
    /// The project at `root`, or `None` when it declares no dependencies.
    fn at(root: &Path) -> Option<Self> {
        let root = workspace_above(root).unwrap_or_else(|| root.to_owned());
        let manifest = Manifest::read(&root);
        let has = |name: &str| root.join(name).file_exists();
        // uv takes a `pyproject.toml` with only settings too, and leaves an empty
        // `.venv` and a `uv.lock` behind.
        let is_installable = manifest.project.is_some() || manifest.is_workspace();
        let kind = if is_installable && (has("uv.lock") || manifest.tool.uv.is_some()) {
            Kind::Uv
        } else if has("poetry.lock") || manifest.tool.poetry.is_some() {
            Kind::Poetry
        } else if manifest.project.is_some() {
            Kind::Declared
        } else if has("requirements.txt") {
            Kind::Requirements
        } else if has("Pipfile") {
            Kind::Pipenv
        } else {
            return None;
        };
        Some(Self {
            root,
            kind,
            manifest,
        })
    }

    /// The packages on this disk: the project, the members of its uv workspace, and the
    /// folders that `[tool.uv.sources]` names.
    fn local(&self) -> Vec<Package> {
        let mut all = vec![Package::new(self.root.clone(), self.manifest.clone())];
        if self.kind == Kind::Uv {
            all.extend(
                members(&self.root, &self.manifest)
                    .into_iter()
                    .map(Package::at),
            );
        }
        let sources: Vec<PathBuf> = all.iter().flat_map(Package::sources).collect();
        for folder in sources {
            if all.iter().all(|known| known.folder != folder) {
                all.push(Package::at(folder));
            }
        }
        all
    }

    /// The files that decide what is installed. Absent ones count too.
    fn inputs(&self, local: &[Package], python: PathBuf) -> Vec<PathBuf> {
        let mut found: BTreeSet<PathBuf> = local.iter().flat_map(Package::files).collect();
        let names: &[&str] = match self.kind {
            Kind::Uv => &["uv.lock", "uv.toml", ".python-version"],
            Kind::Poetry => &["poetry.lock", "poetry.toml"],
            Kind::Declared => &[],
            Kind::Requirements => &REQUIREMENTS,
            Kind::Pipenv => &["Pipfile", "Pipfile.lock"],
        };
        found.extend(names.iter().map(|name| self.root.join(name)));
        if self.kind == Kind::Requirements {
            for name in REQUIREMENTS {
                included(&self.root.join(name), &mut found);
            }
        }
        // It is a link, and it is dead when the base Python goes away.
        found.insert(python);
        found.into_iter().collect()
    }

    /// What `pip install` and `uv pip install` get.
    fn packages(&self) -> Argv {
        if self.kind == Kind::Requirements {
            return REQUIREMENTS
                .iter()
                .filter(|name| self.root.join(name).file_exists())
                .flat_map(|name| words(&["-r", name]))
                .collect();
        }
        let mut packages = if self.manifest.is_package() {
            words(&["-e", "."])
        } else {
            self.manifest.dependencies()
        };
        packages.extend(self.manifest.development());
        packages
    }

    /// `named` is the Python of pyenv that `.python-version` names. uv does not know it.
    fn uv_sync(&self, reinstall: Argv, named: &[String]) -> Steps {
        // A plain sync removes the pytest and ruff that `provision` installed.
        let mut sync = words(&["uv", "sync", "--quiet", "--inexact"]);
        if self.manifest.is_workspace() {
            sync.push("--all-packages".into());
        }
        sync.extend(named.iter().flat_map(|python| words(&["--python", python])));
        Steps {
            env: None,
            repair: vec![[sync.clone(), reinstall].concat()],
            install: vec![sync],
        }
    }

    /// `venv` is the folder of a new virtualenv.
    fn uv_pip(&self, python: &str, venv: Option<&str>, reinstall: Argv, named: &[String]) -> Steps {
        let mut steps = Steps::default();
        if let Some(venv) = venv {
            let make = ["uv", "venv", "--quiet", "--allow-existing", venv];
            let named = named.iter().flat_map(|python| words(&["--python", python]));
            steps
                .install
                .push(words(&make).into_iter().chain(named).collect());
        }
        let packages = self.packages();
        if !packages.is_empty() {
            let pip = words(&["uv", "pip", "install", "--quiet", "--python", python]);
            steps
                .repair
                .push([pip.clone(), reinstall, packages.clone()].concat());
            steps.install.push([pip, packages].concat());
        }
        steps
    }

    /// `venv` is the folder of a new virtualenv, and `base` starts the Python that makes it.
    fn pip(&self, python: &str, venv: Option<&str>, base: &[String]) -> Steps {
        let mut steps = Steps::default();
        if let Some(venv) = venv {
            let make = [base.to_vec(), words(&["-m", "venv", venv])].concat();
            steps.install.push(make);
        }
        let pip = words(&[python, "-m", "pip", "install", "--quiet"]);
        if self.manifest.is_package() {
            let again = [
                "--force-reinstall",
                "--no-deps",
                "--no-cache-dir",
                "-e",
                ".",
            ];
            steps.repair.push([pip.clone(), words(&again)].concat());
        }
        let packages = self.packages();
        if !packages.is_empty() {
            steps.install.push([pip, packages].concat());
        }
        steps
    }

    /// How `manager` installs this project into `environment`. `base` is the Python
    /// for a new virtualenv, when the manager does not find it itself.
    fn recipe(
        &self,
        manager: Manager,
        environment: PathBuf,
        is_new: bool,
        base: &[String],
    ) -> Recipe {
        let local = self.local();
        let python = python_in(&environment).unwrap_or_else(|| environment.join(PYTHON));
        let python = python.to_string_lossy();
        let place = environment.to_string_lossy();
        let built: Vec<&Package> = local
            .iter()
            .filter(|package| package.manifest.is_package())
            .collect();
        let reinstall: Argv = built
            .iter()
            .filter_map(|package| package.name())
            .flat_map(|name| words(&["--reinstall-package", name]))
            .collect();
        let mut steps = match (manager, self.kind) {
            (Manager::Uv, Kind::Uv) => self.uv_sync(reinstall, base),
            (Manager::Uv, _) => self.uv_pip(&python, is_new.then_some(&place), reinstall, base),
            (Manager::Pip, _) => self.pip(&python, is_new.then_some(&place), base),
            (Manager::Poetry, _) => Steps::poetry(),
            (Manager::Pipenv, _) => Steps {
                env: Some(("PIPENV_VENV_IN_PROJECT", "1")),
                install: vec![words(&["pipenv", "install", "--dev"])],
                repair: Vec::new(),
            },
        };
        if environment.parent() != Some(&self.root) {
            // The person keeps this environment outside the project.
            steps.env = None;
        }
        let mut verify = words(&[&python, "-I", "-c", IMPORTS]);
        if !matches!(self.kind, Kind::Requirements | Kind::Pipenv) {
            for (module, folder) in built.iter().filter_map(|package| package.module()) {
                verify.extend([module, folder.to_string_lossy().into_owned()]);
            }
        }
        Recipe {
            manager: manager.name().into(),
            setting: SETTING,
            inputs: self.inputs(&local, environment.join(PYTHON)),
            env: steps
                .env
                .into_iter()
                .map(|(name, value)| (name.into(), value.into()))
                .collect(),
            install: steps.install,
            verify: vec![verify],
            repair: if built.is_empty() {
                Vec::new()
            } else {
                steps.repair
            },
            // An environment without a stamp can miss a package, so the first call installs.
            is_current: false,
            environment,
        }
    }

    /// Each requirement of the project and of its packages. `None` when a line names no
    /// package, such as a bare URL.
    fn requirements(&self) -> Option<Argv> {
        let mut found = Vec::new();
        match self.kind {
            Kind::Requirements => {
                let mut seen = BTreeSet::new();
                for name in REQUIREMENTS {
                    listed(&self.root.join(name), &mut seen, &mut found)?;
                }
            }
            Kind::Pipenv => found = Pipfile::read(&self.root).packages(),
            Kind::Uv | Kind::Poetry | Kind::Declared => {
                for package in self.local() {
                    found.extend(package.manifest.dependencies());
                    found.extend(package.manifest.development());
                    if package.manifest.is_package() {
                        found.push(package.name()?.to_owned());
                    }
                }
            }
        }
        Some(found)
    }

    /// The virtualenv in the project, when it has an interpreter.
    fn virtualenv(&self) -> Option<PathBuf> {
        // `uv sync` knows only the first one.
        let names = if self.kind == Kind::Uv {
            &FOLDERS[..1]
        } else {
            &FOLDERS
        };
        names
            .iter()
            .map(|name| self.root.join(name))
            .find(|folder| python_in(folder).is_some())
    }

    /// The Python that the files of the project ask for.
    fn wanted(&self) -> Wanted {
        Wanted::at(&self.root, &self.manifest)
    }

    /// The answer for an environment whose Python the project does not accept. An install
    /// would fail, or the manager would delete the environment.
    fn kept(&self, root: &Path, environment: &Path) -> Option<Plan> {
        let version = Version::of_environment(environment)?;
        let wanted = self.wanted();
        let limits = wanted.broken_by(&version)?;
        let place = place_of(root, environment, Some(self.kind));
        let note = format!(
            "Dependencies NOT checked: the environment from {place} has Python {}, and the project requires {limits}. Vis keeps it and installs nothing into it. Remove {} to get a new one.",
            version.short(),
            environment.display()
        );
        let python = Chosen::of_environment(python_in(environment)?, environment, &place);
        Some(Plan::Kept(python, note))
    }

    /// The Python for a new virtualenv. uv, Poetry and Pipenv find a version themselves, but
    /// uv does not know the names of pyenv.
    async fn base(&self, cx: &CallContext, manager: Manager, is_new: bool) -> Result<Argv, Error> {
        let wanted = self.wanted();
        let is_needed = manager == Manager::Pip || manager == Manager::Uv && wanted.is_named();
        if !is_new || !is_needed {
            return Ok(Vec::new());
        }
        match interpreter::system_python(cx, &self.root, &wanted).await {
            Ok(python) => Ok(python.argv()),
            // uv takes another Python then.
            Err(_) if manager == Manager::Uv => Ok(Vec::new()),
            Err(error) => Err(error),
        }
    }

    /// The command that takes the newest versions that the files allow. For a lock file it
    /// changes only that file.
    fn upgrade(&self, recipe: &Recipe) -> Option<Argv> {
        match self.kind {
            Kind::Uv if recipe.manager == Manager::Uv.name() => {
                Some(words(&["uv", "lock", "--upgrade"]))
            }
            Kind::Poetry => Some(words(&["poetry", "update", "--lock", "--no-interaction"])),
            Kind::Pipenv => Some(words(&["pipenv", "update", "--dev"])),
            Kind::Uv | Kind::Declared | Kind::Requirements => {
                if self.packages().is_empty() {
                    return None;
                }
                let mut argv = recipe.install.last()?.clone();
                argv.push("--upgrade".into());
                Some(argv)
            }
        }
    }
}

fn words(words: &[&str]) -> Argv {
    words.iter().map(|word| (*word).to_owned()).collect()
}

/// One line of a requirements file.
enum Line {
    /// `-r`: more requirements.
    Include(PathBuf),
    /// `-c`: limits for versions, no requirements.
    Limit(PathBuf),
    /// A package in a folder.
    Local(PathBuf),
    /// `name>=1`, or the text of a URL.
    Named(String),
}

fn lines(path: &Path) -> Vec<Line> {
    let text = vis_lang::fs::read_to_string(path).unwrap_or_default();
    let folder = path.parent().unwrap_or(path);
    text.replace("\\\r\n", " ")
        .replace("\\\n", " ")
        .lines()
        .filter_map(|line| {
            let line = line.split(" #").next().unwrap_or(line).trim();
            if line.is_empty() || line.starts_with('#') {
                return None;
            }
            let after = |flags: &[&str]| {
                let rest = flags.iter().find_map(|flag| line.strip_prefix(flag))?;
                Some(rest.trim_start_matches(['=', ' ']))
            };
            if let Some(name) = after(&["--requirement", "-r"]) {
                return Some(Line::Include(folder.join(name)));
            }
            if let Some(name) = after(&["--constraint", "-c"]) {
                return Some(Line::Limit(folder.join(name)));
            }
            let editable = after(&["--editable", "-e"]);
            if editable.is_none() && line.starts_with('-') {
                return None;
            }
            let line = editable.unwrap_or(line);
            // `--hash` and other options of one requirement.
            let line = line.split(" --").next().unwrap_or(line).trim();
            let local = plain(&folder.join(line.split('[').next().unwrap_or(line)));
            if local.dir_exists() && (editable.is_some() || line.starts_with(['.', '/'])) {
                return Some(Line::Local(local));
            }
            Some(Line::Named(line.to_owned()))
        })
        .collect()
}

/// Every file that `path` brings into the install.
fn included(path: &Path, found: &mut BTreeSet<PathBuf>) {
    for line in lines(path) {
        match line {
            Line::Include(file) | Line::Limit(file) => {
                if found.insert(file.clone()) {
                    included(&file, found);
                }
            }
            Line::Local(folder) => found.extend(Package::at(folder).files()),
            Line::Named(_) => {}
        }
    }
}

/// Every requirement in `path` and the files that it includes. `None` when one has no name.
fn listed(path: &Path, seen: &mut BTreeSet<PathBuf>, found: &mut Argv) -> Option<()> {
    if !seen.insert(path.to_owned()) {
        return Some(());
    }
    for line in lines(path) {
        match line {
            Line::Include(file) => listed(&file, seen, found)?,
            Line::Limit(_) => {}
            Line::Local(folder) => found.push(Package::at(folder).name()?.to_owned()),
            Line::Named(text) => {
                let is_url = text.contains("://") && !text.contains('@')
                    || text.starts_with("git+")
                    || text.starts_with(['.', '/']);
                found.push(match text.split_once("#egg=") {
                    Some((_, name)) => name.split('&').next()?.to_owned(),
                    None if is_url => return None,
                    None => text,
                });
            }
        }
    }
    Some(())
}

/// The root of the uv workspace that has `root` as a member.
fn workspace_above(root: &Path) -> Option<PathBuf> {
    if !root.join("pyproject.toml").file_exists() {
        return None;
    }
    root.ancestors()
        .skip(1)
        .find(|above| {
            above.join("pyproject.toml").file_exists()
                && members(above, &Manifest::read(above))
                    .iter()
                    .any(|member| member == root)
        })
        .map(Path::to_owned)
}

/// The interpreter of the virtualenv in `folder`, at an absolute path.
///
/// Never resolved: `.venv/bin/python3` is a link chain that ends at the base
/// installation, and following it leaves the virtualenv.
pub(crate) fn python_in(folder: &Path) -> Option<PathBuf> {
    [
        "bin/python",
        "bin/python3",
        "Scripts/python.exe",
        "Scripts/python3.exe",
    ]
    .iter()
    .map(|name| folder.join(name))
    .find(|path| path.file_exists())
}

/// The interpreter of the virtualenv of the project at `root`, from its files alone.
#[must_use]
pub fn venv_python(root: &Path) -> Option<PathBuf> {
    let own = |root: &Path| FOLDERS.iter().find_map(|name| python_in(&root.join(name)));
    own(root).or_else(|| own(&workspace_above(root)?))
}

/// The interpreter in the virtualenv of the project at `root`, with its name.
pub(crate) fn own_python(root: &Path) -> Option<Chosen> {
    let python = venv_python(root)?;
    let folder = python.parent()?.parent()?.to_owned();
    let place = place_of(root, &folder, None);
    Some(Chosen::of_environment(python, &folder, &place))
}

/// How a text names the environment in `folder` for the project at `root`.
fn place_of(root: &Path, folder: &Path, kind: Option<Kind>) -> String {
    if let Ok(name) = folder.strip_prefix(root) {
        return name.display().to_string();
    }
    match kind {
        Some(Kind::Poetry) => "Poetry".into(),
        Some(Kind::Pipenv) => "Pipenv".into(),
        Some(Kind::Uv | Kind::Declared | Kind::Requirements) | None => {
            format!("the uv workspace {}", folder.display())
        }
    }
}

/// The environment of a project after [`prepare`].
#[derive(Debug, Default)]
pub struct Ready {
    /// What happened, for the reader of the result.
    pub prepared: Prepared,
    /// The interpreter of the project. Without one the tools take the system Python.
    pub python: Option<Chosen>,
}

impl Ready {
    /// The interpreter that runs the project.
    ///
    /// # Errors
    /// No supported interpreter exists, or the host refused a probe.
    pub async fn interpreter(&self, cx: &CallContext, root: &Path) -> Result<Chosen, Error> {
        match &self.python {
            Some(python) => Ok(python.clone()),
            None => interpreter::choose(cx, root).await,
        }
    }
}

/// What a call has to do for the environment.
enum Plan {
    /// The project declares nothing.
    Nothing,
    /// The Python without a virtualenv has all the packages.
    System(Chosen),
    /// The virtualenv has a Python that the project does not accept. The text says so.
    Kept(Chosen, String),
    Install(Box<Work>),
}

/// The install of a project into its virtualenv.
struct Work {
    project: Project,
    recipe: Recipe,
    /// The project has no finished virtualenv.
    is_new: bool,
}

/// Make the environment of the project at `root` ready.
///
/// # Errors
/// There is no supported Python, or the host refused a step.
pub async fn prepare(cx: &CallContext, root: &Path) -> Result<Ready, Error> {
    match plan(cx, root).await? {
        Plan::Nothing => Ok(Ready {
            prepared: Prepared::Ready,
            python: own_python(root),
        }),
        Plan::Kept(python, note) => Ok(Ready {
            prepared: Prepared::Stale(note),
            python: Some(python),
        }),
        Plan::System(python) => Ok(Ready {
            prepared: Prepared::Ready,
            python: Some(python),
        }),
        Plan::Install(work) => install(cx, root, &work).await,
    }
}

async fn install(cx: &CallContext, root: &Path, work: &Work) -> Result<Ready, Error> {
    let Work {
        project,
        recipe,
        is_new,
    } = work;
    if *is_new {
        // An install that stops half-way leaves this file and no stamp.
        let state = cx.state_dir().await?;
        vis_lang::fs::create_dir_all(&state)?;
        vis_lang::fs::write(unfinished(&state, &recipe.environment), "")?;
    }
    let done = vis_lang::prepare(cx, &project.root, recipe).await;
    if !*is_new || recipe.environment.join(STAMP).file_exists() {
        return Ok(Ready {
            prepared: done?,
            python: python_in(&recipe.environment).map(|python| {
                let place = place_of(root, &recipe.environment, Some(project.kind));
                Chosen::of_environment(python, &recipe.environment, &place)
            }),
        });
    }
    let said = match &done {
        Ok(prepared) => prepared.note().unwrap_or_default(),
        Err(Error::Handler(fault)) if fault.code == "environment-failed" => &fault.message,
        Err(_) => return done.map(|_| Ready::default()),
    };
    let Ok(system) = interpreter::system_python(cx, &project.root, &project.wanted()).await else {
        return done.map(|prepared| Ready {
            prepared,
            python: None,
        });
    };
    let manager = &recipe.manager;
    let (note, why) = match said.split_once('\n') {
        Some((_, output)) => (
            format!(
                "Dependencies NOT installed: {manager} could not make the environment of the project.\n{output}"
            ),
            format!("{manager} could not install the dependencies, so packages can be missing"),
        ),
        None => (
            said.to_owned(),
            format!("the setting {SETTING} is off, so packages can be missing"),
        ),
    };
    Ok(Ready {
        prepared: Prepared::Stale(note),
        python: Some(system.because(&why)),
    })
}

/// The file that says that Vis started to make this virtualenv.
fn unfinished(state: &Path, environment: &Path) -> PathBuf {
    state.join(format!("{}.started", crate::repl::id_of(environment)))
}

/// The Python without a virtualenv, when it has each requirement of the project.
///
/// The stamp of this answer is in a folder of the state, so a ready project starts no
/// program for it.
async fn system(
    cx: &CallContext,
    project: &Project,
    folder: PathBuf,
) -> Result<Option<Chosen>, Error> {
    let Some(requirements) = project.requirements() else {
        return Ok(None);
    };
    let Ok(system) = interpreter::system_python(cx, &project.root, &project.wanted()).await else {
        return Ok(None);
    };
    let python = &system.python;
    vis_lang::fs::create_dir_all(&folder)?;
    let recipe = Recipe {
        manager: python.to_string_lossy().into_owned(),
        setting: SETTING,
        inputs: project.inputs(&project.local(), python.clone()),
        verify: vec![[system.argv(), words(&["-c", MISSING]), requirements].concat()],
        environment: folder,
        ..Recipe::default()
    };
    let prepared = vis_lang::prepare(cx, &project.root, &recipe).await?;
    Ok((!matches!(prepared, Prepared::Stale(_)))
        .then(|| system.because("it has all the requirements")))
}

/// Take the newest versions that the files of the project allow.
///
/// # Errors
/// Installs are off, there is no supported Python, or the host refused a step.
pub async fn upgrade(cx: &CallContext, root: &Path) -> Result<Ready, Error> {
    if !cx.setting_or(SETTING, true).await? {
        return Err(Error::fault(
            "dependency-sync-off",
            "upgrade installs dependencies, and the setting sync_dependencies is off. Turn it on, then call py.repl_start(upgrade=True).",
            None,
        ));
    }
    let mut ready = prepare(cx, root).await?;
    let work = match plan(cx, root).await? {
        Plan::Install(work) if !work.is_new => work,
        Plan::System(python) => {
            ready.prepared = Prepared::Stale(format!(
                "Dependencies NOT upgraded: the project has no virtualenv, and Vis does not change the packages of {}.",
                python.label
            ));
            return Ok(ready);
        }
        // There is nothing to upgrade, or the note says so.
        Plan::Nothing | Plan::Kept(..) | Plan::Install(_) => return Ok(ready),
    };
    let Work {
        project, recipe, ..
    } = &*work;
    let Some(argv) = project.upgrade(recipe) else {
        return Ok(ready);
    };
    let manager = &recipe.manager;
    let mut run = vis_lang::run(cx, argv)
        .cwd(&project.root)
        .timeout(UPGRADE_TIMEOUT);
    for (name, value) in &recipe.env {
        run = run.env(name, value);
    }
    let failed = match run.await {
        Ok(done) if done.is_ok() => None,
        Ok(done) => Some(done.failure_details(&project.root)),
        Err(error) => Some(error.to_string()),
    };
    if let Some(said) = failed {
        ready.prepared = Prepared::Stale(format!(
            "Dependencies NOT upgraded: {manager} failed. This run uses the old environment.\n{said}"
        ));
        return Ok(ready);
    }
    // A new lock file starts the install.
    ready = install(cx, root, &work).await?;
    if !matches!(ready.prepared, Prepared::Stale(_)) {
        ready.prepared = Prepared::Installed(format!(
            "Dependencies upgraded with {manager} to the newest versions that the project files allow."
        ));
    }
    Ok(ready)
}

/// The installer for `environment`, and whether its program is there.
async fn choose(
    cx: &CallContext,
    project: &Project,
    environment: &Path,
) -> Result<(Manager, bool), Error> {
    let known = Manager::of(environment);
    let has = async |name: &str| shell::which(cx, name).await.map(|path| path.is_some());
    Ok(match (project.kind, known) {
        (Kind::Poetry, Some(Manager::Poetry)) => (Manager::Poetry, true),
        (Kind::Poetry, _) => (Manager::Poetry, has("poetry").await?),
        (Kind::Pipenv, Some(Manager::Pipenv)) => (Manager::Pipenv, true),
        (Kind::Pipenv, _) => (Manager::Pipenv, has("pipenv").await?),
        (_, Some(manager @ (Manager::Uv | Manager::Pip))) => (manager, true),
        _ if has("uv").await? => (Manager::Uv, true),
        // Only uv knows what a workspace without `[project]` means.
        (Kind::Uv, _) if project.manifest.project.is_none() => (Manager::Uv, false),
        _ => (Manager::Pip, false),
    })
}

/// A program starts only when no stamp says that the project is ready.
async fn plan(cx: &CallContext, root: &Path) -> Result<Plan, Error> {
    let Some(project) = Project::at(root) else {
        return Ok(Plan::Nothing);
    };
    let at = project.root.as_path();
    let state = cx.state_dir().await?;
    let is_finished = |folder: &PathBuf| {
        folder.join(STAMP).file_exists() || !unfinished(&state, folder).file_exists()
    };
    let own = project.virtualenv().filter(is_finished);
    let answer = state.join(format!("{}.system", crate::repl::id_of(at)));
    if own.is_none()
        && answer.join(STAMP).file_exists()
        && let Some(python) = system(cx, &project, answer.clone()).await?
    {
        return Ok(Plan::System(python));
    }
    let environment = match (own, project.kind) {
        (Some(own), _) => own,
        (None, Kind::Poetry) => outside(cx, at, &["poetry", "env", "info", "--path"]).await?,
        (None, Kind::Pipenv) => outside(cx, at, &["pipenv", "--venv"]).await?,
        _ => at.join(".venv"),
    };
    let is_new = python_in(&environment).is_none() || !is_finished(&environment);
    if !is_new && let Some(kept) = project.kept(root, &environment) {
        return Ok(kept);
    }
    let (manager, is_there) = choose(cx, &project, &environment).await?;
    let can_be_system = matches!(project.kind, Kind::Declared | Kind::Requirements) || !is_there;
    if is_new
        && can_be_system
        && let Some(python) = system(cx, &project, answer).await?
    {
        return Ok(Plan::System(python));
    }
    let base = project.base(cx, manager, is_new).await?;
    let mut recipe = project.recipe(manager, environment, is_new, &base);
    if manager == Manager::Poetry && !is_there {
        // The shell of the lock step would hide the name of the missing program.
        recipe.install.remove(0);
    }
    Ok(Plan::Install(Box::new(Work {
        project,
        recipe,
        is_new,
    })))
}

/// The virtualenv of a tool that can keep it outside the project. `probe` asks the tool.
/// That is slow, so a file keeps the answer. A project without one gets `.venv`.
async fn outside(cx: &CallContext, root: &Path, probe: &[&str]) -> Result<PathBuf, Error> {
    let own = root.join(".venv");
    if own.dir_exists() {
        return Ok(own);
    }
    let state = cx.state_dir().await?;
    let note = state.join(format!("{}.environment", crate::repl::id_of(root)));
    let is_venv = |path: &Path| path.is_absolute() && path.join("pyvenv.cfg").file_exists();
    if let Ok(known) = vis_lang::fs::read_to_string(&note)
        && is_venv(Path::new(&known))
    {
        return Ok(known.into());
    }
    let done = vis_lang::run(cx, words(probe))
        .cwd(root)
        .timeout(PROBE_TIMEOUT)
        .await;
    let found = match done {
        Ok(done) if done.is_ok() => PathBuf::from(done.out.trim()),
        _ => return Ok(own),
    };
    if !is_venv(&found) {
        return Ok(own);
    }
    vis_lang::fs::create_dir_all(&state)?;
    vis_lang::fs::write(&note, found.to_string_lossy().as_bytes())?;
    Ok(found)
}

/// The interpreter of the virtualenv that Poetry keeps for the project.
///
/// # Errors
/// The host refused a step.
pub(crate) async fn poetry_python(cx: &CallContext, root: &Path) -> Result<Option<Chosen>, Error> {
    let folder = outside(cx, root, &["poetry", "env", "info", "--path"]).await?;
    Ok(python_in(&folder).map(|python| {
        let place = place_of(root, &folder, Some(Kind::Poetry));
        Chosen::of_environment(python, &folder, &place)
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Place(PathBuf);

    impl Drop for Place {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    fn place(name: &str, files: &[(&str, &str)]) -> Place {
        let path = std::env::temp_dir().join(format!("vis-py-env-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&path);
        std::fs::create_dir_all(&path).unwrap();
        let place = Place(path.canonicalize().unwrap());
        for (name, text) in files {
            let path = place.0.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        place
    }

    fn recipe(root: &Path) -> Recipe {
        let project = Project::at(root).unwrap();
        let environment = project.root.join(".venv");
        project.recipe(Manager::Uv, environment, true, &[])
    }

    #[test]
    fn the_files_name_the_kind_of_the_project() {
        const PROJECT: (&str, &str) = ("pyproject.toml", "[project]\nname = \"a\"\n");
        const SETTINGS: (&str, &str) = ("pyproject.toml", "[tool.ruff]\n[tool.uv]\n");
        let (lock, requirements) = (("uv.lock", ""), ("requirements.txt", "x"));
        for (files, kind) in [
            (vec![], None),
            // `uv sync` would leave an empty environment and a lock file here.
            (vec![SETTINGS], None),
            (vec![SETTINGS, lock], None),
            (vec![SETTINGS, requirements], Some(Kind::Requirements)),
            (vec![PROJECT], Some(Kind::Declared)),
            (vec![PROJECT, requirements], Some(Kind::Declared)),
            (vec![PROJECT, lock], Some(Kind::Uv)),
            (vec![PROJECT, ("poetry.lock", "")], Some(Kind::Poetry)),
            (
                vec![("pyproject.toml", "[tool.poetry]\n")],
                Some(Kind::Poetry),
            ),
            (vec![("Pipfile", "")], Some(Kind::Pipenv)),
        ] {
            let place = place("kind", &files);
            assert_eq!(Project::at(&place.0).map(|p| p.kind), kind, "{files:?}");
        }
    }

    #[test]
    fn a_package_and_its_path_dependency_are_watched_verified_and_reinstalled() {
        let place = place(
            "package",
            &[
                (
                    "app/pyproject.toml",
                    "[build-system]\n[project]\nname = \"vis-agent\"\n[tool.uv.sources]\nmy-lib = {path = \"../lib\", editable = true}\n[tool.hatch.build.hooks.custom]\npath = \"hook.py\"\n[tool.hatch.build.targets.wheel]\npackages = [\"src/blockether\"]\n",
                ),
                ("app/src/blockether/vis/__init__.py", ""),
                (
                    "lib/pyproject.toml",
                    "[build-system]\n[project]\nname = \"my-lib\"\n",
                ),
                ("lib/my_lib/__init__.py", ""),
            ],
        );
        let recipe = recipe(&place.0.join("app"));
        for name in ["app/hook.py", "lib/pyproject.toml", "app/uv.lock"] {
            assert!(recipe.inputs.contains(&place.0.join(name)), "{name}");
        }
        assert_eq!(
            recipe.install,
            [words(&["uv", "sync", "--quiet", "--inexact"])]
        );
        assert_eq!(
            recipe.repair[0][4..],
            words(&[
                "--reinstall-package",
                "vis-agent",
                "--reinstall-package",
                "my-lib"
            ])
        );
        let verified = &recipe.verify[0][4..];
        assert_eq!((&*verified[0], &*verified[2]), ("blockether.vis", "my_lib"));
    }

    #[test]
    fn a_member_uses_the_environment_of_its_workspace() {
        let place = place(
            "member",
            &[
                (
                    "pyproject.toml",
                    "[tool.uv.workspace]\nmembers = [\"packages/*\"]\nexclude = [\"packages/old\"]\n",
                ),
                ("packages/a/pyproject.toml", "[project]\nname = \"a\"\n"),
                ("packages/old/pyproject.toml", "[project]\nname = \"old\"\n"),
                (".venv/bin/python", ""),
            ],
        );
        let member = place.0.join("packages/a");
        assert_eq!(Project::at(&member).unwrap().root, place.0);
        assert_eq!(venv_python(&member), Some(place.0.join(".venv/bin/python")));
        let recipe = recipe(&member);
        assert!(recipe.install[0].contains(&"--all-packages".to_owned()));
        assert!(recipe.inputs.contains(&member.join("pyproject.toml")));
        let old = place.0.join("packages/old");
        assert_eq!(Project::at(&old).unwrap().root, old);
    }

    #[test]
    fn a_declared_project_gets_no_lock_and_its_groups() {
        let place = place(
            "declared",
            &[(
                "pyproject.toml",
                "[project]\nname = \"a\"\ndependencies = [\"x>=1\"]\n[dependency-groups]\ntest = [\"pytest\"]\ndev = [\"mypy\", {include-group = \"test\"}]\n",
            )],
        );
        let recipe = recipe(&place.0);
        assert_eq!(recipe.install[0][..2], ["uv", "venv"]);
        assert!(recipe.install[1].ends_with(&words(&["x>=1", "mypy", "pytest"])));
    }

    #[test]
    fn pip_installs_the_default_groups_of_uv() {
        let place = place(
            "groups",
            &[(
                "pyproject.toml",
                "[project]\nname = \"a\"\n[dependency-groups]\ndev = [\"tox\"]\ntests = [\"pytest\"]\ndocs = [\"sphinx\"]\n[tool.uv]\ndefault-groups = [\"dev\", \"tests\"]\n",
            )],
        );
        assert_eq!(Project::at(&place.0).unwrap().packages(), ["tox", "pytest"]);
    }

    #[test]
    fn a_requirements_file_brings_the_files_that_it_includes() {
        let place = place(
            "included",
            &[
                (
                    "requirements.txt",
                    "-r base/all.txt # shared\n-e ./lib\nx\n",
                ),
                ("base/all.txt", "--constraint=limits.txt\n-r all.txt\n"),
                ("lib/setup.py", ""),
            ],
        );
        let inputs = recipe(&place.0).inputs;
        for name in ["base/all.txt", "base/limits.txt", "requirements-dev.txt"] {
            assert!(inputs.contains(&place.0.join(name)), "{name}: {inputs:?}");
        }
        assert!(inputs.iter().any(|path| path.ends_with("lib/setup.py")));
    }

    #[test]
    fn the_requirements_of_a_project_have_names_or_no_answer() {
        let of = |files: &[(&str, &str)]| {
            let place = place("wanted", files);
            Project::at(&place.0).unwrap().requirements()
        };
        let own = "[build-system]\n[project]\nname = \"a\"\ndependencies = [\"x>=1\"]\n";
        assert_eq!(of(&[("pyproject.toml", own)]).unwrap(), ["x>=1", "a"]);
        let poetry = "[tool.poetry]\npackage-mode = false\n[tool.poetry.dependencies]\npython = \"^3.12\"\nx = \"^1\"\ny = {version = \"1\", optional = true}\n[tool.poetry.group.dev.dependencies]\nz = \"*\"\n";
        assert_eq!(of(&[("pyproject.toml", poetry)]).unwrap(), ["x", "z"]);
        let pipfile = "[packages]\nx = \"*\"\n[dev-packages]\nz = {version = \"*\"}\n";
        assert_eq!(of(&[("Pipfile", pipfile)]).unwrap(), ["x", "z"]);
        let lines = "--index-url https://i\nx==1 \\\n  --hash=sha256:1\n-c limits.txt\nb @ https://b.whl\n-e git+https://g#egg=c\n";
        let files = [("requirements.txt", lines), ("limits.txt", "never")];
        assert_eq!(of(&files).unwrap(), ["x==1", "b @ https://b.whl", "c"]);
        for line in ["https://host/a.whl", "git+ssh://git@host/a", "./gone"] {
            assert_eq!(of(&[("requirements.txt", line)]), None, "{line}");
        }
    }

    #[test]
    fn a_python_names_the_requirements_that_it_does_not_have() {
        let place = place(
            "missing",
            &[(
                "site/demo-1.5.dist-info/METADATA",
                "Metadata-Version: 2.1\nName: demo\nVersion: 1.5\n",
            )],
        );
        // Both ways to read a requirement: with `packaging`, and by its name.
        let packaging = std::process::Command::new("python3")
            .args(["-c", "import pip._vendor.packaging"])
            .status()
            .unwrap()
            .success();
        for (blocked, is_exact) in [
            ("", packaging),
            (
                "sys.modules['pip'] = sys.modules['packaging'] = None\n",
                false,
            ),
        ] {
            let code = format!("import sys\n{blocked}{MISSING}");
            let ask = |requirement: &str| {
                let done = std::process::Command::new("python3")
                    .args(["-c", &code, requirement])
                    .env("PYTHONPATH", place.0.join("site"))
                    .output()
                    .unwrap();
                let said = String::from_utf8(done.stdout).unwrap();
                assert_eq!(done.status.success(), said.trim().is_empty());
                done.status.success()
            };
            assert!(ask("demo") && ask("Demo[extra]>=1") && !ask("vis-absent"));
            assert_eq!(ask("demo>=2"), !is_exact);
            assert!(ask("vis-absent; python_version < '3'"));
        }
    }
}
