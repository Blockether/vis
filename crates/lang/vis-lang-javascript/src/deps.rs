//! The dependencies of a project: which package manager it uses, where it installs and
//! whether the installed packages are current.
//!
//! The first call reads the project. Each later call compares the size and the time of the
//! files that it read, so a ready project starts no process and parses nothing.
use crate::{
    check,
    json::{self, Manifest},
    look::{Known, Look},
    node::{self, Node},
    pnp, runtime,
};
use serde::Deserialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
    time::{Duration, SystemTime},
};
use vis_extension::{CallContext, Error, Result};
use vis_lang::{
    IGNORED_DIRECTORIES, Prepared, Recipe, Var,
    fs::PathExt as _,
    json::or_default,
    prepare::{Argv, STAMP},
};

/// Yarn 1 and Bun write the lock file this soon after the packages.
const LOCK_DELAY: Duration = Duration::from_secs(2);
/// Files that change what an install does. The lock file is not one of them.
const SETTINGS: [&str; 5] = [
    ".npmrc",
    ".yarnrc",
    ".yarnrc.yml",
    "pnpm-workspace.yaml",
    ".pnpmfile.cjs",
];
const PATCHES: [&str; 2] = ["patches", ".yarn/patches"];
/// The setting that turns installs off.
pub(crate) const SETTING: &str = "sync_javascript_dependencies";
/// The projects that were ready, by the folder of the call.
static READY: Known<PathBuf, ()> = Known::new();
/// The major number of the Node that installed the packages. Native ones fit only that one.
const BUILT_FOR: &str = ".vis-node";

/// What a call did before its own work. Its lines go above the result.
#[derive(Debug, Default)]
pub(crate) struct Told {
    node: Option<String>,
    pub prepared: Prepared,
}

impl Told {
    pub(crate) fn note(&self) -> Option<String> {
        let lines: Vec<_> = self
            .node
            .as_deref()
            .into_iter()
            .chain(self.prepared.note())
            .collect();
        (!lines.is_empty()).then(|| lines.join("\n"))
    }

    /// The words of both, for a call that names several projects.
    pub(crate) fn and(self, other: Self) -> Self {
        Self {
            node: self.node.or(other.node),
            prepared: if other.prepared == Prepared::Ready {
                self.prepared
            } else {
                other.prepared
            },
        }
    }
}

/// Find the Node of the project around `start`, and install its dependencies when they are
/// not current. `runtime` is what the call runs.
///
/// # Errors
/// The project has no installed dependencies, and the package manager could not install them.
pub(crate) async fn prepare(cx: &CallContext, start: &Path, runtime: &str) -> Result<Told> {
    let node = node_note(cx, start, runtime).await;
    let prepared = packages(cx, start).await?;
    Ok(Told { node, prepared })
}

/// [`prepare`] for a tool that can do a part of its work without the dependencies. A failed
/// install becomes the note of the result.
pub(crate) async fn attempt(cx: &CallContext, start: &Path, runtime: &str) -> Result<Told> {
    let node = node_note(cx, start, runtime).await;
    let prepared = match packages(cx, start).await {
        Err(Error::Handler(fault)) => Prepared::Stale(fault.message.clone()),
        other => other?,
    };
    Ok(Told { node, prepared })
}

async fn node_note(cx: &CallContext, start: &Path, runtime: &str) -> Option<String> {
    if runtime == "bun" {
        return None;
    }
    node::note(cx, start).await
}

async fn packages(cx: &CallContext, start: &Path) -> Result<Prepared> {
    if READY.get(&start.to_owned()).is_some() {
        return Ok(Prepared::Ready);
    }
    let mut look = Look::default();
    let Some(project) = Project::find(&mut look, start) else {
        READY.put(start.to_owned(), look, ());
        return Ok(Prepared::Ready);
    };
    let node = node_for(cx, &project, &mut look).await?;
    let major = node.as_ref().and_then(|node| node.release).map(|it| it[0]);
    let node_dir = node.as_ref().and_then(node_dir);
    let is_pnp = project.is_pnp();
    let mut recipe = project.recipe(is_pnp, node_dir.as_deref());
    let record = recipe.environment.join(BUILT_FOR);
    let built_for = built_for(&record);
    let old = built_for.filter(|old| major.is_some_and(|major| major != *old));
    if old.is_some() {
        // Native packages of another Node do not load, so this install is not current.
        vis_lang::fs::remove_file(recipe.environment.join(STAMP)).ok();
        recipe.is_current = false;
        recipe.install.extend(project.rebuild(node_dir.as_deref()));
    }
    for input in &recipe.inputs {
        look.see(input);
    }
    if is_pnp && recipe.is_current {
        // Plug'n'Play makes no such folder, and the stamp and the programs need one.
        vis_lang::fs::create_dir_all(&recipe.environment)?;
    }
    let stamped = modified(&recipe.environment.join(STAMP));
    let is_settled =
        stamped.is_some() && recipe.inputs.iter().all(|path| modified(path) <= stamped);
    // Read the lock file only when an install is likely.
    let lock = (!is_settled).then(|| vis_lang::fs::read(&project.lock).ok());
    let mut prepared = vis_lang::prepare(cx, &project.root, &recipe).await?;
    if let Prepared::Installed(text) = &mut prepared {
        // An install with nothing for this platform makes no folder, and the stamp needs one.
        vis_lang::fs::create_dir_all(&recipe.environment).ok();
        // npm writes the same text again, so compare the text and not the time.
        if lock.is_some_and(|lock| lock != vis_lang::fs::read(&project.lock).ok()) {
            text.push_str(&format!(" It changed {}.", project.lock_name()));
        }
        text.push_str(&built_again(old, major));
    }
    if let Some(major) = major.filter(|major| built_for != Some(*major))
        && !matches!(prepared, Prepared::Stale(_))
    {
        vis_lang::fs::write(&record, major.to_string()).ok();
    }
    if is_pnp {
        link_programs(cx, &project, start, node_dir.as_deref(), &recipe, &mut look).await?;
    }
    if prepared == Prepared::Ready {
        look.see(&recipe.environment.join(STAMP));
        look.see(&record);
        READY.put(start.to_owned(), look, ());
    }
    Ok(prepared)
}

/// The Node of the project. Bun installs without one.
async fn node_for(cx: &CallContext, project: &Project, look: &mut Look) -> Result<Option<Node>> {
    if project.manager == Manager::Bun {
        return Ok(None);
    }
    let (chosen, files) = node::choose(cx, &project.root).await?;
    look.extend(files);
    Ok(Some(chosen))
}

/// The major number of the Node that built the packages.
fn built_for(record: &Path) -> Option<u32> {
    let text = vis_lang::fs::read_to_string(record).ok()?;
    text.trim().parse().ok()
}

fn built_again(old: Option<u32>, new: Option<u32>) -> String {
    match (old, new) {
        (Some(old), Some(new)) => format!(" Built again for Node {new}: it was Node {old}."),
        _ => String::new(),
    }
}

/// Plug'n'Play has no `node_modules/.bin`, so make the programs of the root and of the package.
async fn link_programs(
    cx: &CallContext,
    project: &Project,
    start: &Path,
    node_dir: Option<&Path>,
    recipe: &Recipe,
    look: &mut Look,
) -> Result<()> {
    let folders = BTreeSet::from([project.root.as_path(), project.nearest(start)]);
    let program = project.program(node_dir);
    for dir in folders {
        pnp::link(cx, &project.root, dir, &program, &recipe.env).await?;
        look.see(&pnp::made(dir));
    }
    Ok(())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Manager {
    Npm,
    Pnpm,
    /// Yarn 1.
    Yarn,
    /// Yarn 2 and later.
    ModernYarn,
    Bun,
}

impl Manager {
    fn name(self) -> &'static str {
        match self {
            Self::Npm => "npm",
            Self::Pnpm => "pnpm",
            Self::Yarn | Self::ModernYarn => "yarn",
            Self::Bun => "bun",
        }
    }

    /// Each command keeps a lock file that fits `package.json`, and updates one that does
    /// not. A project without a lock file gets none, except from modern Yarn.
    fn install(self, has_lock: bool) -> &'static [&'static str] {
        match (self, has_lock) {
            // Not `npm ci`: it deletes the packages of programs that run now.
            (Self::Npm, true) => &["install", "--no-audit", "--no-fund"],
            (Self::Npm, false) => &["install", "--no-package-lock", "--no-audit", "--no-fund"],
            // In CI, pnpm and modern Yarn refuse to update the lock file on their own.
            (Self::Pnpm, true) => &[
                "install",
                "--no-frozen-lockfile",
                "--prefer-frozen-lockfile",
                "--config.confirmModulesPurge=false",
            ],
            (Self::Pnpm, false) => &[
                "install",
                "--no-lockfile",
                "--config.confirmModulesPurge=false",
            ],
            (Self::Yarn, true) => &["install", "--non-interactive"],
            (Self::Yarn, false) => &["install", "--non-interactive", "--no-lockfile"],
            (Self::ModernYarn, _) => &["install", "--no-immutable"],
            (Self::Bun, true) => &["install"],
            (Self::Bun, false) => &["install", "--no-save"],
        }
    }

    fn locks(self) -> &'static [&'static str] {
        match self {
            Self::Npm => &["npm-shrinkwrap.json", "package-lock.json"],
            Self::Pnpm => &["pnpm-lock.yaml"],
            Self::Yarn | Self::ModernYarn => &["yarn.lock"],
            Self::Bun => &["bun.lock", "bun.lockb"],
        }
    }

    /// The manager of `dir`: `packageManager`, then the lock file, then a settings file.
    fn of(look: &mut Look, dir: &Path, manifest: &Manifest) -> Self {
        let (name, version) = manifest
            .package_manager
            .split_once('@')
            .unwrap_or((&manifest.package_manager, ""));
        match name {
            "npm" => return Self::Npm,
            "pnpm" => return Self::Pnpm,
            "bun" => return Self::Bun,
            "yarn" if !version.is_empty() => {
                let is_classic = matches!(version.split('.').next(), Some("0" | "1"));
                return if is_classic {
                    Self::Yarn
                } else {
                    Self::ModernYarn
                };
            }
            _ => {}
        }
        let mut has = |name: &str| look.see(&dir.join(name));
        if has("bun.lock") || has("bun.lockb") {
            Self::Bun
        } else if has("pnpm-lock.yaml") {
            Self::Pnpm
        } else if has(".yarnrc.yml") {
            Self::ModernYarn
        } else if has("yarn.lock") || name == "yarn" {
            let lock = look.text(&dir.join("yarn.lock")).unwrap_or_default();
            let is_modern = lock.lines().any(|line| line == "__metadata:");
            if is_modern {
                Self::ModernYarn
            } else {
                Self::Yarn
            }
        } else if !has("package-lock.json")
            && !has("npm-shrinkwrap.json")
            && has("pnpm-workspace.yaml")
        {
            Self::Pnpm
        } else {
            Self::Npm
        }
    }
}

fn has_lock(look: &mut Look, dir: &Path) -> bool {
    [Manager::Npm, Manager::Pnpm, Manager::Yarn, Manager::Bun]
        .iter()
        .flat_map(|manager| manager.locks())
        .any(|name| look.see(&dir.join(name)))
}

/// One package of the project: its folder and its `package.json`.
struct Package {
    dir: PathBuf,
    manifest: Manifest,
}

/// A folder that one install fills.
struct Project {
    root: PathBuf,
    manager: Manager,
    /// The root first, then each package of the workspace.
    packages: Vec<Package>,
    /// The lock file that the manager reads. It can be absent.
    lock: PathBuf,
    settings: Vec<PathBuf>,
}

impl Project {
    /// The project around `start` that has dependencies. Never above the Git root.
    fn find(look: &mut Look, start: &Path) -> Option<Self> {
        let mut found = Vec::new();
        for dir in check::scope(start) {
            let manifest = look.manifest(dir);
            if manifest.is_some() || look.see(&dir.join("pnpm-workspace.yaml")) {
                found.push(Package {
                    dir: dir.to_owned(),
                    manifest: manifest.unwrap_or_default(),
                });
            }
        }
        while !found.is_empty() {
            let at = Self::root_of(look, &found);
            // A folder without dependencies can use those of a folder above it.
            let rest = found.split_off(at.saturating_add(1));
            if let Some(project) = found.pop().and_then(|root| Self::at(look, root)) {
                return Some(project);
            }
            found = rest;
        }
        None
    }

    /// Where the first of `found` gets its packages. The others are above it.
    fn root_of(look: &mut Look, found: &[Package]) -> usize {
        let Some((near, above)) = found.split_first() else {
            return 0;
        };
        let owner = above.iter().position(|top| {
            let globs = globs(look, top);
            near.dir
                .strip_prefix(&top.dir)
                .is_ok_and(|inside| is_member(&globs, inside))
        });
        let owner = owner.or_else(|| {
            // Node also reads the packages of the folders above.
            let needs = near.manifest.needs();
            if needs.is_empty() || has_lock(look, &near.dir) {
                return None;
            }
            above.iter().position(|top| {
                let modules = top.dir.join("node_modules");
                has_lock(look, &top.dir)
                    && needs.keys().all(|name| modules.join(name).entry_exists())
            })
        });
        owner.map_or(0, |at| at.saturating_add(1))
    }

    fn at(look: &mut Look, root: Package) -> Option<Self> {
        let globs = globs(look, &root);
        let mut dirs = BTreeSet::new();
        for glob in globs.iter().filter(|glob| !glob.is_excluded) {
            expand(look, &root.dir, &glob.parts, &mut dirs);
        }
        dirs.remove(&root.dir);
        let dir = root.dir.clone();
        let manager = Manager::of(look, &dir, &root.manifest);
        let mut packages = vec![root];
        for member in dirs {
            let inside = member.strip_prefix(&dir).unwrap_or(&member);
            if is_member(&globs, inside)
                && let Some(manifest) = look.manifest(&member)
            {
                packages.push(Package {
                    dir: member,
                    manifest,
                });
            }
        }
        if packages.iter().all(|one| one.manifest.needs().is_empty()) {
            return None;
        }
        let names = manager.locks();
        let lock = names.iter().find(|name| look.see(&dir.join(name)));
        // npm keeps `package-lock.json`, and Bun `bun.lock`, when there is none.
        let usual = if manager == Manager::Npm {
            names.last()
        } else {
            names.first()
        };
        let lock = dir.join(lock.or(usual)?);
        let mut settings: Vec<_> = SETTINGS.iter().map(|name| dir.join(name)).collect();
        for patches in PATCHES {
            settings.extend(look.entries(&dir.join(patches)));
        }
        Some(Self {
            root: dir,
            manager,
            packages,
            lock,
            settings,
        })
    }

    fn modules(&self) -> PathBuf {
        self.root.join("node_modules")
    }

    fn yarn_setting(&self, key: &str) -> Option<String> {
        let text = vis_lang::fs::read_to_string(self.root.join(".yarnrc.yml")).ok()?;
        yaml_value(&text, key)
    }

    /// Modern Yarn makes no `node_modules` unless the project asks for it.
    fn is_pnp(&self) -> bool {
        self.manager == Manager::ModernYarn
            && self
                .yarn_setting("nodeLinker")
                .is_none_or(|linker| linker == "pnp")
            && !self.modules().join(".yarn-state.yml").file_exists()
    }

    fn lock_name(&self) -> String {
        let name = self.lock.file_name().unwrap_or_default();
        name.to_string_lossy().into_owned()
    }

    /// The package that holds `start`.
    fn nearest(&self, start: &Path) -> &Path {
        let dirs = self.packages.iter().map(|one| one.dir.as_path());
        dirs.filter(|dir| start.starts_with(dir))
            .max_by_key(|dir| dir.components().count())
            .unwrap_or(&self.root)
    }

    fn manifests(&self) -> impl Iterator<Item = PathBuf> {
        self.packages.iter().map(|one| one.dir.join("package.json"))
    }

    fn recipe(&self, is_pnp: bool, node: Option<&Path>) -> Recipe {
        let mut inputs: Vec<_> = self.manifests().collect();
        inputs.push(self.lock.clone());
        inputs.extend(self.settings.iter().cloned());
        inputs.extend(is_pnp.then(|| self.root.join(pnp::MAP)));
        let environment = self.modules();
        // A question about a download would wait for ever.
        let mut env = vec![(Var::CorepackDownloadPrompt.into(), "0".into())];
        // Install scripts must build for the Node that runs the project.
        if node.is_some() {
            env.push((Var::Path.into(), runtime::path_after(node)));
        }
        let words = self.manager.install(self.lock.file_exists());
        let install = self.command(node, words);
        Recipe {
            manager: self.manager.name().into(),
            setting: SETTING,
            // It can read a big lock file, so ask only without a stamp.
            is_current: !environment.join(STAMP).file_exists() && self.is_current(is_pnp),
            environment,
            inputs,
            env,
            install: vec![install],
            ..Recipe::default()
        }
    }

    fn command(&self, node: Option<&Path>, words: &[&str]) -> Argv {
        let mut command = self.program(node);
        command.extend(words.iter().map(|word| (*word).to_owned()));
        command
    }

    /// Build the native packages again. Bun installs them for its own runtime.
    fn rebuild(&self, node: Option<&Path>) -> Option<Argv> {
        let words: &[&str] = match self.manager {
            Manager::Npm | Manager::Pnpm | Manager::ModernYarn => &["rebuild"],
            Manager::Yarn => &["install", "--force", "--non-interactive"],
            Manager::Bun => return None,
        };
        Some(self.command(node, words))
    }

    /// How to start the package manager. npm downloads one that is not installed.
    fn program(&self, node: Option<&Path>) -> Argv {
        let path = runtime::path_after(node);
        let name = self.manager.name();
        let (package, usual) = match self.manager {
            Manager::Npm | Manager::Bun => return vec![name.into()],
            Manager::Pnpm => (name, "latest"),
            Manager::Yarn => (name, "1.22.22"),
            Manager::ModernYarn => ("@yarnpkg/cli-dist", "latest"),
        };
        if self.manager == Manager::ModernYarn {
            if let Some(release) = self.yarn_setting("yarnPath") {
                let release = self.root.join(release);
                return vec!["node".into(), release.to_string_lossy().into_owned()];
            }
        } else if runtime::which(name, &path).is_some() {
            return vec![name.into()];
        }
        // A `yarn` on PATH is Yarn 1 or Corepack, so modern Yarn comes here too.
        let pinned = self
            .packages
            .first()
            .and_then(|root| root.manifest.package_manager.split_once('@'))
            .map(|(_, version)| version.split('+').next().unwrap_or(version));
        let version = pinned.unwrap_or(usual);
        ["npm", "exec", "--yes"]
            .map(str::to_owned)
            .into_iter()
            .chain([
                format!("--package={package}@{version}"),
                "--".into(),
                name.into(),
            ])
            .collect()
    }

    /// A person installed exactly what the files ask for.
    fn is_current(&self, is_pnp: bool) -> bool {
        let modules = self.modules();
        let is_after = |made: Option<SystemTime>, delay: Duration| {
            let locked = made.and_then(|made| made.checked_add(delay));
            made.is_some()
                && modified(&self.lock) <= locked
                && self.manifests().all(|path| modified(&path) <= made)
        };
        let now = Duration::ZERO;
        match self.manager {
            Manager::Npm => {
                let copy = modules.join(".package-lock.json");
                let lock: NpmLock = json::file(self.lock.clone());
                if lock.packages.is_empty() {
                    return is_after(modified(&copy), now);
                }
                // The content tells more than the times, which each checkout changes.
                let is_locked = self.packages.iter().all(|one| {
                    let inside = one.dir.strip_prefix(&self.root).unwrap_or(&one.dir);
                    lock.packages.get(&slashed(inside)).is_some_and(|locked| {
                        locked.wants.needs() == one.manifest.needs()
                            && locked.wants.peer_dependencies == one.manifest.peer_dependencies
                    })
                });
                is_locked && lock.is_installed(&json::file(copy))
            }
            Manager::Pnpm => {
                let read = |path: &Path| vis_lang::fs::read(path).ok();
                let made = modified(&modules.join(".modules.yaml"));
                let installed = read(&modules.join(".pnpm/lock.yaml"));
                installed.is_some()
                    && installed == read(&self.lock)
                    && self.manifests().all(|path| modified(&path) <= made)
            }
            Manager::Yarn => is_after(modified(&modules.join(".yarn-integrity")), LOCK_DELAY),
            Manager::ModernYarn if is_pnp => {
                let map = modified(&self.root.join(pnp::MAP));
                let state = modified(&self.root.join(".yarn/install-state.gz"));
                map.is_some() && is_after(map.max(state), now)
            }
            Manager::ModernYarn => is_after(modified(&modules.join(".yarn-state.yml")), now),
            // Bun leaves no record of an install.
            Manager::Bun => {
                is_after(modified(&modules), LOCK_DELAY)
                    && self.packages.iter().all(|one| {
                        one.manifest.needs().keys().all(|name| {
                            one.dir.join("node_modules").join(name).entry_exists()
                                || modules.join(name).entry_exists()
                                || one.manifest.optional_dependencies.contains_key(*name)
                        })
                    })
            }
        }
    }
}

/// The folder of `node`, when a bare `node` would start another one.
fn node_dir(node: &Node) -> Option<PathBuf> {
    let is_other =
        runtime::which("node", &runtime::path_after(None)).as_ref() != Some(&node.binary);
    let dir = node
        .binary
        .parent()
        .filter(|dir| !dir.as_os_str().is_empty());
    dir.filter(|_| is_other).map(Path::to_owned)
}

fn modified(path: &Path) -> Option<SystemTime> {
    path.meta().ok()?.modified().ok()
}

fn slashed(path: &Path) -> String {
    let parts: Vec<_> = path.iter().map(|part| part.to_string_lossy()).collect();
    parts.join("/")
}

/// `package-lock.json`, and the copy that npm keeps in `node_modules`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct NpmLock {
    packages: BTreeMap<String, NpmPackage>,
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct NpmPackage {
    #[serde(deserialize_with = "or_default")]
    version: String,
    #[serde(deserialize_with = "or_default")]
    resolved: String,
    #[serde(deserialize_with = "or_default")]
    optional: bool,
    #[serde(deserialize_with = "or_default")]
    dev_optional: bool,
    #[serde(flatten)]
    wants: Manifest,
}

impl NpmLock {
    /// `node_modules` has each package of this lock file, and no other one.
    fn is_installed(&self, installed: &Self) -> bool {
        let is_module = |key: &str| key.contains("node_modules/");
        let is_known = |key: &String| !is_module(key) || self.packages.contains_key(key);
        installed.packages.keys().all(is_known)
            && self
                .packages
                .iter()
                .filter(|(key, _)| is_module(key))
                .all(|(key, want)| match installed.packages.get(key) {
                    Some(have) => {
                        (&want.version, &want.resolved) == (&have.version, &have.resolved)
                    }
                    // npm leaves out what is not for this platform.
                    None => want.optional || want.dev_optional,
                })
    }
}

/// One glob of a workspace, in the parts of its path.
struct Glob {
    is_excluded: bool,
    parts: Vec<String>,
}

fn globs(look: &mut Look, package: &Package) -> Vec<Glob> {
    let pnpm = look
        .text(&package.dir.join("pnpm-workspace.yaml"))
        .map(|text| yaml_list(&text, "packages"))
        .unwrap_or_default();
    let written = package.manifest.workspaces.globs().iter().chain(&pnpm);
    let mut globs = Vec::new();
    for glob in written {
        for path in alternatives(glob.trim_start_matches('!')) {
            let parts = path.split('/').filter(|part| !matches!(*part, "" | "."));
            let parts: Vec<_> = parts.map(str::to_owned).collect();
            if !parts.is_empty() {
                globs.push(Glob {
                    is_excluded: glob.starts_with('!'),
                    parts,
                });
            }
        }
    }
    globs
}

/// `a/{b,c}` as `a/b` and `a/c`.
fn alternatives(glob: &str) -> Vec<String> {
    let parts = glob
        .split_once('{')
        .and_then(|(head, rest)| Some((head, rest.split_once('}')?)));
    let Some((head, (names, tail))) = parts else {
        return vec![glob.to_owned()];
    };
    names
        .split(',')
        .flat_map(|name| alternatives(&format!("{head}{}{tail}", name.trim())))
        .collect()
}

fn is_member(globs: &[Glob], inside: &Path) -> bool {
    let parts: Vec<_> = inside.iter().map(|part| part.to_string_lossy()).collect();
    let parts: Vec<&str> = parts.iter().map(AsRef::as_ref).collect();
    let is_matched = |is_excluded| {
        globs
            .iter()
            .any(|glob| glob.is_excluded == is_excluded && matches(&glob.parts, &parts))
    };
    is_matched(false) && !is_matched(true)
}

fn matches(glob: &[String], path: &[&str]) -> bool {
    match (glob.split_first(), path.split_first()) {
        (None, None) => true,
        (Some((part, rest)), _) if part == "**" => {
            matches(rest, path)
                || path
                    .split_first()
                    .is_some_and(|(_, below)| matches(glob, below))
        }
        (Some((part, rest)), Some((name, below))) => fits(part, name) && matches(rest, below),
        (None, Some(_)) | (Some(_), None) => false,
    }
}

/// Whether one name fits one part of a glob, where `*` is any text.
fn fits(part: &str, name: &str) -> bool {
    let Some((head, tail)) = part.split_once('*') else {
        return part == name;
    };
    name.strip_prefix(head).is_some_and(|rest| {
        rest.char_indices()
            .map(|(at, _)| at)
            .chain([rest.len()])
            .any(|at| rest.get(at..).is_some_and(|rest| fits(tail, rest)))
    })
}

/// The folders below `dir` that a glob names and that have a `package.json`.
fn expand(look: &mut Look, dir: &Path, glob: &[String], found: &mut BTreeSet<PathBuf>) {
    let Some((part, rest)) = glob.split_first() else {
        if look.see(&dir.join("package.json")) {
            found.insert(dir.to_owned());
        }
        return;
    };
    let is_deep = part == "**";
    if !is_deep && !part.contains('*') {
        return expand(look, &dir.join(part), rest, found);
    }
    if is_deep {
        expand(look, dir, rest, found);
        if found.contains(dir) {
            // Do not read the sources of a package to find another one in it.
            return;
        }
    }
    for path in look.entries(dir) {
        let name = path.file_name().unwrap_or_default().to_string_lossy();
        let is_source = !name.starts_with('.') && !IGNORED_DIRECTORIES.contains(&&*name);
        let is_folder = || path.link_meta().is_ok_and(|meta| meta.is_dir());
        if is_source && (is_deep || fits(part, &name)) && is_folder() {
            expand(look, &path, if is_deep { glob } else { rest }, found);
        }
    }
}

fn unquoted(text: &str) -> &str {
    let text = text.split(" #").next().unwrap_or(text).trim();
    text.trim_matches(['"', '\''])
}

/// The text of a key at the top of a YAML file. These files need no more of YAML.
fn yaml_value(text: &str, key: &str) -> Option<String> {
    text.lines()
        .find_map(|line| line.strip_prefix(key)?.trim_start().strip_prefix(':'))
        .map(|value| unquoted(value).to_owned())
}

/// The list of a key at the top of a YAML file.
fn yaml_list(text: &str, key: &str) -> Vec<String> {
    let inline = yaml_value(text, key).unwrap_or_default();
    if let Some(inside) = inline.strip_prefix('[').and_then(|it| it.strip_suffix(']')) {
        let items = inside.split(',').map(|item| unquoted(item).to_owned());
        return items.filter(|item| !item.is_empty()).collect();
    }
    text.lines()
        .skip_while(|line| yaml_value(line, key).is_none())
        .skip(1)
        .map(str::trim)
        .filter(|line| !line.is_empty() && !line.starts_with('#'))
        .map_while(|line| line.strip_prefix('-'))
        .map(|item| unquoted(item).to_owned())
        .collect()
}

#[cfg(test)]
mod tests;
