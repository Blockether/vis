//! Read the manual pages and the skills for `apropos` and `doc`.

mod projects;
pub use projects::{keep_nested_projects_in, nested_changed, on_nested_projects};

use crate::{Guide, Library};
use serde::Deserialize;
use std::{
    collections::{BTreeSet, HashMap},
    fs,
    io::Read,
    path::{Path, PathBuf},
    sync::{Arc, LazyLock, Mutex, RwLock},
    time::{Duration, Instant, SystemTime},
};
use vis_contract::env::Var;
use vis_gateway_core::skills::{PackageDir, Skill, Source};

const SKILL_LIMIT: u64 = 256 * 1024;
const GUIDES_LIMIT: u64 = 32 * 1024 * 1024;
/// Project skill folders, in the order of the manual.
const PROJECT: &[&str] = &[
    ".vis/skills",
    ".claude/skills",
    ".pi/skills",
    ".agents/skills",
    ".opencode/skills",
    ".opencode/skill",
];
/// Folders that hold installed third-party packages. A skill below one of them
/// ships with a dependency, so its folder is never a nested project.
const DEPENDENCY: &[&str] = &[
    ".venv",
    "venv",
    "site-packages",
    "dist-packages",
    "__pypackages__",
    "node_modules",
    "target",
    ".tox",
    ".nox",
];
/// The most files of one skill folder that a skill names.
const RESOURCE_LIMIT: usize = 256;
const RESOURCE_DEPTH: usize = 8;

/// The manual directory: `VIS_DOCS_DIR`, else `vis-docs` next to the program.
pub fn manual_dir() -> Option<PathBuf> {
    Var::DocsDir.path().or_else(|| {
        std::env::current_exe()
            .ok()
            .and_then(|exe| Some(exe.parent()?.join("vis-docs")))
    })
}

/// What the host knows about the skills of a session: the configuration tiers
/// that it reads, the skill folders of its extension packages and the skills
/// that a switch turns off. The host changes it before each turn.
#[derive(Clone, Debug)]
pub struct SkillView {
    pub global: bool,
    pub project: bool,
    pub packages: Vec<PackageDir>,
    pub disabled: BTreeSet<String>,
}

impl Default for SkillView {
    fn default() -> Self {
        Self {
            global: true,
            project: true,
            packages: Vec::new(),
            disabled: BTreeSet::new(),
        }
    }
}

/// The view that the host and the session worker share.
pub type SkillGate = Arc<RwLock<SkillView>>;

/// The guides of the manual and the skills of the session root and the user.
#[derive(Debug, Clone)]
pub struct NativeLibrary {
    pub manual: Option<PathBuf>,
    pub root: PathBuf,
    pub home: PathBuf,
    pub skills: Option<SkillGate>,
}

impl Library for NativeLibrary {
    fn guides(&self) -> Vec<Guide> {
        let mut out = self.manual.as_deref().map(pages).unwrap_or_default();
        let view = self
            .skills
            .as_ref()
            .map(|gate| {
                gate.read()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .clone()
            })
            .unwrap_or_default();
        for skill in discover(Some(&self.root), &self.home, &view) {
            if view.disabled.contains(&skill.name) {
                continue;
            }
            let file = Path::new(&skill.dir).join("SKILL.md");
            let Some(text) = read_limited(&file, SKILL_LIMIT) else {
                continue;
            };
            let origin = crate::tilde(&file.to_string_lossy(), &self.home);
            out.push(Guide::named_skill(&skill.name, &origin, &text));
        }
        out
    }
}

/// A cached skill list is read again after this time even when no stamp
/// changed: a new nested project or a new bundled file does not change a
/// stamp that the cache keeps.
const RESCAN: Duration = Duration::from_secs(30);
/// The most session roots that the cache keeps.
const CACHED_ROOTS: usize = 64;

/// The time and size of one file or folder, or `None` when it is missing.
type Stamp = (PathBuf, Option<(SystemTime, u64)>);

struct Cached {
    stamps: Vec<Stamp>,
    at: Instant,
    skills: Vec<Skill>,
}

/// The session root, the home, the two source switches and the package folders.
type Key = (
    Option<PathBuf>,
    PathBuf,
    (bool, bool),
    Vec<(String, String, bool)>,
);

static CACHE: LazyLock<Mutex<HashMap<Key, Cached>>> = LazyLock::new(Mutex::default);

/// The skills in their order of precedence. The first skill with a name wins:
/// the project folders from the session root up to its Git root, then the nested
/// projects when the session root is the Git root, then the folders of the user,
/// then the skills of the extension packages as `package/skill`.
///
/// The result is kept for each session root. A change of the time or size of a
/// skill folder, a skill or its `SKILL.md` reads the skills again.
pub fn discover(root: Option<&Path>, home: &Path, view: &SkillView) -> Vec<Skill> {
    let key: Key = (
        root.map(Path::to_owned),
        home.to_owned(),
        (view.global, view.project),
        view.packages
            .iter()
            .map(|dir| (dir.package.clone(), dir.dir.clone(), dir.own_setting))
            .collect(),
    );
    let cache = || {
        CACHE
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    };
    if let Some(entry) = cache().get(&key)
        && entry.at.elapsed() < RESCAN
        && entry.stamps.iter().all(|(path, seen)| stamp(path) == *seen)
    {
        return entry.skills.clone();
    }
    let generation = projects::generation();
    let skills = scan(root, home, view);
    let mut paths = roots(root, home, view);
    for skill in &skills {
        let dir = Path::new(&skill.dir);
        paths.extend(dir.parent().map(Path::to_owned));
        paths.push(dir.to_owned());
        paths.push(dir.join("SKILL.md"));
    }
    paths.sort();
    paths.dedup();
    let stamps = paths
        .into_iter()
        .map(|path| {
            let seen = stamp(&path);
            (path, seen)
        })
        .collect();
    let mut cache = cache();
    if generation != projects::generation() {
        return skills;
    }
    if cache.len() >= CACHED_ROOTS {
        cache.clear();
    }
    cache.insert(
        key,
        Cached {
            stamps,
            at: Instant::now(),
            skills: skills.clone(),
        },
    );
    skills
}

fn stamp(path: &Path) -> Option<(SystemTime, u64)> {
    let meta = fs::metadata(path).ok()?;
    Some((meta.modified().ok()?, meta.len()))
}

/// The folders whose change can add or remove a skill.
fn roots(root: Option<&Path>, home: &Path, view: &SkillView) -> Vec<PathBuf> {
    let mut out = Vec::new();
    if let Some(root) = root.filter(|_| view.project) {
        for owner in ancestors(root) {
            out.extend(PROJECT.iter().map(|rel| owner.join(rel)));
        }
    }
    if view.global {
        out.extend(user_roots(home));
        out.push(home.join(".claude/plugins/cache"));
    }
    out.extend(view.packages.iter().map(|dir| PathBuf::from(&dir.dir)));
    out
}

fn scan(root: Option<&Path>, home: &Path, view: &SkillView) -> Vec<Skill> {
    let mut found: Vec<Skill> = Vec::new();
    let mut add = |skill: Skill| {
        if !found.iter().any(|known| known.name == skill.name) {
            found.push(skill);
        }
    };
    if let Some(root) = root.filter(|_| view.project) {
        let owners = ancestors(root);
        for rel in PROJECT {
            for owner in &owners {
                for skill in folder(&owner.join(rel), Source::Project, Some(owner)) {
                    add(skill);
                }
            }
        }
        if owners.len() == 1 && root.join(".git").exists() {
            for skill in nested(root) {
                add(skill);
            }
        }
    }
    if view.global {
        for root in user_roots(home) {
            for skill in folder(&root, Source::Global, None) {
                add(skill);
            }
        }
    }
    for dir in &view.packages {
        if let Some(skill) = package_skill(dir) {
            add(skill);
        }
    }
    found
}

/// The root and its parents up to the Git root, nearest first. Without a
/// Git root, only the session root.
fn ancestors(root: &Path) -> Vec<PathBuf> {
    let git = root
        .ancestors()
        .position(|dir| dir.join(".git").exists())
        .unwrap_or(0);
    root.ancestors()
        .take(git.saturating_add(1))
        .map(Path::to_owned)
        .collect()
}

/// The skill folders of the user and of the installed Claude Code plugins.
fn user_roots(home: &Path) -> Vec<PathBuf> {
    let mut roots = vec![home.join(".claude/skills")];
    roots.extend(plugin_skills(&home.join(".claude/plugins/cache")));
    roots.extend(
        [
            ".pi/agent/skills",
            ".agents/skills",
            ".config/opencode/skills",
            ".config/opencode/skill",
        ]
        .map(|rel| home.join(rel)),
    );
    roots
}

/// The skills of the projects below a Git root. A directory that holds a file
/// that Git does not ignore is a project candidate. The skill folder itself can
/// be ignored. A candidate below a dependency folder is never a project.
fn nested(root: &Path) -> Vec<Skill> {
    let owners = projects::owners(root);
    let mut out = Vec::new();
    for rel in PROJECT {
        for owner in &owners {
            out.extend(folder(&owner.join(rel), Source::Project, Some(owner)));
        }
    }
    out
}

/// Each `<folder>/<name>/SKILL.md` skill of one skill folder, in name order.
fn folder(root: &Path, source: Source, owner: Option<&Path>) -> Vec<Skill> {
    sorted_dirs(root)
        .into_iter()
        .filter_map(|dir| {
            let text = read_limited(&dir.join("SKILL.md"), SKILL_LIMIT)?;
            let name = dir.file_name()?.to_string_lossy().into_owned();
            let (name, description) = crate::skill_meta(&name, &text)?;
            Some(Skill {
                name,
                description,
                resources: resources(&dir),
                dir: dir.to_string_lossy().into_owned(),
                project: owner.map(|owner| owner.to_string_lossy().into_owned()),
                source,
                package: None,
                own_setting: true,
            })
        })
        .collect()
}

/// A skill that an extension package declares, named `package/skill`.
fn package_skill(dir: &PackageDir) -> Option<Skill> {
    let path = Path::new(&dir.dir);
    let text = read_limited(&path.join("SKILL.md"), SKILL_LIMIT)?;
    let folder = path.file_name()?.to_string_lossy().into_owned();
    let (name, description) = crate::skill_meta(&folder, &text)?;
    if name.contains('/') {
        return None;
    }
    Some(Skill {
        name: format!("{}/{name}", dir.package),
        description,
        resources: resources(path),
        dir: dir.dir.clone(),
        project: None,
        source: Source::Package,
        package: Some(dir.package.clone()),
        own_setting: dir.own_setting,
    })
}

/// The other files of a skill folder, relative to it and in path order.
fn resources(dir: &Path) -> Vec<String> {
    let mut out = Vec::new();
    let mut level = vec![dir.to_owned()];
    for _ in 0..RESOURCE_DEPTH {
        let mut next = Vec::new();
        for parent in level {
            let entries = fs::read_dir(parent)
                .into_iter()
                .flatten()
                .flatten()
                .map(|entry| entry.path());
            for path in entries {
                if path.is_dir() {
                    next.push(path);
                } else if path.file_name().is_some_and(|name| name != "SKILL.md")
                    && let Ok(rel) = path.strip_prefix(dir)
                {
                    out.push(rel.to_string_lossy().replace('\\', "/"));
                }
            }
        }
        level = next;
    }
    out.sort();
    out.truncate(RESOURCE_LIMIT);
    out
}

/// Each `skills` folder of an installed Claude Code plugin, at most four levels down.
fn plugin_skills(cache: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    let mut level = vec![cache.to_owned()];
    for _ in 0..4 {
        let children: Vec<PathBuf> = level.iter().flat_map(|dir| sorted_dirs(dir)).collect();
        let (found, next): (Vec<PathBuf>, Vec<PathBuf>) = children
            .into_iter()
            .partition(|child| child.file_name().is_some_and(|name| name == "skills"));
        out.extend(found);
        level = next;
    }
    out
}

fn sorted_dirs(dir: &Path) -> Vec<PathBuf> {
    let mut dirs: Vec<PathBuf> = fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .map(|entry| entry.path())
        .filter(|path| path.is_dir())
        .collect();
    dirs.sort();
    dirs
}

fn read_limited(path: &Path, limit: u64) -> Option<String> {
    let mut bytes = Vec::new();
    fs::File::open(path)
        .ok()?
        .take(limit.saturating_add(1))
        .read_to_end(&mut bytes)
        .ok()?;
    if u64::try_from(bytes.len()).ok()? > limit {
        return None;
    }
    String::from_utf8(bytes).ok()
}

/// The file `assets/guides.json` that the manual builder writes.
#[derive(Deserialize)]
struct Manual {
    pages: Vec<ManualPage>,
}

#[derive(Deserialize)]
struct ManualPage {
    name: String,
    #[serde(default)]
    title: String,
    md: String,
}

/// The pages of the manual.
fn pages(manual: &Path) -> Vec<Guide> {
    let Some(text) = read_limited(&manual.join("assets/guides.json"), GUIDES_LIMIT) else {
        return Vec::new();
    };
    let Ok(manual) = serde_json::from_str::<Manual>(&text) else {
        return Vec::new();
    };
    let pages = manual.pages.iter();
    pages
        .map(|page| Guide::page(&page.name, &page.title, &page.md))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Condvar;

    #[test]
    fn the_library_reads_the_manual_and_the_first_skill_of_each_name() {
        let temp = std::env::temp_dir().join(format!("vis-library-{}", std::process::id()));
        let _ = fs::remove_dir_all(&temp);
        let (repo, home, manual) = (temp.join("repo"), temp.join("home"), temp.join("manual"));
        let root = repo.join("app");
        let write = |path: PathBuf, text: &str| {
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        };
        fs::create_dir_all(repo.join(".git")).unwrap();
        write(
            manual.join("assets/guides.json"),
            r##"{"pages":[{"name":"jail","title":"Process jail","section":"Guides","md":"# Process jail\n\nThe jail limits files.\n"}]}"##,
        );
        write(
            root.join(".claude/skills/review/SKILL.md"),
            "---\nname: review\ndescription: Review a change.\n---\n# Review\n",
        );
        write(
            repo.join(".agents/skills/release/SKILL.md"),
            "# Release\n\nShip it.\n",
        );
        write(
            home.join(".claude/skills/review/SKILL.md"),
            "---\ndescription: Shadowed.\n---\n",
        );
        write(
            home.join(".claude/plugins/cache/market/tool/1.0/skills/plan/SKILL.md"),
            "# Plan\n\nPlan the work.\n",
        );
        let library = NativeLibrary {
            manual: Some(manual),
            root,
            home: home.clone(),
            skills: None,
        };
        let found: Vec<(String, &str, String)> = library
            .guides()
            .into_iter()
            .map(|guide| (guide.name, guide.kind, guide.summary))
            .collect();
        let _ = fs::remove_dir_all(&temp);
        assert_eq!(
            found,
            [
                ("jail".into(), "guide", "The jail limits files.".into()),
                ("review".into(), "skill", "Review a change.".into()),
                ("release".into(), "skill", "Ship it.".into()),
                ("plan".into(), "skill", "Plan the work.".into()),
            ]
        );
    }

    #[test]
    fn the_git_root_finds_nested_projects_and_packages_and_a_switch_hides_a_skill() {
        let temp = std::env::temp_dir().join(format!("vis-nested-{}", std::process::id()));
        let _ = fs::remove_dir_all(&temp);
        let (repo, home) = (temp.join("repo"), temp.join("home"));
        let write = |path: PathBuf, text: &str| {
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        };
        fs::create_dir_all(&repo).unwrap();
        let git = std::process::Command::new("git")
            .args(["init", "-q"])
            .current_dir(&repo)
            .status()
            .unwrap();
        assert!(git.success());
        let skill = |name: &str| format!("---\ndescription: {name} work.\n---\n# {name}\n");
        write(repo.join(".gitignore"), "build/\n");
        write(repo.join(".agents/skills/root/SKILL.md"), &skill("Root"));
        write(repo.join("apps/web/package.json"), "{}");
        write(
            repo.join("apps/web/.claude/skills/web/SKILL.md"),
            &skill("Web"),
        );
        write(
            repo.join("apps/web/.claude/skills/web/scripts/check.sh"),
            "true",
        );
        write(
            repo.join("build/gen/.agents/skills/ignored/SKILL.md"),
            &skill("Ignored"),
        );
        write(
            repo.join("node_modules/dep/.agents/skills/dep/SKILL.md"),
            &skill("Dep"),
        );
        write(temp.join("pkg/skills/browse/SKILL.md"), &skill("Browse"));
        let mut view = SkillView {
            packages: vec![PackageDir {
                package: "spel".into(),
                dir: temp
                    .join("pkg/skills/browse")
                    .to_string_lossy()
                    .into_owned(),
                own_setting: true,
            }],
            ..SkillView::default()
        };
        // A background walk finds the nested projects. `discover` never waits for it.
        let found = found_later(3, || discover(Some(&repo), &home, &view));
        let rows: Vec<_> = found
            .iter()
            .map(|s| (s.name.as_str(), s.project.clone(), s.resources.clone()))
            .collect();
        let at = |rel: &str| Some(repo.join(rel).to_string_lossy().into_owned());
        assert_eq!(
            rows,
            [
                ("root", Some(repo.to_string_lossy().into_owned()), vec![]),
                ("web", at("apps/web"), vec!["scripts/check.sh".to_owned()]),
                ("spel/browse", None, vec![]),
            ]
        );
        assert_eq!(found[2].source, Source::Package);
        // Below the Git root, only the folders up to the root count.
        let below = discover(Some(&repo.join("apps/web")), &home, &SkillView::default());
        assert_eq!(
            below.iter().map(|s| s.name.as_str()).collect::<Vec<_>>(),
            ["web", "root"]
        );
        view.disabled.insert("web".into());
        let library = NativeLibrary {
            manual: None,
            root: repo.clone(),
            home,
            skills: Some(Arc::new(RwLock::new(view))),
        };
        let names: Vec<String> = library.guides().into_iter().map(|g| g.name).collect();
        let _ = fs::remove_dir_all(&temp);
        assert_eq!(names, ["root", "spel/browse"]);
    }

    /// The skills after a background walk, as soon as there are `count` of them.
    fn found_later(count: usize, find: impl Fn() -> Vec<Skill>) -> Vec<Skill> {
        static WALKED: (Mutex<()>, Condvar) = (Mutex::new(()), Condvar::new());
        on_nested_projects(|| {
            let _walked = WALKED.0.lock();
            WALKED.1.notify_all();
        });
        let walked = WALKED.0.lock().unwrap();
        let limit = Duration::from_secs(60);
        let waited = WALKED
            .1
            .wait_timeout_while(walked, limit, |()| find().len() < count);
        drop(waited);
        find()
    }

    #[test]
    fn a_new_ignored_skill_folder_brings_its_new_project() {
        let temp = std::env::temp_dir().join(format!("vis-new-nested-{}", std::process::id()));
        let _ = fs::remove_dir_all(&temp);
        let (repo, home) = (temp.join("repo"), temp.join("home"));
        let write = |rel: &str, text: &str| {
            let path = repo.join(rel);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        };
        fs::create_dir_all(repo.join(".git")).unwrap();
        write(".gitignore", ".claude/\n");
        write("apps/web/package.json", "{}");
        write("apps/web/.claude/skills/web/SKILL.md", "# Web\n");
        let find = || discover(Some(&repo), &home, &SkillView::default());
        assert_eq!(found_later(1, find).len(), 1);
        write("apps/api/package.json", "{}");
        write("apps/api/.claude/skills/api/SKILL.md", "# Api\n");
        nested_changed(&repo.join("apps/api/.claude/skills/api/SKILL.md"));
        let found = found_later(2, find);
        let _ = fs::remove_dir_all(&temp);
        let names: Vec<_> = found.iter().map(|skill| skill.name.as_str()).collect();
        assert_eq!(names, ["api", "web"]);
    }

    #[test]
    fn a_cached_skill_list_sees_a_new_changed_or_removed_skill() {
        let temp = std::env::temp_dir().join(format!("vis-skill-cache-{}", std::process::id()));
        let _ = fs::remove_dir_all(&temp);
        let (root, home) = (temp.join("work"), temp.join("home"));
        let write = |rel: &str, text: &str| {
            let path = root.join(rel);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        };
        let view = SkillView::default();
        let rows = || {
            discover(Some(&root), &home, &view)
                .into_iter()
                .map(|s| (s.name, s.description))
                .collect::<Vec<_>>()
        };
        write(".vis/skills/one/SKILL.md", "---\ndescription: One.\n---\n");
        assert_eq!(rows(), [("one".into(), "One.".into())]);
        write(".vis/skills/two/SKILL.md", "---\ndescription: Two.\n---\n");
        write(
            ".vis/skills/one/SKILL.md",
            "---\ndescription: One, changed.\n---\n",
        );
        assert_eq!(
            rows(),
            [
                ("one".into(), "One, changed.".into()),
                ("two".into(), "Two.".into())
            ]
        );
        fs::remove_dir_all(root.join(".vis/skills/one")).unwrap();
        let after = rows();
        let _ = fs::remove_dir_all(&temp);
        assert_eq!(after, [("two".into(), "Two.".into())]);
    }
}
