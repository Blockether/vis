//! Read the manual pages and the skills for `apropos` and `doc`.

use serde_json::Value;
use std::{
    fs,
    io::Read,
    path::{Path, PathBuf},
};
use vis_tools::{Guide, Library};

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

/// The manual directory: `VIS_DOCS_DIR`, else `vis-docs` next to the program.
pub fn manual_dir() -> Option<PathBuf> {
    std::env::var_os("VIS_DOCS_DIR")
        .filter(|dir| !dir.is_empty())
        .map(PathBuf::from)
        .or_else(|| {
            std::env::current_exe()
                .ok()
                .and_then(|exe| Some(exe.parent()?.join("vis-docs")))
        })
}

/// The guides of the manual and the skills of the workspace and the user.
#[derive(Debug, Clone)]
pub struct NativeLibrary {
    pub manual: Option<PathBuf>,
    pub workspace: PathBuf,
    pub home: PathBuf,
}

impl Library for NativeLibrary {
    fn guides(&self) -> Vec<Guide> {
        let mut out = self.manual.as_deref().map(pages).unwrap_or_default();
        let mut seen: Vec<String> = Vec::new();
        let found = self
            .skill_roots()
            .iter()
            .flat_map(|root| skills(root, &self.home))
            .collect::<Vec<_>>();
        for skill in found {
            if !seen.contains(&skill.name) {
                seen.push(skill.name.clone());
                out.push(skill);
            }
        }
        out
    }
}

impl NativeLibrary {
    /// The project folders from the workspace up to its Git root, then the
    /// folders of the user.
    fn skill_roots(&self) -> Vec<PathBuf> {
        let mut dirs = vec![self.workspace.clone()];
        let git = self
            .workspace
            .ancestors()
            .position(|dir| dir.join(".git").exists());
        dirs.extend(
            self.workspace
                .ancestors()
                .skip(1)
                .take(git.unwrap_or(0))
                .map(Path::to_owned),
        );
        let mut roots: Vec<PathBuf> = dirs
            .iter()
            .flat_map(|dir| PROJECT.iter().map(move |rel| dir.join(rel)))
            .collect();
        let home = &self.home;
        roots.push(home.join(".claude/skills"));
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

fn skills(root: &Path, home: &Path) -> Vec<Guide> {
    sorted_dirs(root)
        .into_iter()
        .filter_map(|dir| {
            let file = dir.join("SKILL.md");
            let text = read_limited(&file, SKILL_LIMIT)?;
            let folder = dir.file_name()?.to_string_lossy().into_owned();
            let origin = vis_tools::tilde(&file.to_string_lossy(), home);
            Guide::skill(&folder, &origin, &text)
        })
        .collect()
}

/// The pages of `assets/guides.json` that the manual builder writes.
fn pages(manual: &Path) -> Vec<Guide> {
    let Some(text) = read_limited(&manual.join("assets/guides.json"), GUIDES_LIMIT) else {
        return Vec::new();
    };
    let Ok(json) = serde_json::from_str::<Value>(&text) else {
        return Vec::new();
    };
    let text = |page: &Value, key: &str| page.get(key).and_then(Value::as_str).map(str::to_owned);
    json.get("pages")
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(|page| {
            Some(Guide::page(
                &text(page, "name")?,
                &text(page, "title").unwrap_or_default(),
                &text(page, "md")?,
            ))
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_library_reads_the_manual_and_the_first_skill_of_each_name() {
        let temp = std::env::temp_dir().join(format!("vis-library-{}", std::process::id()));
        let _ = fs::remove_dir_all(&temp);
        let (repo, home, manual) = (temp.join("repo"), temp.join("home"), temp.join("manual"));
        let workspace = repo.join("app");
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
            workspace.join(".claude/skills/review/SKILL.md"),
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
            workspace,
            home: home.clone(),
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
}
