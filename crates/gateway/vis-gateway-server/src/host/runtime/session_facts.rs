//! Public host facts for the session context. Read no project file contents.

use std::{
    env, fs,
    path::{Path, PathBuf},
};
use vis_contract::{
    context::{Environment, Host, Project, ProjectKind},
    env::Var,
};
use vis_gateway_core::snapshot::trajectory::iso_timestamp;

/// The time of the computer for code in a block. The prompt never has it.
pub(super) fn clock(now: u64) -> String {
    iso_timestamp(now.min(i64::MAX as u64) as i64)
}

pub(super) async fn environment(root: Option<PathBuf>) -> Environment {
    let shell = env::var_os(Var::Shell);
    let shell = shell.as_deref().and_then(|shell| {
        let name = Path::new(shell).file_name()?.to_str()?;
        Some(name.to_lowercase()).filter(|name| !name.is_empty())
    });
    let project = match root {
        Some(root) => crate::host::spawn_blocking(move || project(&root)).await,
        None => Ok(None),
    };
    Environment {
        project: project.unwrap_or_default(),
        ..Environment::new(Host {
            os: env::consts::OS.into(),
            shell,
        })
    }
}

const LANGUAGES: &[(&str, &[&str])] = &[
    ("clojure", &["deps.edn", "project.clj", "shadow-cljs.edn"]),
    ("typescript", &["package.json"]),
    ("go", &["go.mod"]),
    ("rust", &["Cargo.toml"]),
    ("ruby", &["Gemfile"]),
    ("java", &["pom.xml", "build.gradle"]),
];

fn project(root: &Path) -> Option<Project> {
    let names = fs::read_dir(root).ok()?;
    // Use real entry names even on a case-insensitive file system. For a very
    // large directory, omit the digest instead of guessing its markers.
    let mut markers = Vec::new();
    for (index, entry) in names.enumerate() {
        if index == 4096 {
            return None;
        }
        let name = entry.ok()?.file_name();
        if let Some(name) = name.to_str()
            && (matches!(
                name,
                "bases" | "components" | "packages" | "apps" | "modules" | "crates"
            ) || LANGUAGES.iter().any(|(_, files)| files.contains(&name)))
        {
            markers.push(name.to_owned());
        }
    }
    let has = |name| markers.iter().any(|marker| marker == name);
    let kind = if has("bases") && has("components") {
        ProjectKind::Polylith
    } else if ["packages", "apps", "modules", "crates"]
        .into_iter()
        .any(has)
    {
        ProjectKind::Monorepo
    } else {
        ProjectKind::Single
    };
    let mut languages = LANGUAGES.iter();
    let language = languages.find(|(_, files)| files.iter().copied().any(has));
    Some(Project {
        kind,
        primary_language: language.map(|(language, _)| (*language).into()),
    })
}
