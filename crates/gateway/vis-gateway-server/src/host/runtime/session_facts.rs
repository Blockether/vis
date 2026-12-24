//! Public host facts for the session context. Read no project file contents.

use serde::Serialize;
use serde_json::{Value, json};
use std::{
    env, fs,
    path::{Path, PathBuf},
};
use vis_gateway_core::snapshot::trajectory::iso_timestamp;

pub(super) async fn environment(root: Option<PathBuf>, now: u64) -> Value {
    let shell = env::var_os("SHELL");
    let shell = shell.as_deref().and_then(|shell| {
        let name = Path::new(shell).file_name()?.to_str()?;
        Some(name.to_lowercase())
    });
    let project = match root {
        Some(root) => crate::host::spawn_blocking(move || project(&root)).await,
        None => Ok(None),
    };
    json!(Facts {
        host: Host {
            os: env::consts::OS,
            clock: iso_timestamp(now.min(i64::MAX as u64) as i64),
            shell,
        },
        project: project.unwrap_or_default(),
    })
}

/// The part of the session environment that this host knows.
#[derive(Serialize)]
struct Facts {
    host: Host,
    #[serde(skip_serializing_if = "Option::is_none")]
    project: Option<Project>,
}

#[derive(Serialize)]
struct Host {
    os: &'static str,
    clock: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    shell: Option<String>,
}

#[derive(Serialize)]
struct Project {
    kind: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    primary_language: Option<&'static str>,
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
        "polylith"
    } else if ["packages", "apps", "modules", "crates"]
        .into_iter()
        .any(has)
    {
        "monorepo"
    } else {
        "single"
    };
    let mut languages = LANGUAGES.iter();
    let language = languages.find(|(_, files)| files.iter().copied().any(has));
    Some(Project {
        kind,
        primary_language: language.map(|(language, _)| *language),
    })
}
