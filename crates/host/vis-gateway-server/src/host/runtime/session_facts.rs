//! Public host facts for the session context. Read no project file contents.

use serde_json::{Value, json};
use std::{
    env, fs,
    path::{Path, PathBuf},
};
use vis_gateway_core::snapshot::trajectory::iso_timestamp;

pub(super) async fn environment(root: Option<PathBuf>, now: u64) -> Value {
    let mut result = json!({"host":{"os":env::consts::OS,"clock":iso_timestamp(now.min(i64::MAX as u64) as i64)}});
    if let Some(shell) = env::var_os("SHELL")
        && let Some(name) = Path::new(&shell).file_name().and_then(|part| part.to_str())
    {
        result["host"]["shell"] = json!(name.to_lowercase());
    }
    if let Some(root) = root
        && let Ok(Some(project)) = crate::host::spawn_blocking(move || project(&root)).await
    {
        result["project"] = project;
    }
    result
}

const LANGUAGES: &[(&str, &[&str])] = &[
    ("clojure", &["deps.edn", "project.clj", "shadow-cljs.edn"]),
    ("typescript", &["package.json"]),
    ("go", &["go.mod"]),
    ("rust", &["Cargo.toml"]),
    ("ruby", &["Gemfile"]),
    ("java", &["pom.xml", "build.gradle"]),
];

fn project(root: &Path) -> Option<Value> {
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
    let mut result = json!({"kind":kind});
    if let Some((language, _)) = LANGUAGES
        .iter()
        .find(|(_, files)| files.iter().copied().any(has))
    {
        result["primary_language"] = json!(language);
    }
    Some(result)
}
