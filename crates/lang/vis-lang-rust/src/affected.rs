//! Map the gateway's checkout snapshot to a safe Cargo test scope.
use crate::{checks::directory, tools::row};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};
use vis_extension::{CallContext, Error, ExtensionArgs, HandlerFuture, Tool, schemars};
use vis_lang::{Affected, run};

const METADATA: [&str; 6] = [
    "cargo",
    "metadata",
    "--format-version=1",
    "--offline",
    "--locked",
    "--all-features",
];

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct Args {
    /// Crate or workspace directory, relative to the session root.
    #[serde(default)]
    cwd: String,
}

#[derive(Serialize, schemars::JsonSchema)]
pub(crate) struct Plan {
    pub revision: String,
    pub sequence: u64,
    pub paths: Vec<String>,
    pub complete: bool,
    /// Run all workspace members rather than a subset.
    pub workspace: bool,
    /// Workspace members to test, including dependents.
    pub packages: Vec<String>,
    /// Why the selection widened, or why there are no packages to run.
    pub reason: &'static str,
}

pub(crate) async fn plan(cx: &CallContext, cwd: &Path) -> Result<Plan, Error> {
    let Affected {
        revision,
        sequence,
        paths,
        complete,
    } = vis_lang::affected(cx).await.unwrap_or_default();
    let mut plan = Plan {
        revision,
        sequence,
        paths,
        complete,
        workspace: false,
        packages: Vec::new(),
        reason: "",
    };
    if !plan.complete || plan.revision.is_empty() {
        plan.complete = false;
        plan.widen("The checkout snapshot is incomplete.");
        return Ok(plan);
    }
    let root = directory(cx, "").await?.canonicalize()?;
    let scope = metadata(cx, cwd).await?;
    match scope.filter(|meta| covered(meta, &root)) {
        None => {
            plan.complete = false;
            plan.widen("Cannot verify the whole workspace within this session using locked offline Cargo metadata.");
        }
        Some(_) if plan.paths.is_empty() => plan.reason = "No changed paths; tests were not run.",
        Some(meta) => match packages(&meta, &root, &plan.paths) {
            Some(packages) if !packages.is_empty() => plan.packages = packages,
            Some(_) => plan.widen("No workspace members matched the changed paths."),
            None => plan.widen("Cargo could not safely narrow the changed paths to packages."),
        },
    }
    Ok(plan)
}

pub(crate) async fn metadata(cx: &CallContext, cwd: &Path) -> Result<Option<Value>, Error> {
    let result = run(cx, METADATA).cwd(cwd).await?;
    Ok(result
        .is_ok()
        .then(|| serde_json::from_str(&result.out).ok())
        .flatten())
}

pub(crate) async fn covers_project(cx: &CallContext, cwd: &Path) -> Result<bool, Error> {
    Ok(scope_problem(cx, cwd).await?.is_none())
}

pub(crate) async fn scope_problem(
    cx: &CallContext,
    cwd: &Path,
) -> Result<Option<&'static str>, Error> {
    let root = directory(cx, "").await?.canonicalize()?;
    if !cwd.starts_with(&root) {
        return Ok(Some("Cargo directory is outside the session root."));
    }
    if !cwd.join("Cargo.toml").is_file() {
        return Ok(None);
    }
    Ok(scope_note(metadata(cx, cwd).await?.as_ref(), &root))
}

fn scope_note(meta: Option<&Value>, root: &Path) -> Option<&'static str> {
    match meta {
        None => Some(
            "Could not read locked offline Cargo metadata. Check cargo metadata --offline --locked --all-features.",
        ),
        Some(meta) if !covered(meta, root) => Some(
            "The workspace or a local dependency is outside the session root. Open a session covering the whole workspace.",
        ),
        Some(_) => None,
    }
}

pub(crate) fn covered(meta: &Value, root: &Path) -> bool {
    let inside = |v: &Value| v.as_str().is_some_and(|s| Path::new(s).starts_with(root));
    inside(&meta["workspace_root"])
        && meta["packages"].as_array().is_some_and(|pkgs| {
            pkgs.iter()
                .all(|pkg| !pkg["source"].is_null() || inside(&pkg["manifest_path"]))
        })
}

const SOURCES: [&str; 4] = ["src", "tests", "examples", "benches"];

// Cargo does not record inputs pulled in by macros, custom targets or #[path].
// Only omit packages whose sources we can inspect within a bounded walk.
fn conventional(pkg: &Value, dir: &Path, budget: &mut u64) -> Option<()> {
    let mut pending = BTreeSet::new();
    for target in pkg["targets"].as_array()? {
        let source = Path::new(target["src_path"].as_str()?)
            .strip_prefix(dir)
            .ok()?;
        let prefix = SOURCES.iter().find(|p| source.starts_with(p))?;
        if source.extension()? != "rs"
            || source
                .components()
                .any(|c| !matches!(c, std::path::Component::Normal(_)))
            || target["kind"]
                .as_array()?
                .iter()
                .any(|k| k == "custom-build" || k == "proc-macro")
        {
            return None;
        }
        pending.insert(dir.join(prefix));
    }
    while let Some(path) = pending.pop_first() {
        let attr = path.symlink_metadata().ok()?;
        *budget = budget.checked_sub(1024)?;
        if attr.is_dir() {
            for entry in path.read_dir().ok()? {
                pending.insert(entry.ok()?.path());
            }
        } else if !attr.is_file() {
            return None;
        } else if path.extension().is_some_and(|ext| ext == "rs") {
            *budget = budget.checked_sub(attr.len())?;
            let code = std::fs::read_to_string(path).ok()?;
            if external_input(&code) {
                return None;
            }
        }
    }
    Some(())
}

// Ignore prose and ordinary identifiers. Keep macro aliases, path attributes
// and literals pointing outside the source tree conservative.
fn external_input(code: &str) -> bool {
    use ra_ap_rustc_lexer::{FrontmatterAllowed, TokenKind, tokenize};
    let mut pos = 0;
    let mut path = false;
    for token in tokenize(code, FrontmatterAllowed::No) {
        let start = pos;
        pos += token.len as usize;
        if matches!(
            token.kind,
            TokenKind::Whitespace | TokenKind::LineComment { .. } | TokenKind::BlockComment { .. }
        ) {
            continue;
        }
        let word = code[start..pos].trim_start_matches("r#");
        if matches!(word, "include" | "include_bytes" | "include_str")
            || (path && word == "=")
            || word.contains("../")
            || word.contains("..\\")
        {
            return true;
        }
        path = word == "path";
    }
    false
}

impl Plan {
    fn widen(&mut self, reason: &'static str) {
        self.workspace = true;
        self.reason = reason;
    }
}

/// Resolve all features so optional, dev and target-specific local edges all count.
fn packages(meta: &Value, root: &Path, paths: &[String]) -> Option<Vec<String>> {
    if !covered(meta, root) {
        return None;
    }
    let members = meta["workspace_members"]
        .as_array()?
        .iter()
        .map(Value::as_str)
        .collect::<Option<BTreeSet<_>>>()?;
    let workspace_root = Path::new(meta["workspace_root"].as_str()?);
    let mut local = BTreeMap::new();
    for pkg in meta["packages"].as_array()? {
        if pkg["source"].is_null() {
            let id = pkg["id"].as_str()?;
            let dir = Path::new(pkg["manifest_path"].as_str()?).parent()?;
            if local.insert(dir, (id, pkg["name"].as_str()?)).is_some() {
                return None;
            }
        }
    }
    let mut marked = BTreeSet::new();
    for path in paths {
        let file = root.join(path);
        let (dir, (id, _)) = local
            .iter()
            .filter(|(dir, _)| file.starts_with(dir))
            .max_by_key(|(dir, _)| dir.components().count())?;
        let relative = file.strip_prefix(dir).ok()?;
        // Limit narrow runs to conventional Rust source. Shared assets, build
        // scripts, Cargo input and former package directories can affect any member.
        if *dir == workspace_root
            || relative.extension()?.to_str()? != "rs"
            || !SOURCES.iter().any(|prefix| relative.starts_with(prefix))
        {
            return None;
        }
        marked.insert(*id);
    }
    let mut reverse = BTreeMap::<_, Vec<_>>::new();
    let mut resolved = BTreeSet::new();
    for node in meta["resolve"]["nodes"].as_array()? {
        let id = node["id"].as_str()?;
        resolved.insert(id);
        for dependency in node["dependencies"].as_array()? {
            reverse.entry(dependency.as_str()?).or_default().push(id);
        }
    }
    if !members.is_subset(&resolved) || !marked.is_subset(&resolved) {
        return None;
    }
    let mut queue: Vec<_> = marked.iter().copied().collect();
    while let Some(id) = queue.pop() {
        for &dependent in reverse.get(id).into_iter().flatten() {
            if marked.insert(dependent) {
                queue.push(dependent);
            }
        }
    }
    // Only a workspace that declares all cross-crate Rust inputs as Cargo
    // dependencies can skip inspecting the packages it omits.
    if meta["metadata"]["vis"]["cargo-source-graph"] != true {
        let mut budget = 32 * 1024 * 1024;
        for pkg in meta["packages"].as_array()? {
            if pkg["source"].is_null() && !marked.contains(pkg["id"].as_str()?) {
                conventional(
                    pkg,
                    Path::new(pkg["manifest_path"].as_str()?).parent()?,
                    &mut budget,
                )?;
            }
        }
    }
    Some(
        local
            .values()
            .filter(|(id, _)| members.contains(id) && marked.contains(id))
            .map(|(_, name)| (*name).to_owned())
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect(),
    )
}

#[derive(Debug, Deserialize, ExtensionArgs)]
struct WatchArgs {
    /// Opaque revision returned by affected or watch_changes.
    since: String,
    /// Seconds to wait, up to 30. Zero polls once.
    #[serde(default)]
    timeout: f64,
}

#[derive(Serialize, schemars::JsonSchema)]
struct Changes {
    revision: String,
    sequence: u64,
    paths: Vec<String>,
    complete: bool,
}

/// Read a watch timeout in seconds, capped at 30.
fn wait(seconds: f64) -> vis_extension::Result<std::time::Duration> {
    std::time::Duration::try_from_secs_f64(seconds.min(30.0)).map_err(|_| {
        vis_extension::Error::fault("rust", "timeout must be zero or more seconds", None)
    })
}

pub struct WatchTool;
impl Tool for WatchTool {
    fn id(&self) -> &'static str {
        "watch_changes"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<WatchArgs, Changes>(
            self.id(),
            "Wait for checkout changes since a revision. Returns paths, revision, sequence and completeness.",
            json!({"label":"Watch Rust checkout","presenter":"generic"}),
            "observation",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: WatchArgs = vis_extension::decode_args(given)?;
            let Affected {
                revision,
                sequence,
                paths,
                complete,
            } = vis_lang::wait_for_changes(cx, &args.since, wait(args.timeout)?).await?;
            crate::encoded(Changes {
                revision,
                sequence,
                paths,
                complete,
            })
        })
    }
}

pub struct ToolImpl;
impl Tool for ToolImpl {
    fn id(&self) -> &'static str {
        "affected"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<Args, Plan>(
            self.id(),
            "List changed paths, their revision and the affected Cargo packages. When the scope is uncertain, select the whole workspace.",
            json!({"label":"Find affected Rust packages","presenter":"generic"}),
            "observation",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: Args = vis_extension::decode_args(given)?;
            let cwd = directory(cx, &args.cwd).await?;
            crate::encoded(plan(cx, &cwd).await?)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn workspace_above_session_is_not_covered() {
        assert!(
            scope_note(Some(&graph()), Path::new("/r/a"))
                .unwrap()
                .contains("outside")
        );
        assert!(
            scope_note(None, Path::new("/r"))
                .unwrap()
                .contains("metadata")
        );
        assert_eq!(scope_note(Some(&graph()), Path::new("/r")), None);
        assert_eq!(
            packages(&graph(), Path::new("/r/a"), &["src/lib.rs".into()]),
            None
        );
    }

    #[test]
    fn planning_leaves_lockfile_absent_and_rejects_cross_package_inputs() {
        use std::{fs, process::Command};
        // Resolve macOS /var to /private/var as Cargo does. On Windows canonicalize
        // adds a \\?\ prefix that Cargo metadata paths do not carry.
        let temp = std::env::temp_dir();
        let temp = if cfg!(windows) {
            temp
        } else {
            temp.canonicalize().unwrap()
        };
        let root = temp.join(format!("vis-affected-{}", std::process::id()));
        fs::create_dir(&root).unwrap();
        fs::write(
            root.join("Cargo.toml"),
            "[workspace]\nresolver='3'\nmembers=['a','b']",
        )
        .unwrap();
        for name in ["a", "b"] {
            let dir = root.join(name);
            fs::create_dir_all(dir.join("src")).unwrap();
            fs::write(
                dir.join("Cargo.toml"),
                format!("[package]\nname='{name}'\nversion='0.1.0'"),
            )
            .unwrap();
            fs::write(dir.join("src/lib.rs"), "pub fn value() {}").unwrap();
        }
        let metadata = || {
            Command::new(METADATA[0])
                .args(&METADATA[1..])
                .current_dir(&root)
                .output()
                .unwrap()
        };
        metadata();
        let wrote_lock = root.join("Cargo.lock").exists();
        assert!(
            Command::new("cargo")
                .args(["generate-lockfile", "--offline"])
                .current_dir(&root)
                .status()
                .unwrap()
                .success()
        );
        let meta = serde_json::from_slice(&metadata().stdout).unwrap();
        let scope = || packages(&meta, &root, &["a/src/lib.rs".into()]);
        assert_eq!(scope().unwrap(), ["a"]);
        fs::write(
            root.join("b/src/lib.rs"),
            "// include! path ../\npub fn path() {}",
        )
        .unwrap();
        assert_eq!(scope().unwrap(), ["a"]);
        fs::write(
            root.join("b/src/lib.rs"),
            r#"include!("../../a/src/lib.rs");"#,
        )
        .unwrap();
        let include_scope = scope();
        fs::write(
            root.join("b/src/lib.rs"),
            r#"#[path="../../a/src/lib.rs"] mod other;"#,
        )
        .unwrap();
        let path_scope = scope();
        fs::remove_dir_all(&root).unwrap();
        assert!(!wrote_lock);
        assert_eq!(include_scope, None);
        assert_eq!(path_scope, None);
    }

    fn graph() -> Value {
        let pkgs = [
            ("a", "/r/a"),
            ("b", "/r/b"),
            ("c", "/r/c"),
            ("independent", "/r/other"),
        ];
        json!({"workspace_root":"/r", "workspace_members":["a","c","independent"],
            "packages":pkgs.map(|(name,dir)| json!({"name":name,"id":name,"manifest_path":format!("{dir}/Cargo.toml"),"source":null,"targets":[]})),
            "resolve":{"nodes":[
                {"id":"a","dependencies":[]},{"id":"b","dependencies":["a"]},
                {"id":"c","dependencies":["b"]},{"id":"independent","dependencies":[]}
            ]}
        })
    }

    #[test]
    fn explicit_source_graph_only_covers_conventional_rust_sources() {
        let mut meta = graph();
        meta["packages"][3]["targets"] =
            json!([{"src_path":"/r/other/build.rs","kind":["custom-build"]}]);
        let select = |meta: &Value, path: &str| packages(meta, Path::new("/r"), &[path.into()]);
        assert_eq!(select(&meta, "a/src/lib.rs"), None);
        meta["metadata"] = json!({"vis":{"cargo-source-graph":true}});
        assert_eq!(select(&meta, "a/src/lib.rs").unwrap(), ["a", "c"]);
        assert_eq!(select(&meta, "a/build.rs"), None);
        assert_eq!(select(&meta, "Cargo.toml"), None);
    }

    #[test]
    fn closes_over_non_members_and_both_sides_of_a_rename() {
        let select = |paths: &[&str]| {
            packages(
                &graph(),
                Path::new("/r"),
                &paths.iter().map(|p| (*p).into()).collect::<Vec<_>>(),
            )
        };
        assert_eq!(select(&["a/src/deleted.rs"]).unwrap(), ["a", "c"]);
        assert_eq!(
            select(&["a/src/old.rs", "other/tests/new.rs"]).unwrap(),
            ["a", "c", "independent"]
        );
        assert_eq!(select(&["b/src/lib.rs"]).unwrap(), ["c"]);
        assert_eq!(select(&["other/src/lib.rs"]).unwrap(), ["independent"]);
        for path in [
            "Cargo.lock",
            "a/build.rs",
            "a/Cargo.toml",
            "a/src/data.txt",
            "removed/src/lib.rs",
            "shared.rs",
        ] {
            assert_eq!(select(&[path]), None, "{path}");
        }
    }
}
