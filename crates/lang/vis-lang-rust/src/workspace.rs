//! Ask Cargo for the workspace. Do not compile a crate just because it is a member.
use crate::{
    cargo_json::{Dependency, Metadata, Package, TargetKind},
    checks::directory,
    errors::failed,
};
use ra_ap_rustc_lexer::{FrontmatterAllowed, TokenKind, tokenize};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};
use vis_extension::{CallContext, Error, ExtensionArgs, HandlerFuture, Tool};
use vis_lang::run;

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct WorkspaceArgs {
    /// A package or workspace directory.
    #[serde(default)]
    cwd: String,
}

#[derive(Serialize, schemars::JsonSchema)]
struct Workspace {
    root: String,
    target_directory: String,
    compiler: String,
    packages: Vec<Member>,
}
#[derive(Serialize, schemars::JsonSchema)]
struct Member {
    name: String,
    manifest: String,
    edition: String,
    libraries: Vec<String>,
    /// Test target roots relative to the workspace root.
    test_paths: Vec<String>,
    features: Vec<String>,
    dependencies: Vec<String>,
}

pub(crate) const METADATA: [&str; 6] = [
    "cargo",
    "metadata",
    "--format-version=1",
    "--offline",
    "--locked",
    "--no-deps",
];

/// Check the workspace and the local paths its members declare. Cargo resolves the graph.
pub(crate) fn test_paths_inside(meta: &Metadata, root: &Path) -> bool {
    let inside = |path: &str| Path::new(path).starts_with(root);
    inside(&meta.workspace_root)
        && meta.packages.as_ref().is_some_and(|packages| {
            packages.iter().all(|pkg| {
                let mut paths = pkg
                    .dependencies
                    .iter()
                    .filter_map(|dep| dep.path.as_deref());
                inside(&pkg.manifest_path) && paths.all(inside)
            })
        })
}

pub(crate) async fn metadata(cx: &CallContext, cwd: &Path) -> Result<Metadata, Error> {
    let result = run(cx, METADATA).cwd(cwd).await?;
    if !result.is_ok() {
        return Err(failed(result.err));
    }
    serde_json::from_str(&result.out).map_err(|e| failed(format!("Invalid cargo metadata: {e}")))
}
fn libraries(pkg: &Package) -> impl Iterator<Item = &str> {
    use TargetKind::{Dylib, Lib, ProcMacro, Rlib};
    let targets = pkg.targets.iter().filter(|target| {
        let mut kinds = target.kind.iter();
        kinds.any(|kind| matches!(kind, Lib | Rlib | Dylib | ProcMacro))
    });
    targets.map(|target| target.name.as_str())
}
/// Only target roots identify a test binary. Modules can be shared.
pub(crate) fn test_targets(pkg: &Package) -> impl Iterator<Item = (&Path, String)> {
    let targets = pkg.targets.iter().filter(|target| target.test);
    targets.filter_map(|target| {
        let name = &target.name;
        let flag = match target.kind.first()? {
            TargetKind::Lib
            | TargetKind::Rlib
            | TargetKind::Dylib
            | TargetKind::Cdylib
            | TargetKind::Staticlib
            | TargetKind::ProcMacro => "--lib".into(),
            TargetKind::Bin => format!("--bin={name}"),
            TargetKind::Test => format!("--test={name}"),
            TargetKind::CustomBuild | TargetKind::Other => return None,
        };
        Some((Path::new(&target.src_path), flag))
    })
}

fn alias(dep: &Dependency) -> &str {
    dep.rename.as_ref().unwrap_or(&dep.name)
}

pub struct WorkspaceTool;
impl Tool for WorkspaceTool {
    fn id(&self) -> &'static str {
        "workspace"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        vis_lang::tool_row::<WorkspaceArgs, Workspace>(
            self.id(),
            "List Cargo members, test target paths relative to the workspace root, library names, editions, dependencies, features and active compiler.",
            json!({"label":"Inspect Rust workspace","presenter":"generic"}),
            "verification",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: WorkspaceArgs = vis_extension::decode_args(given)?;
            let cwd = directory(cx, &args.cwd).await?;
            let meta = metadata(cx, &cwd).await?;
            let rustc = run(cx, ["rustc", "--version"]).cwd(&cwd).await?;
            if !rustc.is_ok() {
                return Err(failed(rustc.err));
            }
            let relative = |path: &Path| {
                let path = path.strip_prefix(&meta.workspace_root).ok()?;
                Some(path.to_string_lossy().into_owned())
            };
            let packages = meta
                .packages()
                .iter()
                .map(|pkg| Member {
                    name: pkg.name.clone(),
                    manifest: pkg.manifest_path.clone(),
                    edition: pkg.edition.clone(),
                    libraries: libraries(pkg).map(str::to_owned).collect(),
                    test_paths: test_targets(pkg)
                        .filter_map(|(path, _)| relative(path))
                        .collect(),
                    features: pkg.features.keys().cloned().collect(),
                    dependencies: pkg
                        .dependencies
                        .iter()
                        .map(|dep| alias(dep).to_owned())
                        .collect(),
                })
                .collect();
            crate::encoded(Workspace {
                root: meta.workspace_root,
                target_directory: meta.target_directory,
                compiler: rustc.out.trim().into(),
                packages,
            })
        })
    }
}

const CRATES_IO: &str = "registry+https://github.com/rust-lang/crates.io-index";

// Keep Cargo's names out of the command syntax and quote values as TOML, including Windows paths.
fn dependency(name: &str, package: &str, path: Option<&str>, dep: &Dependency) -> Option<String> {
    if !ra_ap_rustc_lexer::is_ident(name) {
        return None;
    }
    let mut fields = toml::Table::new();
    fields.insert("package".into(), package.into());
    if let Some(path) = path {
        fields.insert("path".into(), path.into());
    } else if dep.source.as_deref() == Some(CRATES_IO) {
        fields.insert("version".into(), dep.req.as_str().into());
    } else {
        return None;
    }
    if !dep.uses_default_features {
        fields.insert("default-features".into(), false.into());
    }
    if !dep.features.is_empty() {
        fields.insert("features".into(), dep.features.clone().into());
    }
    let config = toml::Value::Table(fields).to_string();
    (!config.contains(['\n', '\r'])).then(|| format!(":dep {name} = {config}\n"))
}

fn index(meta: &Metadata, dir: &Path) -> BTreeMap<String, String> {
    let mut deps = BTreeMap::new();
    let mut local = None;
    let mut ambiguous = BTreeSet::new();
    for pkg in meta.packages() {
        let Some(path) = Path::new(&pkg.manifest_path).parent() else {
            continue;
        };
        if path == dir || vis_lang::fs::canonicalize(path).is_ok_and(|p| p == dir) {
            local = Some(pkg);
        }
        for name in libraries(pkg) {
            if let Some(line) = dependency(name, &pkg.name, path.to_str(), &Dependency::default())
                && deps.insert(name.to_owned(), line).is_some()
            {
                ambiguous.insert(name);
            }
        }
    }
    for name in ambiguous {
        deps.remove(name);
    }
    if let Some(pkg) = local {
        for dep in &pkg.dependencies {
            if dep.kind.is_some() || dep.target.is_some() {
                continue;
            }
            let name = alias(dep).replace('-', "_");
            if let Some(line) = dependency(&name, &dep.name, dep.path.as_deref(), dep) {
                deps.insert(name, line);
            }
        }
    }
    deps
}

/// Ignore strings, comments and nested path segments such as `io` in `std::io::Read`.
fn roots(code: &str) -> BTreeSet<&str> {
    let mut pos = 0;
    let mut names = BTreeSet::new();
    let mut prev = "";
    let tokens = tokenize(code, FrontmatterAllowed::No).filter_map(|t| {
        let start = pos;
        pos += t.len as usize;
        (!matches!(
            t.kind,
            TokenKind::Whitespace | TokenKind::LineComment { .. } | TokenKind::BlockComment { .. }
        ))
        .then_some((t.kind, code.get(start..pos).unwrap_or_default(), pos))
    });
    for (kind, word, end) in tokens {
        if matches!(kind, TokenKind::Ident | TokenKind::RawIdent)
            && prev != ":"
            && (prev == "use"
                || code
                    .get(end..)
                    .is_some_and(|rest| rest.trim_start().starts_with("::")))
        {
            let name = word.trim_start_matches("r#");
            if !matches!(
                name,
                "std" | "core" | "alloc" | "crate" | "self" | "super" | "Self"
            ) {
                names.insert(name);
            }
        }
        prev = word;
    }
    names
}

#[derive(Default)]
pub struct Imports {
    available: Option<BTreeMap<String, String>>,
    loaded: BTreeSet<String>,
}
impl Imports {
    pub async fn prepare(
        &mut self,
        cx: &CallContext,
        dir: &Path,
        code: &str,
    ) -> Result<(String, Vec<String>), Error> {
        if code.trim_start().starts_with(':') || !vis_lang::fs::is_file(dir.join("Cargo.toml")) {
            return Ok((code.into(), Vec::new()));
        }
        let names = roots(code);
        if names.is_empty() {
            return Ok((code.into(), Vec::new()));
        }
        if self.available.is_none() {
            self.available = Some(index(&metadata(cx, dir).await?, dir));
        }
        let mut source = String::new();
        let mut added = Vec::new();
        for name in names {
            if !self.loaded.contains(name)
                && let Some(dep) = self.available.as_ref().and_then(|m| m.get(name))
            {
                source.push_str(dep);
                added.push(name.to_owned());
            }
        }
        source.push_str(code);
        Ok((source, added))
    }
    pub fn committed(&mut self, code: &str, added: Vec<String>) {
        self.loaded.extend(added);
        for line in code.lines().map(str::trim) {
            if line == ":clear" {
                *self = Self::default();
            }
            if let Some(dep) = line.strip_prefix(":dep ")
                && let Some(name) = dep.split([' ', '=']).next()
            {
                self.loaded.insert(name.replace('-', "_"));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn listing_test_targets_needs_no_registry_or_dependency_graph() {
        let output = std::process::Command::new(METADATA[0])
            .args(&METADATA[1..])
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let raw: Value = serde_json::from_slice(&output.stdout).unwrap();
        assert!(raw["resolve"].is_null());
        let meta: Metadata = serde_json::from_slice(&output.stdout).unwrap();
        assert!(
            meta.packages()
                .iter()
                .all(|package| package.source.is_none())
        );
        assert!(meta.packages().iter().any(|package| {
            package.name == "vis-lang-rust" && test_targets(package).any(|(_, arg)| arg == "--lib")
        }));
    }

    #[test]
    fn paths_require_the_workspace_and_local_dependencies_inside_the_session() {
        let meta = json!({"workspace_root":"/r/project", "packages":[
            {"manifest_path":"/r/project/Cargo.toml","dependencies":[{"path":"/r/local"},{}]}
        ]});
        let meta = serde_json::from_value(meta).unwrap();
        assert!(test_paths_inside(&meta, Path::new("/r")));
        assert!(!test_paths_inside(&meta, Path::new("/r/project")));
        assert!(!test_paths_inside(&meta, Path::new("/r/local")));
    }

    #[test]
    fn paths_skip_comments_and_literals() {
        assert_eq!(
            roots(
                r#"use sample::thing; std::io::Read; let _ = "hidden::f()"; /* other::f */ foo::answer()"#
            ),
            BTreeSet::from(["foo", "sample"])
        );
    }
    #[test]
    fn renamed_dependency_keeps_features() {
        let dep = json!({"uses_default_features":false,"features":["extra"]});
        let dep = serde_json::from_value(dep).unwrap();
        let line = dependency("alias", "my-lib", Some("/tmp/with spaces"), &dep).unwrap();
        assert!(line.starts_with(":dep alias = {"), "{line}");
        assert!(line.contains("default-features = false") && line.contains("extra"));
    }
}
