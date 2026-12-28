//! Yarn Plug'n'Play: the packages stay in zip files and `.pnp.cjs` maps them.
//!
//! Such a project has no `node_modules/.bin`. After an install, write one small program
//! there for each program of the packages. Then each tool finds it as in other projects,
//! and a run does not start Yarn.
use crate::{check, fault};
use serde::Deserialize;
use std::path::{Path, PathBuf};
use vis_extension::{CallContext, Result};
use vis_lang::{fs::PathExt as _, prepare::Argv};

/// The map that Yarn writes at the root of the project.
pub(crate) const MAP: &str = ".pnp.cjs";
const LOADER: &str = ".pnp.loader.mjs";

/// The file that says which programs were written, and when.
pub(crate) fn made(dir: &Path) -> PathBuf {
    dir.join("node_modules/.bin/.vis-pnp")
}

/// The arguments that make Node read packages through the map of the project around `root`.
pub(crate) fn node_args(root: &Path) -> Vec<String> {
    let Some(dir) = check::scope(root).find(|dir| dir.join(MAP).file_exists()) else {
        return Vec::new();
    };
    let map = dir.join(MAP).to_string_lossy().into_owned();
    let mut args = vec!["--require".to_owned(), map];
    let loader = dir.join(LOADER);
    if loader.file_exists() {
        let loader = loader.to_string_lossy().replace('\\', "/");
        let loader = loader.replace('%', "%25").replace(' ', "%20");
        let slash = if loader.starts_with('/') { "" } else { "/" };
        args.push("--experimental-loader".into());
        args.push(format!("file://{slash}{loader}"));
    }
    args
}

/// [`node_args`] as the value of `NODE_OPTIONS`. Empty when the project has no map.
pub(crate) fn node_options(root: &Path) -> String {
    let words = node_args(root).into_iter().map(|word| {
        let word = word.replace('\\', "\\\\").replace('"', "\\\"");
        format!("\"{word}\"")
    });
    words.collect::<Vec<_>>().join(" ")
}

/// One line of `yarn bin --json`.
#[derive(Deserialize)]
struct Program {
    name: String,
    path: String,
}

/// Write the programs that the package in `dir` can start, when the map is newer.
pub(crate) async fn link(
    cx: &CallContext,
    root: &Path,
    dir: &Path,
    yarn: &Argv,
    env: &[(String, String)],
) -> Result<()> {
    let time = |path: &Path| path.meta().and_then(|meta| meta.modified()).ok();
    let (map, record) = (time(&root.join(MAP)), made(dir));
    if map.is_none() || time(&record) >= map {
        return Ok(());
    }
    let words = yarn
        .iter()
        .cloned()
        .chain(["bin", "--json"].map(str::to_owned));
    let mut run = vis_lang::run(cx, words).cwd(dir);
    for (name, value) in env {
        run = run.env(name, value);
    }
    let listed = run.await?;
    if !listed.is_ok() {
        return Err(fault(format!(
            "Yarn did not list the programs of the project.\n{}",
            listed.failure_details(root)
        )));
    }
    let options = node_options(root);
    let folder = dir.join("node_modules/.bin");
    vis_lang::fs::create_dir_all(&folder)?;
    let programs = listed.out.lines().map(serde_json::from_str::<Program>);
    for program in programs.flatten().filter(|one| !one.name.contains('/')) {
        write(&folder, &program, &options)?;
    }
    Ok(vis_lang::fs::write(record, "")?)
}

#[cfg(unix)]
fn write(folder: &Path, program: &Program, options: &str) -> Result<()> {
    use std::os::unix::fs::PermissionsExt as _;
    let quoted = |text: &str| format!("'{}'", text.replace('\'', r"'\''"));
    let text = format!(
        "#!/bin/sh\nNODE_OPTIONS={} exec node {} \"$@\"\n",
        quoted(options),
        quoted(&program.path)
    );
    let file = folder.join(&program.name);
    vis_lang::fs::write(&file, text)?;
    vis_lang::fs::set_permissions(&file, std::fs::Permissions::from_mode(0o755))?;
    Ok(())
}

#[cfg(not(unix))]
fn write(folder: &Path, program: &Program, options: &str) -> Result<()> {
    let text = format!(
        "@set NODE_OPTIONS={options}\r\n@node \"{}\" %*\r\n",
        program.path
    );
    Ok(vis_lang::fs::write(
        folder.join(format!("{}.cmd", program.name)),
        text,
    )?)
}
