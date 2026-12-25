//! Run the configured formatter on stdin before touching any target file.
use std::{
    collections::HashSet,
    path::{Component, Path, PathBuf},
};
use vis_lang::fs::PathExt as _;

use serde::Deserialize;
use serde_json::Value;
use tokio::sync::Semaphore;
use vis_extension::{CallContext, Error, Result};
use vis_lang::{FormatResult, OneOrMany, ToolRun, join_all, line_changes};

use crate::{check, fault, json::Manifest, runtime};

/// Formatters that one call runs at the same time.
const FORMAT_JOBS: usize = 8;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Formatter {
    Biome,
    Oxfmt,
    Prettier,
}

impl Formatter {
    const ALL: [Self; 3] = [Self::Biome, Self::Oxfmt, Self::Prettier];

    fn bin(self) -> &'static str {
        match self {
            Self::Biome => "biome",
            Self::Oxfmt => "oxfmt",
            Self::Prettier => "prettier",
        }
    }

    fn configured(self, dir: &Path) -> bool {
        const PRETTIER: &[&str] = &[
            ".prettierrc",
            ".prettierrc.json",
            ".prettierrc.json5",
            ".prettierrc.yaml",
            ".prettierrc.yml",
            ".prettierrc.toml",
            ".prettierrc.js",
            ".prettierrc.cjs",
            ".prettierrc.mjs",
            ".prettierrc.ts",
            ".prettierrc.cts",
            ".prettierrc.mts",
            "prettier.config.js",
            "prettier.config.cjs",
            "prettier.config.mjs",
            "prettier.config.ts",
            "prettier.config.cts",
            "prettier.config.mts",
        ];
        let files = match self {
            Self::Biome => check::BIOME_CONFIGS,
            Self::Oxfmt => &[".oxfmtrc.json", ".oxfmtrc.jsonc"],
            Self::Prettier => PRETTIER,
        };
        files.iter().any(|name| dir.join(name).file_exists())
            || self == Self::Prettier && Manifest::of(dir).has_prettier_config
    }

    fn argv(self, bin: &str, filename: &Path) -> Vec<String> {
        let flags: &[&str] = match self {
            Self::Biome => &["format", "--stdin-file-path"],
            Self::Oxfmt | Self::Prettier => &["--stdin-filepath"],
        };
        std::iter::once(bin.to_owned())
            .chain(flags.iter().map(|arg| (*arg).into()))
            .chain(std::iter::once(filename.to_string_lossy().into_owned()))
            .collect()
    }
}

fn select(dir: &Path) -> Result<(Formatter, String, &Path)> {
    for scope in check::scope(dir) {
        if let Some(tool) = Formatter::ALL.into_iter().find(|f| f.configured(scope)) {
            let bin = check::binary(dir, tool.bin()).ok_or_else(|| {
                Error::fault(
                    "tool-missing",
                    format!(
                        "Configured formatter {} has no project-local executable",
                        tool.bin()
                    ),
                    None,
                )
            })?;
            return Ok((tool, bin, scope));
        }
    }
    let mut installed = Formatter::ALL
        .into_iter()
        .filter_map(|tool| check::binary(dir, tool.bin()).map(|bin| (tool, bin)));
    let (tool, bin) = installed.next().ok_or_else(|| {
        Error::fault(
            "tool-missing",
            "No project-local formatter; add Prettier, Biome, or Oxfmt to the project",
            None,
        )
    })?;
    if installed.next().is_some() {
        return Err(fault(
            "Multiple project-local formatters; configure one to select it",
        ));
    }
    let root = check::scope(dir)
        .find(|path| path.join("package.json").file_exists() || path.join(".git").entry_exists())
        .unwrap_or(dir);
    Ok((tool, bin, root))
}

struct Plan<'a> {
    cwd: PathBuf,
    dry: bool,
    input: Input<'a>,
}

enum Input<'a> {
    Source {
        contents: &'a str,
        filename: PathBuf,
    },
    Files(Vec<PathBuf>),
}

/// The arguments as the caller gave them.
#[derive(Default)]
struct FormatArgs<'a> {
    source: Option<&'a str>,
    paths: Option<OneOrMany>,
    cwd: &'a str,
    filename: Option<&'a str>,
    dry: bool,
}

impl<'a> FormatArgs<'a> {
    fn read(args: &'a Value) -> Result<Self> {
        let object = args
            .as_object()
            .ok_or_else(|| fault("Format arguments must be an object"))?;
        let mut given = Self::default();
        for (name, value) in object {
            let text = || {
                let refused = || fault(format!("{name} must be a string"));
                value.as_str().ok_or_else(refused)
            };
            match name.as_str() {
                "source" => given.source = Some(text()?),
                "cwd" => given.cwd = text()?,
                "filename" => given.filename = Some(text()?),
                "paths" => {
                    let refused = |_| fault("paths must be a file path or a list of file paths");
                    given.paths = Some(OneOrMany::deserialize(value).map_err(refused)?);
                }
                "dry" => {
                    let refused = || fault("dry must be a boolean");
                    given.dry = value.as_bool().ok_or_else(refused)?;
                }
                _ => {
                    return Err(fault(format!(
                        "Unknown format argument {name}; use dry=true to preview"
                    )));
                }
            }
        }
        Ok(given)
    }
}

impl<'a> Plan<'a> {
    fn new(base: &Path, args: &'a Value) -> Result<Self> {
        let given = FormatArgs::read(args)?;
        let base = base.real()?;
        let cwd = base.join(given.cwd).real()?;
        if !cwd.starts_with(&base) || !cwd.dir_exists() {
            return Err(fault("cwd must be a directory inside the session root"));
        }
        let input = if let Some(contents) = given.source {
            if given.paths.is_some() {
                return Err(fault("Give source or paths, not both"));
            }
            let name = given.filename.unwrap_or("stdin.js");
            let filename = cwd.join(name);
            if name.trim().is_empty()
                || filename.file_name().is_none()
                || !filename.starts_with(&base)
                || filename.components().any(|c| c == Component::ParentDir)
                || filename.dir_exists()
            {
                return Err(fault("filename must name a file inside the session root"));
            }
            let scope = existing_parent(&filename).real()?;
            if !scope.starts_with(&base) {
                return Err(fault("filename must name a file inside the session root"));
            }
            Input::Source { contents, filename }
        } else {
            if given.filename.is_some() {
                return Err(fault("filename is only used with source"));
            }
            let OneOrMany(names) = given.paths.unwrap_or_default();
            if names.is_empty() {
                return Err(fault("Give source or one or more explicit file paths"));
            }
            let mut seen = HashSet::new();
            let mut paths = Vec::new();
            for name in names {
                if name.trim().is_empty() {
                    return Err(fault("A format path is empty"));
                }
                let path = cwd
                    .join(&name)
                    .real()
                    .map_err(|error| fault(format!("Cannot open format target {name}: {error}")))?;
                if !path.starts_with(&base) || !path.file_exists() {
                    return Err(fault(format!(
                        "Format target must be a file inside the session root: {name}"
                    )));
                }
                if seen.insert(path.clone()) {
                    paths.push(path);
                }
            }
            Input::Files(paths)
        };
        let dry = given.dry;
        Ok(Self { cwd, dry, input })
    }
}

fn existing_parent(file: &Path) -> &Path {
    file.ancestors()
        .skip(1)
        .find(|path| path.dir_exists())
        .unwrap_or(file)
}

pub(crate) async fn run(cx: &CallContext, base: &Path, args: &Value) -> Result<FormatResult> {
    let Plan { cwd, dry, input } = Plan::new(base, args)?;
    let mut result = FormatResult {
        language: "javascript".into(),
        chosen_by: "project".into(),
        ..FormatResult::default()
    };
    match input {
        Input::Source { contents, filename } => {
            let formatted = invoke(cx, &filename, contents).await?;
            add_lines(&mut result, contents, &formatted.out);
            result.source = formatted.out;
            result.command = formatted.command;
        }
        Input::Files(paths) => {
            let is_single = paths.len() == 1;
            if let Some(first) = paths.first().filter(|_| !is_single) {
                // This remembers the version of Node, so the runs do not each ask for it.
                launcher(cx, first).await.ok();
            }
            let done = side_by_side(paths, async |path| {
                let before = vis_lang::fs::read_to_string(&path)?;
                let formatted = invoke(cx, &path, &before).await?;
                let after = formatted.out;
                let change = Change {
                    path,
                    before,
                    after,
                };
                Ok((change, formatted.command))
            });
            let (files, commands): (Vec<_>, Vec<_>) = done.await?.into_iter().unzip();
            if is_single {
                result.command = commands.into_iter().flatten().collect();
            }
            finish_files(&cwd, dry, files, &mut result)?;
        }
    }
    Ok(result)
}

/// Do `job` for each path, [`FORMAT_JOBS`] at a time, and give the results in order.
///
/// The jobs start in order and none starts after a failure, so the error is the one that
/// a run of one job after the other would give.
async fn side_by_side<T>(
    paths: Vec<PathBuf>,
    job: impl AsyncFn(PathBuf) -> Result<T>,
) -> Result<Vec<T>> {
    let slots = Semaphore::new(FORMAT_JOBS);
    let runs = paths.into_iter().map(async |path| {
        // A failure closes the slots.
        let Ok(_slot) = slots.acquire().await else {
            return Ok(None);
        };
        let done = job(path).await;
        if done.is_err() {
            slots.close();
        }
        done.map(Some)
    });
    let done = join_all(runs).await;
    done.into_iter().filter_map(Result::transpose).collect()
}

/// The formatter for `file`, its program, the directory to run it in and the Node to run it on.
async fn launcher<'a>(
    cx: &CallContext,
    file: &'a Path,
) -> Result<(Formatter, String, &'a Path, runtime::Launch)> {
    let (tool, bin, root) = select(existing_parent(file))?;
    let launch = runtime::launch(cx, root, "node").await?;
    Ok((tool, bin, root, launch))
}

async fn invoke(cx: &CallContext, file: &Path, input: &str) -> Result<ToolRun> {
    let (tool, bin, root, launch) = launcher(cx, file).await?;
    let mut run = vis_lang::run(cx, tool.argv(&bin, file))
        .cwd(root)
        .stdin(input);
    if let Some((name, value)) = launch.env() {
        run = run.env(name, value);
    }
    let output = run.await?;
    if !output.is_ok() || (output.out.is_empty() && !input.trim().is_empty()) {
        let detail = if output.err.trim().is_empty() {
            &output.out
        } else {
            &output.err
        };
        return Err(fault(format!(
            "{} did not return formatted code for {} (exit {}): {}",
            tool.bin(),
            file.display(),
            output.exit_code,
            detail.trim().chars().take(4000).collect::<String>()
        )));
    }
    Ok(output)
}

struct Change {
    path: PathBuf,
    before: String,
    after: String,
}

fn finish_files(
    cwd: &Path,
    dry: bool,
    files: Vec<Change>,
    result: &mut FormatResult,
) -> Result<()> {
    if !dry {
        for file in files.iter().filter(|file| file.before != file.after) {
            if file.path.real()? != file.path
                || vis_lang::fs::read_to_string(&file.path)? != file.before
            {
                return Err(fault(format!(
                    "Format target changed during formatting: {}",
                    file.path.display()
                )));
            }
        }
    }
    for Change {
        path,
        before,
        after,
    } in files
    {
        let name = path
            .strip_prefix(cwd)
            .unwrap_or(&path)
            .to_string_lossy()
            .into_owned();
        if before == after {
            result.unchanged.push(name);
        } else {
            if !dry {
                vis_lang::fs::write(&path, &after)?;
                result.is_written = true;
            }
            add_lines(result, &before, &after);
            result.changed.push(name);
        }
    }
    Ok(())
}

fn add_lines(result: &mut FormatResult, before: &str, after: &str) {
    let (added, removed) = line_changes(before, after);
    result.lines_added += added as u64;
    result.lines_removed += removed as u64;
}

#[cfg(test)]
mod tests;
