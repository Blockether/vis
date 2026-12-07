mod clock;
mod frames;
mod gateway;
mod grid;
mod script;
mod terminal;

use anyhow::{Context, Result, bail, ensure};
use std::collections::{BTreeMap, VecDeque};
use std::{env, path::Path};

const USAGE: &str = "Usage:
  tuidiff run --cols C --rows R --script FILE --out DIR [--theme dark|light] [--cwd DIR] [--raw FILE] [--env K=V]... -- COMMAND...
  tuidiff compare DIR_A DIR_B
  tuidiff frames RAW [--cells N] [--list] [--check steady|resize]
  tuidiff screens RAW --cols C --rows R
  tuidiff gateway record --upstream URL --token TOKEN --out FILE --port P
  tuidiff gateway replay FILE --port P [--timing] [--workspace DIR]";

fn options(
    mut args: VecDeque<String>,
    flags: &[&str],
    repeat: &[&str],
) -> Result<BTreeMap<String, Vec<String>>> {
    let mut result = BTreeMap::<String, Vec<String>>::new();
    while let Some(key) = args.pop_front() {
        ensure!(flags.contains(&key.as_str()), "unknown option {key}");
        let value = if key == "--timing" {
            String::new()
        } else {
            args.pop_front()
                .with_context(|| format!("{key} needs a value"))?
        };
        let values = result.entry(key.clone()).or_default();
        ensure!(
            values.is_empty() || repeat.contains(&key.as_str()),
            "repeated {key}"
        );
        values.push(value);
    }
    Ok(result)
}

fn run(args: Vec<String>) -> Result<()> {
    let split = args
        .iter()
        .position(|a| a == "--")
        .context("missing -- COMMAND")?;
    let opts = options(
        args[..split].iter().cloned().collect(),
        &[
            "--cols", "--rows", "--script", "--out", "--env", "--theme", "--cwd", "--raw",
        ],
        &["--env"],
    )?;
    let get = |key| opts.get(key).map(|values| values[0].as_str());
    let required = |key| get(key).with_context(|| format!("missing {key}"));
    let cols = required("--cols")?
        .parse()
        .context("invalid column count")?;
    let rows = required("--rows")?.parse().context("invalid row count")?;
    let theme = get("--theme").unwrap_or("dark").parse()?;
    let mut vars = opts
        .get("--env")
        .into_iter()
        .flatten()
        .map(|value| {
            let (key, value) = value.split_once('=').context("expected --env KEY=VALUE")?;
            ensure!(!key.is_empty(), "environment variable name is empty");
            Ok((key, value))
        })
        .collect::<Result<Vec<_>>>()?;
    let path = required("--script")?.as_ref();
    let out = required("--out")?.as_ref();
    let command = &args[split + 1..];
    ensure!(!command.is_empty(), "missing command");
    let script = script::Script::load(path)?;
    let mut clock = script.clock_epoch().map(clock::Clock::new).transpose()?;
    if let Some(clock) = clock.as_ref() {
        ensure!(
            !vars.iter().any(|(key, _)| *key == "VIS_TUI_CLOCK"),
            "the script sets VIS_TUI_CLOCK"
        );
        vars.push((
            "VIS_TUI_CLOCK",
            clock.path().to_str().context("invalid clock path")?,
        ));
    }
    let cwd = get("--cwd").map(Path::new);
    let mut terminal = terminal::Terminal::spawn(cols, rows, theme, command, &vars, cwd)?;
    if let Some(path) = get("--raw") {
        terminal.capture_raw(Path::new(path))?;
    }
    let result = script.execute(&mut terminal, out, clock.as_mut());
    let flush = terminal.flush_raw();
    result.and(flush)
}

fn gateway(mut args: VecDeque<String>) -> Result<()> {
    match args.pop_front().as_deref() {
        Some("record") => {
            let opts = options(args, &["--upstream", "--token", "--out", "--port"], &[])?;
            let get = |key| {
                opts.get(key)
                    .map(|values| values[0].as_str())
                    .with_context(|| format!("missing {key}"))
            };
            let port = get("--port")?.parse().context("invalid port")?;
            gateway::record(
                port,
                get("--upstream")?,
                get("--token")?,
                get("--out")?.as_ref(),
            )
        }
        Some("replay") => {
            let path = args.pop_front().context("missing world file")?;
            let opts = options(args, &["--port", "--timing", "--workspace"], &[])?;
            let port = opts.get("--port").context("missing --port")?[0]
                .parse()
                .context("invalid port")?;
            let workspace = opts.get("--workspace").map(|values| values[0].as_str());
            gateway::replay(
                port,
                path.as_ref(),
                opts.contains_key("--timing"),
                workspace,
            )
        }
        _ => bail!("expected gateway record or replay\n{USAGE}"),
    }
}

fn dispatch(mut args: VecDeque<String>) -> Result<()> {
    match args.pop_front().as_deref() {
        Some("run") => run(args.into()),
        Some("compare") if args.len() == 2 => grid::compare(args[0].as_ref(), args[1].as_ref()),
        Some("gateway") => gateway(args),
        Some("screens") => {
            let path = args.pop_front().context("missing raw file")?;
            let opts = options(args, &["--cols", "--rows"], &[])?;
            let get = |key| -> Result<u16> {
                opts.get(key).with_context(|| format!("missing {key}"))?[0]
                    .parse()
                    .with_context(|| format!("invalid {key}"))
            };
            frames::screens(path.as_ref(), get("--cols")?, get("--rows")?)
        }
        Some("frames") => {
            let path = args.pop_front().context("missing raw file")?;
            let list = args.iter().any(|a| a == "--list");
            args.retain(|a| a != "--list");
            let opts = options(args, &["--cells", "--check"], &[])?;
            let cells = match opts.get("--cells") {
                Some(values) => values[0].parse().context("invalid cell count")?,
                None => 0,
            };
            let check = match opts.get("--check").map(|values| values[0].as_str()) {
                None => frames::Check::None,
                Some("steady") => frames::Check::Steady,
                Some("resize") => frames::Check::Resize,
                Some(other) => bail!("unknown check {other}"),
            };
            frames::command(path.as_ref(), cells, list, check)
        }
        Some("--help" | "-h") => {
            println!("{USAGE}");
            Ok(())
        }
        _ => bail!("{USAGE}"),
    }
}

fn main() -> std::process::ExitCode {
    match dispatch(env::args().skip(1).collect()) {
        Ok(()) => std::process::ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("tuidiff: {error:#}");
            std::process::ExitCode::FAILURE
        }
    }
}
