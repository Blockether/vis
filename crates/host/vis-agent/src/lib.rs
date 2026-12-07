//! The public `vis-agent` command: one binary per edition with the engine, the
//! gateway, the installer, update, switch, rollback and uninstall.
//!
//! The same binary has two roles. Installed as the public command (the path in
//! `$VIS_HOME/install/install.json`), it starts the engine of the selected bundle
//! for each engine command. Anywhere else (in a bundle, a Cargo build, a
//! download) it is the engine itself. The commands of this crate run in place
//! in both roles. See `docs/RELEASE.md`.
mod archive;
mod cli;
mod commands;
mod dev;
mod forward;
mod http;
mod install;
mod pathenv;
mod paths;
mod source;
mod state;
mod sums;
mod track;
mod tui;
mod ui;
mod uninstall;

use std::{
    env,
    ffi::OsString,
    io,
    path::{Path, PathBuf},
    process::ExitCode,
};

/// Run the engine with these arguments.
pub type Engine = fn(Vec<String>) -> io::Result<()>;

/// The entry point of the binary. `edition` is `vis-micro` or `vis`.
pub fn main(engine: Engine, edition: &'static str) -> ExitCode {
    forward::raise_open_files();
    let env = paths::Env::process();
    let Ok(args) = env::args_os()
        .skip(1)
        .map(OsString::into_string)
        .collect::<Result<Vec<String>, _>>()
    else {
        ui::report(&env, &ui::fail1("each argument must be valid Unicode"));
        return ExitCode::from(2);
    };
    let layout = match paths::Layout::new(&env) {
        Ok(layout) => layout,
        Err(error) => {
            ui::report(&env, &error);
            return ExitCode::from(1);
        }
    };
    if env::var_os("VIS_HOME").is_none_or(|home| home.to_string_lossy().trim().is_empty()) {
        // The engine, the gateway and the terminal client use the same state folder.
        // SAFETY: no other thread runs yet.
        unsafe { env::set_var("VIS_HOME", &layout.home) };
    }
    let ctx = ui::Ctx {
        env,
        layout,
        edition,
    };
    let result = commands::launcher(&ctx, &args).map_or_else(
        || launch(&ctx, &args, engine),
        |result| result.map(|()| ExitCode::SUCCESS),
    );
    result.unwrap_or_else(|error| {
        ui::report(&ctx.env, &error);
        ExitCode::from(1)
    })
}

/// True when this process is the installed public command.
fn public_command(ctx: &ui::Ctx) -> Option<PathBuf> {
    let record = state::Record::read(&ctx.layout).ok().flatten()?;
    let me = env::current_exe().ok()?;
    paths::same_file(&record.command, &me).then_some(record.command)
}

fn launch(ctx: &ui::Ctx, args: &[String], engine: Engine) -> io::Result<ExitCode> {
    if let Some(command) = public_command(ctx) {
        install::remove_old_commands(&command);
        let selection = state::selection(&ctx.layout).ok_or_else(|| {
            ui::fail(&[
                "no Vis build is installed".to_owned(),
                "Install it: vis-agent update".to_owned(),
            ])
        })?;
        let bundle_engine = ctx
            .layout
            .bundle(&selection.bundle)
            .join(paths::engine_file());
        if !bundle_engine.is_file() {
            return Err(ui::fail(&[
                format!("the selected build {} is incomplete", selection.bundle),
                "Repair it: vis-agent update".to_owned(),
            ]));
        }
        return forward::run(&bundle_engine, args, &[]);
    }
    let remote = ctx.env.get("VIS_GATEWAY_URL").is_some();
    match tui::plan(args, remote).0 {
        tui::Launch::Engine(args) => {
            let help = matches!(args.as_slice(), [one] if matches!(one.as_str(), "help" | "--help" | "-h"));
            engine(args)?;
            if help {
                ctx.print(cli::HELP_SECTION);
            }
            Ok(ExitCode::SUCCESS)
        }
        tui::Launch::LocalTui { before, after } => {
            let tui = tui_path(ctx)?;
            engine(tui::local_tui_args(&before, &tui.to_string_lossy(), &after))?;
            Ok(ExitCode::SUCCESS)
        }
        tui::Launch::RemoteTui(args) => forward::run(&tui_path(ctx)?, &args, &[]),
    }
}

/// The terminal client next to this engine.
fn tui_path(ctx: &ui::Ctx) -> io::Result<PathBuf> {
    let exe = env::current_exe()?;
    let path = exe.parent().map_or_else(
        || PathBuf::from(paths::tui_file()),
        |dir| dir.join(paths::tui_file()),
    );
    if is_file(&path) {
        return Ok(path);
    }
    let selected = state::components(&ctx.layout);
    Err(if track::has_component(&selected, "tui") {
        ui::fail(&[
            "the terminal client is not installed".to_owned(),
            "Run: vis-agent update".to_owned(),
        ])
    } else {
        ui::fail(&[
            "the terminal client is not a selected component".to_owned(),
            format!(
                "Add it: vis-agent update --components {}",
                track::with_component(&selected, "tui")
            ),
        ])
    })
}

fn is_file(path: &Path) -> bool {
    path.is_file()
}
