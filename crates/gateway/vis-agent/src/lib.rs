//! The public `vis-agent` command: one binary with the engine, the
//! gateway, the installer, update, rollback and uninstall.
//!
//! The same binary has two roles. Installed as the public command (the path in
//! `$VIS_HOME/install/install.json`), it starts the engine of the selected bundle
//! for each engine command. Anywhere else (in a bundle, a Cargo build, a
//! download) it is the engine itself. The commands of this crate run in place
//! in both roles. See `docs/RELEASE.md`.
mod archive;
mod cli;
mod commands;
mod completions;
mod desktop;
mod dev;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod extension_install;
mod forward;
mod http;
mod install;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod package_fetch;
mod parts;
mod pathenv;
mod paths;
mod running;
#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
mod runtime_install;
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

/// The entry point of the binary. `edition` is `vis`.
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
    // A jailed extension worker has no Vis home: it must not reach the launcher.
    if let Some(result) = vis_gateway_server::extension_worker(&args) {
        return result.map_or_else(
            |error| {
                eprintln!("vis-agent: {error}");
                ExitCode::from(1)
            },
            |()| ExitCode::SUCCESS,
        );
    }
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
    // `vis-agent --debug desktop` is `vis-agent desktop --debug`, as in Vis.
    let own = if let tui::Launch::Engine(words) = tui::plan(&args, false).0
        && words.first().is_some_and(|w| w == "desktop")
    {
        words
    } else {
        args.clone()
    };
    let result = commands::launcher(&ctx, &own).unwrap_or_else(|| launch(&ctx, &args, engine));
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

/// True when the selected bundle is this build: same version, commit and edition.
fn selected_is_this_build(ctx: &ui::Ctx) -> bool {
    let (Some(version), Some(commit)) = (option_env!("VIS_VERSION"), option_env!("VIS_BUILD_ID"))
    else {
        return false;
    };
    let edition_matches = state::Record::read(&ctx.layout)
        .ok()
        .flatten()
        .is_some_and(|record| record.edition == ctx.edition);
    edition_matches
        && state::selection(&ctx.layout).is_some_and(|selection| {
            selection.stamp.version == version.trim() && selection.stamp.commit == commit.trim()
        })
}

/// True when the engine answers these arguments from its command tree alone
/// (help, version, a usage error), without the bundle, files or the network.
fn static_answer(args: &[String], remote: bool) -> bool {
    let tui::Launch::Engine(words) = tui::plan(args, remote).0 else {
        return false;
    };
    matches!(
        vis_gateway_server::vis_cli::parse(words).1,
        vis_gateway_server::vis_cli::Command::Display(_)
            | vis_gateway_server::vis_cli::Command::Version
    )
}

fn launch(ctx: &ui::Ctx, args: &[String], engine: Engine) -> io::Result<ExitCode> {
    let remote = ctx.env.get("VIS_GATEWAY_URL").is_some();
    // The public command runs the selected bundle. When that bundle is this
    // build, help and version need no second process.
    let in_process = || static_answer(args, remote) && selected_is_this_build(ctx);
    if let Some(command) = public_command(ctx).filter(|_| !in_process()) {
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
        // A terminal client without a local gateway needs no engine: start it at once.
        let bundle_tui = ctx.layout.bundle(&selection.bundle).join(paths::tui_file());
        if let tui::Launch::RemoteTui(words) = tui::plan(args, remote).0
            && bundle_tui.is_file()
        {
            return forward::run(&bundle_tui, &words, &[]);
        }
        if selection.stamp.track == "dev"
            && !remote
            && ctx.env.get("VIS_WEB_DIR").is_none()
            && track::has_component(&state::components(&ctx.layout), "web")
        {
            use vis_gateway_server::vis_cli::{self, Command, GatewayCommand};
            let (globals, command) = vis_cli::parse(args.iter().cloned());
            if globals.gateway.is_none()
                && matches!(command, Command::Gateway(GatewayCommand::Web, _))
            {
                dev::prepare_web(ctx, &selection)?;
            }
        }
        return forward::run(&bundle_engine, args, &[]);
    }
    match tui::plan(args, remote).0 {
        tui::Launch::Engine(args) => launch_engine(ctx, args, engine),
        tui::Launch::LocalTui { before, after } => {
            let tui = tui_path(ctx)?;
            engine(tui::local_tui_args(&before, &tui.to_string_lossy(), &after))?;
            Ok(ExitCode::SUCCESS)
        }
        tui::Launch::RemoteTui(args) => forward::run(&tui_path(ctx)?, &args, &[]),
    }
}

fn launch_engine(ctx: &ui::Ctx, args: Vec<String>, engine: Engine) -> io::Result<ExitCode> {
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    if let Some(result) =
        runtime_install::command(ctx, &args).or_else(|| extension_install::command(ctx, &args))
    {
        return result.map(|()| ExitCode::SUCCESS);
    }
    engine(args)?;
    Ok(ExitCode::SUCCESS)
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
