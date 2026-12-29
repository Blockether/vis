//! The public `vis-agent` command: one binary with the engine, the
//! gateway, the installer, update, rollback and uninstall.
//!
//! The same binary has two roles. Installed as the public command (the path in
//! `$VIS_HOME/install/install.json`), it starts the engine of the selected bundle
//! for each engine command. Anywhere else (in a bundle, a Cargo build, a
//! download) it is the engine itself. The commands of this crate run in place
//! in both roles. See `docs/RELEASE.md`.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

mod archive;
mod arguments;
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
mod ui;
mod uninstall;

use std::{env, ffi::OsString, io, path::PathBuf, process::ExitCode};
use vis_contract::env::Var;

/// Run the engine with these arguments.
pub type Engine = fn(Vec<String>) -> io::Result<()>;

/// The entry point of the binary. `edition` is `vis`.
pub fn main(engine: Engine, edition: &'static str) -> ExitCode {
    // The gateway, its sessions, the store and the sandbox programs share one table of
    // descriptors. A small default limit can starve the control plane.
    #[cfg(unix)]
    vis_tools::worker::host::open_files::raise(vis_tools::worker::host::open_files::PLENTY);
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
    if Var::VisHome.os().is_none() {
        // The engine and the gateway use the same state folder.
        #[expect(
            clippy::disallowed_methods,
            reason = "the engine in this process and its children read one state folder"
        )]
        // SAFETY: no other thread runs yet.
        unsafe {
            env::set_var(Var::VisHome, &layout.home);
        };
    }
    let ctx = ui::Ctx {
        env,
        layout,
        edition,
    };
    // `vis-agent --debug desktop` is `vis-agent desktop --debug`, as in Vis.
    let words = arguments::plan(&args);
    let own = if words.first().is_some_and(|word| word == "desktop") {
        &words
    } else {
        &args
    };
    let result = commands::launcher(&ctx, own).unwrap_or_else(|| launch(&ctx, &args, engine));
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
fn static_answer(args: &[String]) -> bool {
    matches!(
        vis_gateway_server::vis_cli::parse(arguments::plan(args)).1,
        vis_gateway_server::vis_cli::Command::Display(_)
            | vis_gateway_server::vis_cli::Command::Version
    )
}

fn launch(ctx: &ui::Ctx, args: &[String], engine: Engine) -> io::Result<ExitCode> {
    let remote = ctx.env.get(Var::GatewayUrl).is_some();
    // The public command runs the selected bundle. When that bundle is this
    // build, help and version need no second process.
    let in_process = || static_answer(args) && selected_is_this_build(ctx);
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
        if selection.stamp.track == track::Track::Dev
            && !remote
            && ctx.env.get(Var::WebDir).is_none()
            && state::components(&ctx.layout).web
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
    launch_engine(ctx, arguments::plan(args), engine)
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
