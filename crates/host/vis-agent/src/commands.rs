//! The commands that this binary owns.
use crate::{
    apparmor,
    cli::{self, Parsed},
    completions, desktop, dev,
    install::{self, Choice},
    pathenv,
    paths::{self, Layout},
    source::Source,
    state::{self, PathEntry, Record},
    track::{self, Part, Target, Track, Wanted},
    ui::{self, Ctx, fail},
    uninstall,
};
use std::{
    fs, io,
    path::{Path, PathBuf},
    process::ExitCode,
};

/// Run a command of this binary. `None` when the engine owns the command.
pub(crate) fn launcher(ctx: &Ctx, args: &[String]) -> Option<io::Result<ExitCode>> {
    let (command, rest) = args.split_first()?;
    match command.as_str() {
        "completion" => {
            return Some(completion_command(ctx, rest));
        }
        "__complete" => {
            let text = vis_gateway::vis_cli::completion::complete(
                rest,
                cli::COMPLETION,
                &mut vis_gateway::completion_values,
            );
            ui::print_raw(&text);
            return Some(Ok(ExitCode::SUCCESS));
        }
        _ => {}
    }
    if command == "desktop" {
        return Some(desktop_command(ctx, rest));
    }
    if command == "switch" {
        // `switch` only called `update`. Point an old habit to the new form.
        let target = rest.first().map_or("<track or version>", String::as_str);
        let target = if target == "list" { "--list" } else { target };
        return Some(Err(fail(&[
            "switch is gone: update takes the track or the version".to_owned(),
            format!("Run: vis-agent update {target}"),
        ])));
    }
    let (name, spec, help, run): (&str, cli::Spec, &str, Runner) = match command.as_str() {
        "install" => ("install", cli::INSTALL, cli::INSTALL_HELP, install),
        "update" | "upgrade" => ("update", cli::UPDATE, cli::UPDATE_HELP, update_command),
        "rollback" => ("rollback", cli::NONE, cli::ROLLBACK_HELP, rollback),
        "apparmor" => ("apparmor", cli::NONE, cli::APPARMOR_HELP, apparmor_command),
        "uninstall" => (
            "uninstall",
            cli::UNINSTALL,
            cli::UNINSTALL_HELP,
            uninstall_command,
        ),
        _ => return None,
    };
    Some(
        parse(ctx, name, rest, spec, help)
            .and_then(|parsed| parsed.map_or(Ok(()), |parsed| run(ctx, &parsed)))
            .map(|()| ExitCode::SUCCESS),
    )
}

fn completion_command(ctx: &Ctx, args: &[String]) -> io::Result<ExitCode> {
    if let Some((command, rest)) = args.split_first()
        && command == "install"
    {
        return match rest {
            [] => completions::install_command(ctx).map(|()| ExitCode::SUCCESS),
            [flag] if matches!(flag.as_str(), "--help" | "-h") => {
                ctx.print(completions::INSTALL_HELP);
                Ok(ExitCode::SUCCESS)
            }
            _ => Err(ui::fail1(completions::INSTALL_HELP.trim_end())),
        };
    }
    if args.is_empty()
        || args
            .iter()
            .any(|arg| matches!(arg.as_str(), "--help" | "-h"))
    {
        ctx.print(completions::INSTALL_HELP);
    }
    Ok(emit(&vis_gateway::vis_cli::completion_command(
        &paths::program_name(),
        args,
    )))
}

fn desktop_command(ctx: &Ctx, args: &[String]) -> io::Result<ExitCode> {
    // `-v` is the short form of `--verbose`, as for the other commands.
    let args: Vec<String> = args
        .iter()
        .map(|arg| {
            if arg == "-v" {
                "--verbose".to_owned()
            } else {
                arg.clone()
            }
        })
        .collect();
    parse(ctx, "desktop", &args, cli::DESKTOP, desktop::HELP)?
        .map_or(Ok(ExitCode::SUCCESS), |parsed| {
            desktop::run(ctx, &parsed, desktop::engine(&ctx.layout))
        })
}

/// Write an engine output and give its exit code.
fn emit(output: &vis_gateway::vis_cli::Output) -> ExitCode {
    ui::print_raw(&output.stdout);
    if !output.stderr.is_empty() {
        let _ = io::Write::write_all(&mut io::stderr().lock(), output.stderr.as_bytes());
    }
    ExitCode::from(output.code)
}

type Runner = fn(&Ctx, &Parsed) -> io::Result<()>;

fn update_command(ctx: &Ctx, parsed: &Parsed) -> io::Result<()> {
    if parsed.flag("list") {
        return list(ctx);
    }
    // `--track` is not in the help: older desktop apps and scripts pass it.
    let hidden = parsed.value("track");
    let Some(identifier) = parsed.positional.first() else {
        return update(ctx, parsed, None, hidden);
    };
    match track::target(identifier).map_err(|lines| fail(&lines))? {
        Target::Latest => update(ctx, parsed, None, hidden),
        Target::Track(track) => update(ctx, parsed, None, Some(track.name())),
        Target::Tag(tag) => update(ctx, parsed, Some(&tag), hidden),
        Target::CommitPrefix(prefix) => {
            let source = Source::new(&ctx.env)?;
            let tags = source.beta_tags(&prefix).map_err(|error| {
                fail(&[
                    format!("update: {error}"),
                    "Give the full 40-character commit: vis-agent update <commit>".to_owned(),
                ])
            })?;
            let tag = track::match_commit_prefix(&prefix, &tags).map_err(|lines| fail(&lines))?;
            update(ctx, parsed, Some(&tag), hidden)
        }
    }
}

fn uninstall_command(ctx: &Ctx, parsed: &Parsed) -> io::Result<()> {
    let mode = if parsed.flag("dry-run") {
        uninstall::Mode::DryRun
    } else if parsed.flag("yes") {
        uninstall::Mode::Yes
    } else {
        uninstall::Mode::Ask
    };
    uninstall::run(ctx, mode, parsed.flag("keep-data"))
}

/// `Ok(None)` after help was shown.
fn parse(
    ctx: &Ctx,
    name: &str,
    args: &[String],
    spec: cli::Spec,
    help: &str,
) -> io::Result<Option<Parsed>> {
    let parsed = cli::parse(name, args, spec).map_err(|lines| {
        // Vis shows the uninstall help before its argument error.
        if name == "uninstall" {
            ctx.print(help);
        }
        fail(&lines)
    })?;
    if parsed.help {
        ctx.print(help);
        return Ok(None);
    }
    Ok(Some(parsed))
}

fn choice(ctx: &Ctx, parsed: &Parsed, plan: track::Plan) -> io::Result<Choice> {
    let components = match parsed.value("components") {
        Some(list) => track::components(list).ok_or_else(|| {
            fail(&[
                format!("unknown components '{list}'"),
                "Use none, all, or tui, web and desktop separated by commas.".to_owned(),
            ])
        })?,
        None => state::components(&ctx.layout),
    };
    let runtimes = match parsed.value("runtimes") {
        Some(list) => track::runtimes(list).ok_or_else(|| {
            fail(&[
                format!("invalid runtime list '{list}'"),
                "Use all, none, or comma-separated runtime IDs.".to_owned(),
            ])
        })?,
        None => state::runtimes(&ctx.layout),
    };
    let only = parsed
        .value("only")
        .map(Part::parse)
        .transpose()
        .map_err(|lines| fail(&lines))?;
    if only.is_some() && plan.track != Track::Dev {
        return Err(fail(&[
            "--only works on the dev track".to_owned(),
            "A release or beta ships every part in one archive. Run: vis-agent update".to_owned(),
        ]));
    }
    if plan.track == Track::Dev && runtimes != "all" && runtimes != "none" {
        return Err(fail(&[
            "runtime packages by ID require a release build".to_owned(),
            "Use the release or beta track.".to_owned(),
        ]));
    }
    Ok(Choice {
        track: plan.track,
        wanted: plan.wanted,
        edition: "vis".to_owned(),
        components,
        runtimes,
        keep_gateway: parsed.flag("keep-gateway"),
        only,
    })
}

fn run_choice(ctx: &Ctx, choice: &Choice) -> io::Result<()> {
    match choice.track {
        Track::Dev => {
            dev::install(ctx, choice)?;
        }
        Track::Release | Track::Beta => {
            let source = Source::new(&ctx.env)?;
            install::release(ctx, &source, choice)?;
        }
    }
    match choice.only {
        Some(part) => ctx.say(&format!(
            "installed the {} of the {} track; the other parts are unchanged",
            part.name(),
            choice.track
        )),
        None => ctx.say(&format!(
            "installed the {} track (components: {})",
            choice.track, choice.components
        )),
    }
    install::clean_runtime_store(ctx);
    desktop::after_update(ctx, choice.track, &choice.components);
    Ok(())
}

fn update(
    ctx: &Ctx,
    parsed: &Parsed,
    target: Option<&str>,
    track_name: Option<&str>,
) -> io::Result<()> {
    let record = Record::read(&ctx.layout)?;
    let plan =
        track::plan(target, track_name, state::track(&ctx.layout)).map_err(|lines| fail(&lines))?;
    let choice = choice(ctx, parsed, plan)?;
    run_choice(ctx, &choice)?;
    match record {
        Some(record) if record.edition != "vis" => {
            let record = Record {
                edition: "vis".to_owned(),
                ..record
            };
            record.write(&ctx.layout)?;
            completions::install(ctx, true);
        }
        Some(_) => completions::install(ctx, true),
        None => ctx.say("no vis-agent command is installed; run vis-agent install to add one"),
    }
    Ok(())
}

fn expand(ctx: &Ctx, text: &str) -> io::Result<PathBuf> {
    let path = PathBuf::from(text);
    let path = match path.strip_prefix("~") {
        Ok(tail) => paths::user_home(&ctx.env)
            .ok_or_else(|| io::Error::other("Set HOME to use ~"))?
            .join(tail),
        Err(_) => path,
    };
    std::path::absolute(path)
}

/// The folder of the public command, created if needed, and the command path.
fn command_path(ctx: &Ctx, parsed: &Parsed) -> io::Result<(PathBuf, PathBuf)> {
    let dir = match parsed.value("install-dir") {
        Some(dir) => expand(ctx, dir)?,
        None => paths::default_command_dir(&ctx.env, &ctx.layout)?,
    };
    let command = dir.join(paths::command_file());
    if command.is_dir() {
        return Err(fail(&[format!(
            "{} is a folder; move it aside first",
            command.display()
        )]));
    }
    fs::create_dir_all(&dir).map_err(|error| {
        fail(&[
            format!("cannot write to {}: {error}", dir.display()),
            "Choose a folder that you can write with --install-dir or VIS_INSTALL_DIR.".to_owned(),
        ])
    })?;
    Ok((dir, command))
}

/// Add `dir` to PATH and record the change, so that uninstall can undo it.
fn add_to_path(ctx: &Ctx, dir: &Path, record: &mut Record) -> io::Result<()> {
    let entry = match pathenv::add(&ctx.env, dir) {
        Ok(Some(entry)) => entry,
        Ok(None) => return Ok(()),
        Err(error) => {
            ctx.warn(&format!("could not add {} to PATH: {error}", dir.display()));
            return Ok(());
        }
    };
    match &entry {
        PathEntry::Profile { file, .. } => ctx.say(&format!(
            "added {} to PATH in {}",
            dir.display(),
            file.display()
        )),
        PathEntry::WindowsUser { .. } => {
            ctx.say(&format!("added {} to the user Path", dir.display()));
        }
    }
    record.path_entry = Some(entry);
    record.write(&ctx.layout)?;
    ctx.print("\nStart a new shell before you use vis-agent by name.\n");
    Ok(())
}

fn next_steps(ctx: &Ctx, choice: &Choice, pinned: bool) {
    let tui = if track::has_component(&choice.components, "tui") {
        "; vis-agent tui"
    } else {
        ""
    };
    ctx.print(&format!("Run: vis-agent help{tui}\n"));
    if !pinned {
        ctx.print(&format!(
            "Update this track: vis-agent update {}\n",
            choice.track
        ));
    }
    ctx.print("Return to the latest complete stable release: vis-agent update release\n");
}

fn install(ctx: &Ctx, parsed: &Parsed) -> io::Result<()> {
    let previous = Record::read(&ctx.layout)?;
    let (dir, command) = command_path(ctx, parsed)?;
    let plan = track::plan(parsed.value("version"), parsed.value("track"), None)
        .map_err(|lines| fail(&lines))?;
    let pinned = matches!(plan.wanted, Wanted::Tag(_));
    let choice = choice(ctx, parsed, plan)?;
    let kept_entry = previous
        .as_ref()
        .filter(|record| record.command == command)
        .and_then(|record| record.path_entry.clone());
    let mut record = Record {
        command: command.clone(),
        edition: "vis".to_owned(),
        path_entry: kept_entry,
    };
    // The record names the command, so the installation writes it.
    record.write(&ctx.layout)?;
    if let Err(error) = run_choice(ctx, &choice) {
        restore(&ctx.layout, previous.as_ref());
        return Err(error);
    }
    install::refresh_command(ctx)?;
    if !parsed.flag("no-modify-path") && !pathenv::on_path(&ctx.env, &dir) {
        add_to_path(ctx, &dir, &mut record)?;
    }
    completions::install(ctx, !parsed.flag("no-modify-path"));
    ctx.say(&format!("installed {}", command.display()));
    next_steps(ctx, &choice, pinned);
    let consent = match (parsed.flag("apparmor"), parsed.flag("no-apparmor")) {
        (true, true) => {
            return Err(fail(&[
                "use --apparmor or --no-apparmor, not both".to_owned()
            ]));
        }
        (true, false) => apparmor::Consent::Yes,
        (false, true) => apparmor::Consent::No,
        (false, false) => apparmor::Consent::Ask,
    };
    // The release is installed. A profile that does not load is a warning only.
    if let Err(error) = apparmor::after_install(ctx, consent) {
        ctx.warn(&format!("cannot add the AppArmor profile: {error}"));
    }
    Ok(())
}

fn apparmor_command(ctx: &Ctx, _: &Parsed) -> io::Result<()> {
    apparmor::command(ctx)
}

fn restore(layout: &Layout, previous: Option<&Record>) {
    let _ = previous.map_or_else(
        || fs::remove_file(layout.file(state::RECORD)),
        |record| record.write(layout),
    );
}

fn list(ctx: &Ctx) -> io::Result<()> {
    let recorded =
        state::track(&ctx.layout).map_or_else(|| "unset".to_owned(), |track| track.to_string());
    let selection = state::selection(&ctx.layout);
    let edition =
        Record::read(&ctx.layout)?.map_or_else(|| ctx.edition.to_owned(), |record| record.edition);
    match &selection {
        Some(selection) => ctx.say(&format!(
            "installed {edition} {} revision {} (track {recorded})",
            selection.stamp.version, selection.stamp.commit
        )),
        None => ctx.say(&format!("no Vis build is installed (track {recorded})")),
    }
    if let Some(rollback) = selection
        .as_ref()
        .and_then(|selection| selection.rollback.clone())
    {
        ctx.say(&format!("vis-agent rollback selects {rollback}"));
    }
    if let Some(reference) = state::read_line(&ctx.layout.file("ref")) {
        ctx.say(&format!("dev source pinned at {reference}"));
    }
    let mut out = String::from("\nTRACKS\n");
    for (name, doc) in [
        ("release", "newest complete stable release"),
        ("beta", "newest published beta"),
        ("dev", "newest main source, built here with Cargo"),
    ] {
        out.push_str(&format!("  {name:<18} {doc}\n"));
    }
    let source = Source::new(&ctx.env)?;
    if let Ok(beta) = source.beta() {
        out.push_str(&format!("\n  beta is {beta} today\n"));
    }
    let tags = source.tags();
    let mark = |tag: &str| {
        if selection
            .as_ref()
            .and_then(|selection| selection.stamp.tag())
            .as_deref()
            == Some(tag)
        {
            "  (installed)"
        } else {
            ""
        }
    };
    if tags.is_empty() {
        out.push_str("\nVERSIONS\n  unavailable right now; naming a version still works.\n");
    } else {
        out.push_str("\nRELEASES\n");
        for tag in tags.iter().filter(|tag| tag.starts_with('v')) {
            out.push_str(&format!("  {tag}{}\n", mark(tag)));
        }
        out.push_str("\nBETAS\n");
        for tag in tags.iter().filter(|tag| tag.starts_with("beta-")) {
            out.push_str(&format!("  {tag}{}\n", mark(tag)));
        }
    }
    ctx.print(&out);
    Ok(())
}

fn rollback(ctx: &Ctx, _parsed: &Parsed) -> io::Result<()> {
    let stamp = install::rollback(ctx)?;
    install::clean_runtime_store(ctx);
    ctx.say(&format!(
        "selected the previous build {} revision {} ({}). A running gateway keeps its build until it stops.",
        stamp.version, stamp.commit, stamp.track
    ));
    Ok(())
}
