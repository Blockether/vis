//! Native engine CLI. The parser does not perform I/O or start the engine.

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

mod arguments;
mod command;
pub mod completion;
mod help;
mod name;
mod specs;

use std::io::{self, Write};

pub use arguments::Arguments;
pub use command::{
    AutomationAction, Automations, Extension, GatewayCommand, LocalCommand, Mcp, McpAction,
    McpServers, Projects, Providers, Runtime, SessionAction, Sessions, Speech,
};
pub use name::Name;

pub const UNIMPLEMENTED: &str = "vis-agent: not implemented in this build";
pub const UNIMPLEMENTED_EXIT: u8 = 2;

#[derive(Default)]
pub struct Globals {
    pub gateway: Option<String>,
    pub gateway_token: Option<String>,
    pub runtime: Option<String>,
    pub user_home: Option<String>,
    pub debug: bool,
    pub measure: bool,
}

impl std::fmt::Debug for Globals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Globals").finish_non_exhaustive()
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum Command {
    Gateway(GatewayCommand, Arguments),
    Local(LocalCommand, Arguments),
    Display(Output),
    Version,
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct Output {
    pub stdout: String,
    pub stderr: String,
    pub code: u8,
}

impl Output {
    pub fn stdout(text: impl Into<String>) -> Self {
        Self {
            stdout: text.into(),
            ..Self::default()
        }
    }

    pub fn user_error(text: impl std::fmt::Display) -> Self {
        Self {
            stderr: format!("vis-agent: {text}\n"),
            code: 2,
            ..Self::default()
        }
    }

    pub fn unimplemented() -> Self {
        Self {
            stderr: format!("{UNIMPLEMENTED}\n"),
            code: UNIMPLEMENTED_EXIT,
            ..Self::default()
        }
    }
}

pub trait GatewayClient {
    fn execute(&mut self, globals: &Globals, command: GatewayCommand, args: Arguments) -> Output;
}

pub trait Local {
    fn execute(&mut self, globals: &Globals, command: LocalCommand, args: Arguments) -> Output;
}

pub fn dispatch(
    globals: &Globals,
    command: Command,
    version: &str,
    gateway: &mut impl GatewayClient,
    local: &mut impl Local,
) -> Output {
    match command {
        Command::Version => Output::stdout(format!("vis-agent {version}\n")),
        Command::Display(out) => out,
        Command::Gateway(cmd, args) => gateway.execute(globals, cmd, args),
        Command::Local(cmd, args) => local.execute(globals, cmd, args),
    }
}

pub fn run(
    args: impl IntoIterator<Item = String>,
    version: &str,
    gateway: &mut impl GatewayClient,
    local: &mut impl Local,
) -> io::Result<u8> {
    let (globals, command) = parse(args);
    let output = dispatch(&globals, command, version, gateway, local);
    io::stdout().write_all(output.stdout.as_bytes())?;
    io::stderr().write_all(output.stderr.as_bytes())?;
    Ok(output.code)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Text,
    Bool,
    Int,
}

struct Arg {
    name: Name,
    doc: &'static str,
    kind: Kind,
    flag: bool,
    required: bool,
    variadic: bool,
}

/// What a command starts.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Run {
    Gateway(GatewayCommand),
    Local(LocalCommand),
}

struct Spec {
    path: &'static [&'static str],
    doc: &'static str,
    usage: Option<&'static str>,
    raw: bool,
    /// `None` for a word that only holds subcommands.
    run: Option<Run>,
    args: &'static [Arg],
    examples: &'static [&'static str],
}

fn children<'a>(path: &'a [&str]) -> impl Iterator<Item = &'static Spec> + 'a {
    specs::SPECS
        .iter()
        .filter(move |s| s.path.len() == path.len() + 1 && s.path.starts_with(path))
}

fn help_flag(s: &str) -> bool {
    matches!(s, "--help" | "-h")
}

fn globals(args: Vec<String>) -> Result<(Globals, Vec<String>, Vec<String>), String> {
    let mut globals = Globals::default();
    let mut out = Vec::new();
    let mut run = Vec::new();
    let mut args = args.into_iter().peekable();
    while let Some(arg) = args.next_if(|s| s.starts_with("-D")) {
        if let Some(home) = arg.strip_prefix("-Duser.home=") {
            globals.user_home = Some(home.into());
        }
    }
    while let Some(mut arg) = args.next() {
        if arg == "--" {
            out.push(arg.clone());
            run.push(arg);
            let rest: Vec<_> = args.collect();
            run.extend(rest.iter().cloned());
            out.extend(rest);
            break;
        }
        let (flag, inline) = arg
            .split_once('=')
            .map_or((arg.as_str(), None), |(f, v)| (f, Some(v)));
        let slot = match flag {
            "--gateway" => Some(&mut globals.gateway),
            "--gateway-token" => Some(&mut globals.gateway_token),
            "--runtime" => Some(&mut globals.runtime),
            _ => None,
        };
        if let Some(slot) = slot {
            if inline.is_none() && args.peek().is_none_or(|value| value.starts_with("--")) {
                return Err(format!("Expected a value for {flag}"));
            }
            *slot = Some(
                inline
                    .map(str::to_owned)
                    .or_else(|| args.next())
                    .unwrap_or_default(),
            );
            continue;
        }
        match arg.as_str() {
            "--measure" => globals.measure = true,
            "--stream-trace" => (),
            "--debug" | "--verbose" | "-v" => {
                globals.debug = true;
                run.push(arg);
            }
            _ => {
                if arg == "ext" && out.is_empty() {
                    arg = "extension".into();
                }
                let env_value = arg == "--env" && out.first().is_some_and(|s| s == "python");
                out.push(arg.clone());
                run.push(arg);
                if env_value && let Some(value) = args.next() {
                    out.push(value.clone());
                    run.push(value);
                }
            }
        }
    }
    Ok((globals, out, run))
}

fn store_flag(args: &[String]) -> bool {
    args.iter()
        .any(|a| a == "--key-store" || a.starts_with("--key-store="))
}

fn store_usage() -> Output {
    Output::user_error(
        "Invalid gateway start arguments. Use --key-store once after gateway start. Never pass secrets on the command line.",
    )
}

/// The output of `completion ARGS` for the command `program`.
pub fn completion_command(program: &str, args: &[String]) -> Output {
    if store_flag(args) {
        return store_usage();
    }
    match args {
        [shell] if help_flag(shell) => Output::stdout(completion::usage(program)),
        [shell] => completion::Shell::parse(shell).map_or_else(
            || {
                Output::user_error(format!(
                    "unknown shell '{shell}'. Use bash, zsh, fish or powershell."
                ))
            },
            |shell| Output::stdout(completion::script(shell, program)),
        ),
        _ => Output {
            code: 2,
            ..Output::stdout(completion::usage(program))
        },
    }
}

pub fn parse(args: impl IntoIterator<Item = String>) -> (Globals, Command) {
    let (globals, args, run) = match globals(args.into_iter().collect()) {
        Ok(parsed) => parsed,
        Err(error) => {
            return (
                Globals::default(),
                Command::Display(Output::user_error(error)),
            );
        }
    };
    let spec = command_spec(&args);
    let offline = spec.is_some_and(|spec| {
        offline_identity(spec, args.get(spec.path.len()..).unwrap_or_default())
    });
    let command = if offline && (globals.gateway.is_some() || globals.gateway_token.is_some()) {
        Command::Display(Output::user_error(format!(
            "Offline LOCAL operations do not accept --{} or --{}.",
            Name::Gateway,
            Name::GatewayToken,
        )))
    } else if let Some(id) = &globals.runtime
        && !valid_runtime(id)
    {
        let detail = if offline {
            String::new()
        } else {
            format!(": {id:?}")
        };
        Command::Display(Output::user_error(format!(
            "Invalid runtime ID{detail}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter."
        )))
    } else if (globals.gateway.is_some() || globals.gateway_token.is_some())
        && globals
            .gateway
            .as_deref()
            .is_none_or(|s| s.trim().is_empty())
    {
        Command::Display(Output::user_error(
            "--gateway needs a gateway address: HOST, HOST:PORT or http(s)://HOST[:PORT] (or set VIS_GATEWAY_URL).",
        ))
    } else {
        parse_command(&args, run, spec, offline)
    };
    // A misplaced flag may fail before the start command is recognized.
    let options = args.split(|a| a == "--").next().unwrap_or_default();
    let redact = if matches!(&command, Command::Display(_)) {
        &args[..]
    } else {
        options
    };
    if !offline
        && store_flag(redact)
        && !matches!(
            &command,
            Command::Local(LocalCommand::Start, _) | Command::Display(Output { code: 0, .. })
        )
    {
        return (globals, Command::Display(store_usage()));
    }
    (globals, command)
}

fn valid_runtime(id: &str) -> bool {
    id.len() <= 40
        && id.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
        && id
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
}

fn command_spec(args: &[String]) -> Option<&'static Spec> {
    specs::SPECS
        .iter()
        .filter(|s| args.len() >= s.path.len() && args.iter().zip(s.path).all(|(a, b)| a == b))
        .max_by_key(|s| s.path.len())
}

fn offline_identity(spec: &Spec, args: &[String]) -> bool {
    match spec.run {
        Some(Run::Local(LocalCommand::Activate | LocalCommand::Recover)) => true,
        Some(Run::Gateway(command @ (GatewayCommand::Pair | GatewayCommand::Status))) => {
            let name = if command == GatewayCommand::Pair {
                Name::Exchange
            } else {
                Name::Native
            };
            args.iter().any(|arg| {
                arg.strip_prefix("--")
                    .and_then(|flag| Name::read(flag.split_once('=').map_or(flag, |(key, _)| key)))
                    == Some(name)
            })
        }
        _ => false,
    }
}

fn parse_command(args: &[String], run: Vec<String>, spec: Option<&Spec>, offline: bool) -> Command {
    let word = args.first().map(String::as_str);
    if args.is_empty() || (args.len() == 1 && word.is_some_and(|s| s == "help" || help_flag(s))) {
        return Command::Display(Output::stdout(help::root()));
    }
    if args.len() == 1 && matches!(word, Some("version" | "-V" | "--version")) {
        return Command::Version;
    }
    // The launcher supplies the executable. Keep its arguments out of public commands.
    if let [launch, client, raw @ ..] = args
        && launch == "__launch"
        && raw.first().is_some_and(|word| word == "--")
        && client == "desktop"
    {
        return Command::Gateway(GatewayCommand::Desktop, Arguments::from_raw(raw.to_vec()));
    }
    // Shell completion: hidden from the help, so that the help stays as in Vis.
    let hidden = match word {
        Some("completion") => Some(LocalCommand::Completion),
        Some("__complete") => Some(LocalCommand::Complete),
        _ => None,
    };
    if let Some(command) = hidden {
        let words = args.get(1..).unwrap_or_default().to_vec();
        return Command::Local(command, Arguments::from_raw(words));
    }
    if args.len() == 1
        && let Some(word @ ("update" | "upgrade" | "desktop" | "uninstall")) = word
    {
        return Command::Display(Output {
            code: 2,
            ..Output::stdout(format!(
                "vis-agent: `{word}` is handled by the vis-agent command itself, not by the engine.\nRun it through the launcher on your PATH: vis-agent {word}\n"
            ))
        });
    }
    let Some(spec) = spec else {
        if args
            .iter()
            .take_while(|a| a.as_str() != "--")
            .any(|a| matches!(a.as_str(), "-p" | "--print"))
        {
            return one_shot(run);
        }
        return Command::Display(Output {
            code: 2,
            ..Output::stdout(format!(
                "{}\nUnknown command: {}\nTo run a prompt: vis-agent -p \"prompt\"\n",
                help::root(),
                args.join(" ")
            ))
        });
    };
    let residual = &args[spec.path.len()..];
    let wants_help = residual
        .iter()
        .take_while(|s| s.as_str() != "--")
        .any(|s| help_flag(s));
    let before_help: Vec<_> = residual
        .iter()
        .take_while(|s| !help_flag(s))
        .map(String::as_str)
        .collect();
    let parent = children(spec.path).next().is_some();
    if !before_help.is_empty() && (spec.run.is_none() || (wants_help && parent)) {
        return invalid(
            spec,
            format!(
                "Unknown command: vis-agent {} {}",
                spec.path.join(" "),
                before_help.join(" ")
            ),
        );
    }
    let run = match spec.run {
        Some(run) if !wants_help => run,
        _ => return Command::Display(Output::stdout(help::command(spec))),
    };
    let parsed = match parse_leaf(spec, residual, offline) {
        Ok(args) => args,
        // After a parent command without positional arguments, a word that is
        // not a flag names a subcommand that does not exist.
        Err(LeafError::Usage(msg))
            if parent
                && !spec.args.iter().any(|a| !a.flag)
                && msg.starts_with("Unexpected argument") =>
        {
            let words = msg.split_once(": ").map_or("", |(_, words)| words);
            return invalid(
                spec,
                format!("Unknown command: vis-agent {} {words}", spec.path.join(" ")),
            );
        }
        Err(LeafError::Usage(msg)) => return invalid(spec, msg),
        Err(LeafError::Value(msg)) => return Command::Display(Output::user_error(msg)),
    };
    if parsed.flag(Name::Native) {
        if matches!(run, Run::Gateway(GatewayCommand::Status)) && parsed.flag(Name::Db) {
            return invalid(spec, "--native does not accept --db");
        }
        if matches!(run, Run::Gateway(GatewayCommand::Pair)) && !parsed.flag(Name::Exchange) {
            return invalid(spec, "--native requires --exchange PATH");
        }
    }
    if parsed.flag(Name::Exchange) {
        if parsed.flag(Name::Advertise) {
            return invalid(
                spec,
                format!(
                    "--{} cannot be used with --{}",
                    Name::Exchange,
                    Name::Advertise
                ),
            );
        }
        if !parsed.flag(Name::Db) {
            return invalid(
                spec,
                format!("--{} requires --{} PATH", Name::Exchange, Name::Db),
            );
        }
    }
    match run {
        Run::Gateway(command) => Command::Gateway(command, parsed),
        Run::Local(command) => Command::Local(command, parsed),
    }
}

fn invalid(spec: &Spec, message: impl std::fmt::Display) -> Command {
    Command::Display(Output {
        code: 2,
        ..Output::stdout(format!("{message}\n\n{}", help::command(spec)))
    })
}

enum LeafError {
    Usage(String),
    Value(String),
}

const INFER: Option<Run> = Some(Run::Gateway(GatewayCommand::Infer));
const START: Option<Run> = Some(Run::Local(LocalCommand::Start));

/// An option that takes `--name=value` and occurs once.
fn strict_flag(spec: &Spec, name: Name, offline: bool) -> bool {
    spec.run == INFER
        || (spec.run == START && matches!(name, Name::Identity | Name::KeyStore))
        || (offline && matches!(name, Name::Db | Name::Exchange))
}

fn parse_leaf(spec: &Spec, args: &[String], offline: bool) -> Result<Arguments, LeafError> {
    let result = Arguments::from_raw(args.to_vec());
    if spec.raw {
        return Ok(result);
    }
    let mut positional = spec.args.iter().filter(|a| !a.flag).peekable();
    let find = |word: &str| {
        let name = Name::read(word)?;
        spec.args.iter().find(|a| a.flag && a.name == name)
    };
    let mut unknown = Vec::new();
    let mut extra = Vec::new();
    let mut pairs = Vec::new();
    let needs_value = offline || spec.run == INFER || spec.run == START;
    let mut input = args.iter().peekable();
    while let Some(word) = input.next() {
        if let Some(name) = word.strip_prefix("--") {
            let (arg, inline) = match name.split_once('=') {
                Some((name, value)) => (
                    find(name).filter(|arg| strict_flag(spec, arg.name, offline)),
                    Some(value),
                ),
                None => (find(name), None),
            };
            let Some(arg) = arg else {
                unknown.push(word.as_str());
                continue;
            };
            if arg.kind == Kind::Bool {
                pairs.push((arg, None));
                continue;
            }
            let value = match inline {
                Some(value) => Some(value),
                None if needs_value && input.peek().is_some_and(|s| s.starts_with("--")) => None,
                None => input.next().map(String::as_str),
            };
            if (needs_value && value.is_none()) || (offline && value == Some("")) {
                return Err(LeafError::Usage(format!("--{} needs a value", arg.name)));
            }
            pairs.push((arg, value));
        } else if let Some(&arg) = positional.peek() {
            pairs.push((arg, Some(word.as_str())));
            if !arg.variadic {
                positional.next();
            }
        } else {
            extra.push(word.as_str());
        }
    }
    if offline && !(unknown.is_empty() && extra.is_empty()) {
        return Err(LeafError::Usage(
            "Invalid offline LOCAL arguments. Never pass secrets on the command line.".into(),
        ));
    }
    check_leftovers(spec, &unknown, &extra)?;
    collect_arguments(spec, result, pairs, offline)
}

fn check_leftovers(spec: &Spec, unknown: &[&str], extra: &[&str]) -> Result<(), LeafError> {
    if !unknown.is_empty() {
        let flags: Vec<_> = spec
            .args
            .iter()
            .filter(|a| a.flag)
            .map(|a| format!("--{}", a.name))
            .collect();
        let head = if unknown.len() == 1 {
            "Unknown flag"
        } else {
            "Unknown flag(s)"
        };
        let accepted = if flags.is_empty() {
            String::new()
        } else {
            format!("\n\nAccepted flags: {}", flags.join(", "))
        };
        return Err(LeafError::Usage(format!(
            "{head}: {}{accepted}\n\nAlso accepted: --help, -h.",
            unknown.join(", ")
        )));
    }
    if !extra.is_empty() {
        let head = if extra.len() == 1 {
            "Unexpected argument"
        } else {
            "Unexpected arguments"
        };
        return Err(LeafError::Usage(format!("{head}: {}", extra.join(" "))));
    }
    Ok(())
}

fn collect_arguments(
    spec: &Spec,
    mut result: Arguments,
    pairs: Vec<(&Arg, Option<&str>)>,
    offline: bool,
) -> Result<Arguments, LeafError> {
    for (arg, value) in pairs {
        if arg.kind == Kind::Int && value.is_none_or(|v| v.parse::<i64>().is_err()) {
            let prefix = if arg.flag { "--" } else { "" };
            return Err(LeafError::Value(format!(
                "{prefix}{} expects a whole number, got: {}",
                arg.name,
                value.unwrap_or("nothing")
            )));
        }
        if arg.variadic && !arg.flag {
            result.extend(arg.name, value.unwrap_or_default());
            continue;
        }
        if !arg.variadic && strict_flag(spec, arg.name, offline) && result.flag(arg.name) {
            return Err(LeafError::Usage(format!("Use --{} once", arg.name)));
        }
        result.give(arg.name, value.map(str::to_owned));
    }
    let missing: Vec<_> = spec
        .args
        .iter()
        .filter(|a| a.required && !result.flag(a.name))
        .map(|a| a.name.text())
        .collect();
    if !missing.is_empty() {
        return Err(LeafError::Usage(format!(
            "Missing required argument(s): {}",
            missing.join(", ")
        )));
    }
    Ok(result)
}

fn option_shape(word: &str) -> bool {
    let Some(flag) = word.strip_prefix('-') else {
        return false;
    };
    let bytes = flag.strip_prefix('-').unwrap_or(flag).as_bytes();
    bytes.first().is_some_and(u8::is_ascii_alphabetic)
        && bytes
            .iter()
            .all(|b| b.is_ascii_alphanumeric() || *b == b'-')
}

/// The options of `-p`, and if they take a value.
const ONE_SHOT: &[(Name, bool)] = &[
    (Name::Print, false),
    (Name::Json, false),
    (Name::Code, false),
    (Name::JsonSchema, true),
    (Name::Raw, false),
    (Name::Toggles, true),
    (Name::FullTraceStream, false),
    (Name::FullTraceJsonStream, false),
    (Name::Trajectory, true),
    (Name::Provider, true),
    (Name::Model, true),
    (Name::ReasoningEffort, true),
    (Name::Name, true),
    (Name::Db, true),
    (Name::SessionId, true),
    (Name::Persist, false),
    (Name::NoGlobal, false),
    (Name::NoProject, false),
    (Name::Vanilla, false),
    (Name::Extensions, true),
    (Name::Debug, false),
    (Name::Help, false),
];

/// An option of `-p` with its second spellings, and if it takes a value.
fn one_shot_option(word: &str) -> Option<(Name, bool)> {
    let name = match word {
        "-p" => Name::Print,
        "-v" | "--verbose" => Name::Debug,
        "--trace" => Name::FullTraceStream,
        "--full-trace-json-stream-raw" => Name::FullTraceJsonStream,
        _ => Name::read(word.strip_prefix("--")?)?,
    };
    ONE_SHOT.iter().copied().find(|(known, _)| *known == name)
}

fn one_shot(raw: Vec<String>) -> Command {
    const MODES: [Name; 4] = [
        Name::Code,
        Name::FullTraceJsonStream,
        Name::FullTraceStream,
        Name::Json,
    ];
    let mut words = raw.iter().map(String::as_str).peekable();
    let mut prompt = Vec::new();
    let mut errors = Vec::new();
    let mut args = Arguments::default();
    while let Some(word) = words.next() {
        if word == "--" {
            prompt.extend(words);
            break;
        }
        if help_flag(word) {
            prompt.clear();
            break;
        }
        let Some((name, takes_value)) = one_shot_option(word) else {
            if option_shape(word) {
                errors.push(format!("unknown flag {word}"));
            } else {
                prompt.push(word);
            }
            continue;
        };
        if !takes_value {
            if name == Name::Vanilla {
                args.give(Name::NoGlobal, None);
                args.give(Name::NoProject, None);
            } else {
                args.give(name, None);
            }
            continue;
        }
        let val = words.peek().copied().unwrap_or_default();
        let looks_like_flag = option_shape(val);
        let exclusion = name == Name::Extensions && !val.starts_with("--");
        if val.trim().is_empty() || val == "--" || (looks_like_flag && !exclusion) {
            let got = if looks_like_flag {
                format!(" (got {val})")
            } else {
                String::new()
            };
            errors.push(format!("{word} needs a value{got}"));
            continue;
        }
        args.give(name, words.next().map(str::to_owned));
        if name == Name::SessionId {
            args.give(Name::Persist, None);
        }
    }
    let modes: Vec<_> = MODES
        .iter()
        .filter(|name| args.flag(**name))
        .map(|name| format!("--{name}"))
        .collect();
    if modes.len() > 1 {
        errors.push(format!("name one output mode, not {}", modes.join(" and ")));
    }
    if args.flag(Name::Code) && args.flag(Name::JsonSchema) {
        errors.push("--json-schema does not work with --code; use --json".into());
    }
    if args.flag(Name::SessionId)
        && [Name::NoGlobal, Name::NoProject, Name::Extensions]
            .iter()
            .any(|name| args.flag(*name))
    {
        errors.push("--no-global, --no-project, --vanilla and --extensions apply only to a new session; do not use them with --session-id".into());
    }
    if !errors.is_empty() {
        let mut stderr = String::new();
        for e in &errors {
            stderr.push_str(&format!("vis-agent: {e}\n"));
        }
        stderr.push_str("  See the flag list:            vis-agent --help\n");
        if errors.iter().any(|e| e.starts_with("unknown flag")) {
            stderr.push_str("  Or make it the prompt text:   vis-agent -p -- <text>\n");
        }
        return Command::Display(Output {
            code: 2,
            stderr,
            ..Output::default()
        });
    }
    let prompt = prompt.join(" ");
    if prompt.trim().is_empty() {
        return Command::Display(Output::stdout(specs::RUN_HELP.join("\n") + "\n"));
    }
    args.give(Name::Prompt, Some(prompt));
    args.raw = raw;
    Command::Local(LocalCommand::OneShot, args)
}
