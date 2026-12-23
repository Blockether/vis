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

pub mod completion;
mod help;
mod specs;

use std::collections::BTreeMap;
use std::io::{self, Write};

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

/// Validated command options and the original residual arguments for passthrough.
#[derive(Default, PartialEq, Eq)]
pub struct Arguments {
    pub values: BTreeMap<&'static str, Option<String>>,
    pub raw: Vec<String>,
    pub repeated: BTreeMap<&'static str, Vec<String>>,
}

impl std::fmt::Debug for Arguments {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Arguments")
            .field("argument_count", &self.raw.len())
            .finish_non_exhaustive()
    }
}

impl Arguments {
    pub fn value(&self, name: &str) -> Option<&str> {
        self.values.get(name)?.as_deref()
    }

    pub fn repeated(&self, name: &str) -> &[String] {
        self.repeated.get(name).map_or(&[], Vec::as_slice)
    }

    pub fn flag(&self, name: &str) -> bool {
        self.value(name) == Some("true")
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GatewayCommand {
    Status,
    Stop,
    Pair,
    Desktop,
    Web,
    Domain(&'static [&'static str]),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LocalCommand {
    Start,
    OneShot,
    Domain(&'static [&'static str]),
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
    name: &'static str,
    doc: &'static str,
    kind: Kind,
    flag: bool,
    required: bool,
    variadic: bool,
}

struct Spec {
    path: &'static [&'static str],
    doc: &'static str,
    usage: Option<&'static str>,
    raw: bool,
    runnable: bool,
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
    let command = if let Some(id) = &globals.runtime
        && (id.len() > 40
            || !id.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
            || !id
                .bytes()
                .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-'))
    {
        Command::Display(Output::user_error(format!(
            "Invalid runtime ID: {id:?}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter."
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
        parse_command(&args, run)
    };
    // A misplaced flag may fail before the start command is recognized.
    let options = args.split(|a| a == "--").next().unwrap_or_default();
    let redact = if matches!(&command, Command::Display(_)) {
        &args[..]
    } else {
        options
    };
    if store_flag(redact)
        && !matches!(
            &command,
            Command::Local(LocalCommand::Start, _) | Command::Display(Output { code: 0, .. })
        )
    {
        return (globals, Command::Display(store_usage()));
    }
    (globals, command)
}

fn parse_command(args: &[String], run: Vec<String>) -> Command {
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
        return Command::Gateway(
            GatewayCommand::Desktop,
            Arguments {
                raw: raw.to_vec(),
                ..Arguments::default()
            },
        );
    }
    // Shell completion: hidden from the help, so that the help stays as in Vis.
    if let Some(word @ ("completion" | "__complete")) = word {
        return Command::Local(
            LocalCommand::Domain(if word == "completion" {
                &["completion"]
            } else {
                &["__complete"]
            }),
            Arguments {
                raw: args.get(1..).unwrap_or_default().to_vec(),
                ..Arguments::default()
            },
        );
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
    let spec = specs::SPECS
        .iter()
        .filter(|s| args.len() >= s.path.len() && args.iter().zip(s.path).all(|(a, b)| a == b))
        .max_by_key(|s| s.path.len());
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
    if !before_help.is_empty() && (!spec.runnable || (wants_help && parent)) {
        return invalid(
            spec,
            format!(
                "Unknown command: vis-agent {} {}",
                spec.path.join(" "),
                before_help.join(" ")
            ),
        );
    }
    if wants_help || !spec.runnable {
        return Command::Display(Output::stdout(help::command(spec)));
    }
    let parsed = match parse_leaf(spec, residual) {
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
    match spec.path {
        ["gateway", "start"] => Command::Local(LocalCommand::Start, parsed),
        ["gateway", "status"] => Command::Gateway(GatewayCommand::Status, parsed),
        ["gateway", "stop"] => Command::Gateway(GatewayCommand::Stop, parsed),
        ["gateway", "pair"] => Command::Gateway(GatewayCommand::Pair, parsed),
        ["web"] => Command::Gateway(GatewayCommand::Web, parsed),
        // A bare `automations` lists them, as in Vis.
        ["automations"] => {
            Command::Gateway(GatewayCommand::Domain(&["automations", "list"]), parsed)
        }
        ["mcp", "add-from-claude-desktop"] => {
            Command::Gateway(GatewayCommand::Domain(spec.path), parsed)
        }
        ["automations", _]
        | ["providers", "status" | "limits"]
        | [
            "mcp",
            "add" | "add-json" | "list" | "get" | "remove" | "test" | "enable" | "disable"
            | "start" | "kill" | "auth-start" | "auth-complete" | "auth-poll" | "auth-cancel"
            | "auth-logout" | "serve",
        ]
        | ["decisions", "models", "status"]
        | ["infer"]
        | ["speech", "models", "status" | "download"]
        | [
            "speech",
            "voices" | "import" | "forget" | "say" | "transcribe",
        ] => Command::Gateway(GatewayCommand::Domain(spec.path), parsed),
        _ => Command::Local(LocalCommand::Domain(spec.path), parsed),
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

fn strict_flag(path: &[&str], name: &str) -> bool {
    path == ["infer"] || (path == ["gateway", "start"] && matches!(name, "identity" | "key-store"))
}

fn parse_leaf(spec: &Spec, args: &[String]) -> Result<Arguments, LeafError> {
    let result = Arguments {
        raw: args.to_vec(),
        ..Arguments::default()
    };
    if spec.raw {
        return Ok(result);
    }
    let mut positional = spec.args.iter().filter(|a| !a.flag).peekable();
    let flags: Vec<_> = spec.args.iter().filter(|a| a.flag).collect();
    let mut unknown = Vec::new();
    let mut extra = Vec::new();
    let mut pairs = Vec::new();
    let infer = spec.path == ["infer"];
    let start = spec.path == ["gateway", "start"];
    let mut input = args.iter().peekable();
    while let Some(word) = input.next() {
        if let Some(name) = word.strip_prefix("--") {
            let (name, inline) = name
                .split_once('=')
                .filter(|(flag, _)| strict_flag(spec.path, flag))
                .map_or((name, None), |(n, v)| (n, Some(v)));
            if let Some(arg) = flags.iter().copied().find(|a| a.name == name) {
                let value = if arg.kind == Kind::Bool {
                    Some("true")
                } else {
                    inline.or_else(|| {
                        if (infer || start) && input.peek().is_some_and(|s| s.starts_with("--")) {
                            None
                        } else {
                            input.next().map(String::as_str)
                        }
                    })
                };
                if (infer || start) && value.is_none() {
                    return Err(LeafError::Usage(format!("--{name} needs a value")));
                }
                pairs.push((arg, value));
            } else {
                unknown.push(word.as_str());
            }
        } else if let Some(&arg) = positional.peek() {
            pairs.push((arg, Some(word.as_str())));
            if !arg.variadic {
                positional.next();
            }
        } else {
            extra.push(word.as_str());
        }
    }
    check_leftovers(&flags, &unknown, &extra)?;
    collect_arguments(spec, result, pairs)
}

fn check_leftovers(flags: &[&Arg], unknown: &[&str], extra: &[&str]) -> Result<(), LeafError> {
    if !unknown.is_empty() {
        let head = if unknown.len() == 1 {
            "Unknown flag"
        } else {
            "Unknown flag(s)"
        };
        let accepted = if flags.is_empty() {
            String::new()
        } else {
            format!(
                "\n\nAccepted flags: {}",
                flags
                    .iter()
                    .map(|a| format!("--{}", a.name))
                    .collect::<Vec<_>>()
                    .join(", ")
            )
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
        if arg.flag && arg.variadic {
            result
                .repeated
                .entry(arg.name)
                .or_default()
                .extend(value.map(str::to_owned));
        } else if arg.variadic
            && let Some(Some(s)) = result.values.get_mut(arg.name)
        {
            s.push(' ');
            s.push_str(value.unwrap_or_default());
        } else if result
            .values
            .insert(arg.name, value.map(str::to_owned))
            .is_some()
            && strict_flag(spec.path, arg.name)
        {
            return Err(LeafError::Usage(format!("Use --{} once", arg.name)));
        }
    }
    let missing: Vec<_> = spec
        .args
        .iter()
        .filter(|a| a.required && !result.values.contains_key(a.name))
        .map(|a| a.name)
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

fn one_shot(raw: Vec<String>) -> Command {
    const VALUE: &[&str] = &[
        "toggles",
        "provider",
        "model",
        "reasoning-effort",
        "name",
        "db",
        "session-id",
        "json-schema",
        "trajectory",
        "extensions",
        "tools",
    ];
    const MODES: &[&str] = &[
        "code",
        "full-trace-json-stream",
        "full-trace-stream",
        "json",
    ];
    let mut words = raw.iter().map(String::as_str).peekable();
    let mut prompt = Vec::new();
    let mut errors = Vec::new();
    let mut values = BTreeMap::new();
    while let Some(word) = words.next() {
        if word == "--" {
            prompt.extend(words);
            break;
        }
        if help_flag(word) {
            prompt.clear();
            break;
        }
        if let Some(&key) = VALUE.iter().find(|k| word.strip_prefix("--") == Some(**k)) {
            let val = words.peek().copied().unwrap_or_default();
            let looks_like_flag = option_shape(val);
            let exclusion = matches!(key, "extensions" | "tools") && !val.starts_with("--");
            if val.trim().is_empty() || val == "--" || (looks_like_flag && !exclusion) {
                let got = if looks_like_flag {
                    format!(" (got {val})")
                } else {
                    String::new()
                };
                errors.push(format!("{word} needs a value{got}"));
                continue;
            }
            values.insert(key, words.next().map(str::to_owned));
            if key == "session-id" {
                values.insert("persist", Some("true".into()));
            }
            continue;
        }
        if word == "--vanilla" {
            values.insert("no-global", Some("true".into()));
            values.insert("no-project", Some("true".into()));
            continue;
        }
        let key = match word {
            "-p" | "--print" => "print",
            "--json" => "json",
            "--code" => "code",
            "--raw" => "raw",
            "--trace" | "--full-trace-stream" => "full-trace-stream",
            "--full-trace-json-stream" | "--full-trace-json-stream-raw" => "full-trace-json-stream",
            "--debug" | "--verbose" | "-v" => "debug",
            "--persist" => "persist",
            "--no-global" => "no-global",
            "--no-project" => "no-project",
            _ => {
                if option_shape(word) {
                    errors.push(format!("unknown flag {word}"));
                } else {
                    prompt.push(word);
                }
                continue;
            }
        };
        values.insert(key, Some("true".into()));
    }
    let modes: Vec<_> = MODES
        .iter()
        .filter(|m| values.contains_key(**m))
        .map(|m| format!("--{m}"))
        .collect();
    if modes.len() > 1 {
        errors.push(format!("name one output mode, not {}", modes.join(" and ")));
    }
    if values.contains_key("code") && values.contains_key("json-schema") {
        errors.push("--json-schema does not work with --code; use --json".into());
    }
    if values.contains_key("session-id")
        && ["no-global", "no-project", "extensions"]
            .iter()
            .any(|key| values.contains_key(key))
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
    values.insert("prompt", Some(prompt));
    Command::Local(
        LocalCommand::OneShot,
        Arguments {
            raw,
            values,
            ..Arguments::default()
        },
    )
}
