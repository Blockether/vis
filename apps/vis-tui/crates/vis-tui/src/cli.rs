//! Parse the public launch flags before touching the terminal or the network.

use std::env;
use vis_tui_wire::model::RUNTIME_ID_MAX;

pub const HELP: &str = include_str!("../../../golden/cli/help.txt");
const SCREEN_USAGE: &str = "vis-agent [--runtime ID] tui [--gateway HOST[:PORT]] [--gateway-token TOKEN] [--session-id ID | --resume | --continue] [--no-global] [--no-project] [--vanilla] [--extensions LIST] [--tools LIST] [--debug]";

pub fn version() -> &'static str {
    option_env!("VIS_TUI_RELEASE")
        .map(str::trim)
        .filter(|v| !v.is_empty())
        .unwrap_or("dev")
}

#[derive(PartialEq, Eq)]
pub enum Command {
    Help,
    Version,
    CheckAudio,
    Run(Box<Options>),
}

#[derive(Default, PartialEq, Eq)]
pub struct Options {
    pub gateway: Option<String>,
    pub token: Option<String>,
    pub session_id: Option<String>,
    pub resume: bool,
    pub continue_recent: bool,
    pub debug: bool,
    pub launch: Launch,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Launch {
    pub runtime_id: Option<String>,
    pub sources: Option<Vec<String>>,
    pub extensions: Option<Vec<String>>,
    pub tools: Option<Vec<String>>,
    pub open_tools: Option<Vec<String>>,
}

impl Launch {
    pub fn requires_fresh_session(&self) -> bool {
        self.runtime_id.is_some()
            || self.sources.is_some()
            || self.extensions.is_some()
            || self.tools.is_some()
    }
}

fn flag_value(
    args: &mut impl Iterator<Item = String>,
    flag: &str,
    usage: &str,
    prefix: &str,
) -> Result<String, String> {
    args.next()
        .filter(|v| !v.starts_with("--"))
        .ok_or_else(|| format!("{prefix}: {flag} requires a value\nUsage: {usage}"))
}

fn names(s: &str) -> Vec<String> {
    let list: Vec<_> = s
        .split(',')
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .map(str::to_owned)
        .collect();
    if list == ["none"] { Vec::new() } else { list }
}

pub fn parse(args: impl IntoIterator<Item = String>) -> Result<Command, String> {
    parse_with(args, |name| env::var(name).ok())
}

fn parse_with(
    args: impl IntoIterator<Item = String>,
    env: impl Fn(&str) -> Option<String>,
) -> Result<Command, String> {
    let mut args = args.into_iter();
    let mut options = Options::default();
    let (mut help, mut version, mut check_audio) = (false, false, false);
    let mut screen = Vec::new();
    let usage = HELP.lines().next().expect("front-door usage");
    while let Some(arg) = args.next() {
        if let Some(value) = arg.strip_prefix("--gateway=") {
            options.gateway = Some(value.into());
            continue;
        }
        if let Some(value) = arg.strip_prefix("--gateway-token=") {
            options.token = Some(value.into());
            continue;
        }
        match arg.as_str() {
            "--gateway" => {
                options.gateway = Some(flag_value(&mut args, &arg, usage, "vis-agent tui")?)
            }
            "--gateway-token" => {
                options.token = Some(flag_value(&mut args, &arg, usage, "vis-agent tui")?)
            }
            "--help" | "-h" | "help" => help = true,
            "--version" | "-V" | "version" => version = true,
            "--check-audio" => check_audio = true,
            _ => screen.push(arg),
        }
    }
    if help {
        return Ok(Command::Help);
    }
    if version {
        return Ok(Command::Version);
    }
    if check_audio {
        return Ok(Command::CheckAudio);
    }
    let (mut no_global, mut no_project) = (false, false);
    let (mut runtime, mut extensions, mut tools) = (None, None, None);
    let mut screen = screen.into_iter();
    while let Some(arg) = screen.next() {
        let mut value = || flag_value(&mut screen, &arg, SCREEN_USAGE, "vis-agent");
        match arg.as_str() {
            "--runtime" => runtime = Some(value()?),
            _ if arg.starts_with("--runtime=") => runtime = Some(arg[10..].into()),
            "--session-id" => options.session_id = Some(value()?),
            "--resume" | "-r" => options.resume = true,
            "--continue" | "-c" => options.continue_recent = true,
            "--no-global" => no_global = true,
            "--no-project" => no_project = true,
            "--vanilla" => {
                no_global = true;
                no_project = true;
            }
            "--extensions" => extensions = Some(value()?),
            "--tools" => tools = Some(value()?),
            "--debug" | "--verbose" | "-v" => options.debug = true,
            _ => {
                return Err(format!(
                    "vis-agent: unknown flag: {arg}\nUsage: {SCREEN_USAGE}"
                ));
            }
        }
    }
    let saved = options.session_id.is_some() || options.resume || options.continue_recent;
    if saved && (no_global || no_project || extensions.is_some()) {
        return Err(format!(
            "vis-agent: --no-global, --no-project, --vanilla and --extensions apply only to a new session. Do not use them with --session-id, --resume or --continue.\nUsage: {SCREEN_USAGE}"
        ));
    }
    let non_blank = |key| env(key).filter(|s| !s.trim().is_empty());
    let runtime_id = runtime.or_else(|| env("VIS_RUNTIME"));
    if let Some(id) = &runtime_id {
        let mut bytes = id.bytes();
        if id.len() > RUNTIME_ID_MAX
            || !bytes.next().is_some_and(|b| b.is_ascii_lowercase())
            || !bytes.all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
        {
            return Err(format!(
                "vis-agent: Invalid runtime ID: {}",
                serde_json::to_string(id).unwrap()
            ));
        }
    }
    let sources = if no_global || no_project {
        Some(
            [(!no_global, "global"), (!no_project, "project")]
                .into_iter()
                .filter(|(on, _)| *on)
                .map(|(_, source)| source.to_owned())
                .collect(),
        )
    } else {
        non_blank("VIS_SOURCES").as_deref().map(names)
    };
    options.launch = Launch {
        runtime_id,
        sources,
        extensions: extensions
            .or_else(|| non_blank("VIS_EXTENSIONS"))
            .as_deref()
            .map(names),
        open_tools: if saved {
            tools.as_deref().map(names)
        } else {
            None
        },
        tools: tools
            .or_else(|| non_blank("VIS_TOOLS"))
            .as_deref()
            .map(names),
    };
    Ok(Command::Run(Box::new(options)))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn gateway_forms_select_the_same_target() {
        let parse = |args: &[&str]| match parse_with(args.iter().map(|s| (*s).into()), |_| None)
            .unwrap_or_else(|_| panic!("expected launch options"))
        {
            Command::Run(opts) => opts,
            _ => panic!("expected launch options"),
        };
        let separate = parse(&["--gateway", "example.test", "--gateway-token", "test-token"]);
        let inline = parse(&["--gateway=example.test", "--gateway-token=test-token"]);
        assert!(separate == inline);
    }

    #[test]
    fn flags_precede_env_and_saved_tools_require_the_flag() {
        let env = |key: &str| match key {
            "VIS_TOOLS" => Some("env.tool".into()),
            "VIS_EXTENSIONS" => Some("gh, clj".into()),
            "VIS_SOURCES" => Some("project".into()),
            "VIS_RUNTIME" => Some("python".into()),
            _ => None,
        };
        let parse = |args: &[&str]| match parse_with(args.iter().map(|s| (*s).into()), env).unwrap()
        {
            Command::Run(opts) => opts,
            _ => panic!("expected launch options"),
        };
        let new = parse(&["--runtime", "babashka", "--vanilla", "--extensions", "none"]);
        assert_eq!(new.launch.runtime_id.as_deref(), Some("babashka"));
        assert_eq!(new.launch.sources, Some(vec![]));
        assert_eq!(new.launch.extensions, Some(vec![]));
        let saved = parse(&["-c", "--tools", " -py.stop, py.start ,, "]);
        assert!(saved.continue_recent);
        assert_eq!(
            saved.launch.open_tools,
            Some(vec!["-py.stop".into(), "py.start".into()])
        );
        assert_eq!(parse(&["--resume"]).launch.open_tools, None);
        assert_eq!(
            parse(&["--resume"]).launch.tools,
            Some(vec!["env.tool".into()])
        );
    }
}
