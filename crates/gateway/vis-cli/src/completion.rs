//! Shell completion. A small script for each shell sends the words of the
//! command line to `PROGRAM __complete`, and this module finds the candidates
//! from the command specifications. The parser and the completion read the
//! same tree, so they cannot disagree.
//!
//! Protocol: `PROGRAM __complete WORD... =CURRENT`. The words are the words
//! before the cursor, without the program. The last argument is the word at
//! the cursor after a `=` (so it is never empty: Windows PowerShell 5 drops
//! empty arguments). The output has one candidate on each line, as
//! `VALUE<TAB>DESCRIPTION` or `VALUE`. The single line `!files` or `!dirs` asks
//! the shell to complete paths.

use crate::{GatewayCommand, Kind, LocalCommand, Name, ONE_SHOT, Run, Spec, specs};

/// A shell that `completion` writes a script for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Shell {
    Bash,
    Zsh,
    Fish,
    PowerShell,
}

impl Shell {
    pub const NAMES: [&'static str; 4] = ["bash", "zsh", "fish", "powershell"];

    pub fn parse(name: &str) -> Option<Self> {
        match name {
            "bash" => Some(Self::Bash),
            "zsh" => Some(Self::Zsh),
            "fish" => Some(Self::Fish),
            "powershell" | "pwsh" => Some(Self::PowerShell),
            _ => None,
        }
    }
}

/// The help of `completion`.
pub fn usage(program: &str) -> String {
    format!(
        "Usage: {program} completion <bash|zsh|fish|powershell>\n\n\
         Write the shell completion script to standard output.\n\n\
         EXAMPLES\n  \
         $ source <({program} completion bash)\n  \
         $ {program} completion zsh > \"${{fpath[1]}}/_{program}\"\n  \
         $ {program} completion fish > ~/.config/fish/completions/{program}.fish\n  \
         $ {program} completion powershell | Out-String | Invoke-Expression\n"
    )
}

/// A command that the host adds to the engine tree, for example `install`.
#[derive(Clone, Copy, Debug)]
pub struct Extra {
    pub name: &'static str,
    pub doc: &'static str,
    /// Flags that take a value.
    pub values: &'static [Name],
    /// Flags without a value.
    pub flags: &'static [Name],
    /// The values of the first positional argument.
    pub positional: Option<Source>,
}

/// Flags before the command word that every command accepts.
const GLOBAL_VALUES: [Name; 3] = [Name::Gateway, Name::GatewayToken, Name::Runtime];
const GLOBAL_FLAGS: &[(&str, &str)] = &[
    ("--help", "Show help."),
    ("--version", "Show the version."),
    ("--debug", "Enable verbose debug logging."),
    (
        "--gateway",
        "Drive another machine's gateway (VIS_GATEWAY_URL).",
    ),
    ("--gateway-token", "Bearer token that gateway requires."),
    (
        "--runtime",
        "Select the runtime for new sessions in this start.",
    ),
    ("-p", "Run one-shot agent work; required for a prompt."),
];

/// Values that only the host knows.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HostValues {
    Sessions,
    Providers,
    Runtimes,
}

/// Paths that the shell completes itself.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Paths {
    Files,
    Dirs,
}

impl Paths {
    /// The line that asks the shell for the paths.
    const fn directive(self) -> &'static str {
        match self {
            Self::Files => "!files",
            Self::Dirs => "!dirs",
        }
    }
}

/// Where the values of a flag or of a positional argument come from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Source {
    Host(HostValues),
    Paths(Paths),
    Fixed(&'static [(&'static str, &'static str)]),
}

const TRACKS: Source = Source::Fixed(&[
    ("release", "Newest complete stable release."),
    ("beta", "Newest published beta."),
    ("dev", "Newest main source, built here with Cargo."),
]);

/// What `update` takes: a track, or the newest build.
pub const BUILDS: Source = Source::Fixed(&[
    ("latest", "Newest build of the recorded track."),
    ("release", "Newest complete stable release."),
    ("beta", "Newest published beta."),
    ("dev", "Newest main source, built here with Cargo."),
]);

/// What `completion` takes.
pub const COMPLETION_ACTIONS: Source = Source::Fixed(&[
    ("install", "Install completion for detected shells."),
    ("bash", ""),
    ("zsh", ""),
    ("fish", ""),
    ("powershell", ""),
]);

const COMPONENTS: Source = Source::Fixed(&[
    ("all", "web and desktop."),
    ("none", "No optional part."),
    ("web", "The web app (default)."),
    ("desktop", "The desktop app."),
]);

const SCOPES: Source = Source::Fixed(&[
    ("local", "Private .vis/config.yml of this directory."),
    ("project", "Shared .mcp.json."),
    ("user", "All your projects."),
    ("session", "A session, with --target-id."),
]);

const DIRS: Source = Source::Paths(Paths::Dirs);
const FILES: Source = Source::Paths(Paths::Files);

/// The options with the same values for each command.
const SOURCES: &[(Name, Source)] = &[
    (Name::SessionId, Source::Host(HostValues::Sessions)),
    (Name::Provider, Source::Host(HostValues::Providers)),
    (Name::Runtime, Source::Host(HostValues::Runtimes)),
    (Name::Runtimes, Source::Host(HostValues::Runtimes)),
    (Name::Track, TRACKS),
    (Name::Components, COMPONENTS),
    (
        Name::Channel,
        Source::Fixed(&[("all", ""), ("tui", ""), ("cli", "")]),
    ),
    (Name::Scope, SCOPES),
    (
        Name::Transport,
        Source::Fixed(&[("stdio", ""), ("http", ""), ("sse", "")]),
    ),
    (Name::InstallDir, DIRS),
    (Name::Root, DIRS),
    (Name::Subdirectory, DIRS),
    (Name::File, FILES),
    (Name::Out, FILES),
    (Name::TokenFile, FILES),
    (Name::Snapshot, FILES),
    (Name::Html, FILES),
    (Name::Socket, FILES),
    (Name::Db, FILES),
    (Name::Exchange, FILES),
    (Name::Trajectory, FILES),
    (Name::JsonSchema, FILES),
];

/// The values of `name` for the command `run`.
fn source(run: Option<Run>, name: Name) -> Option<Source> {
    if name == Name::Id && run == Some(Run::Local(LocalCommand::SetRuntime)) {
        return Some(Source::Host(HostValues::Runtimes));
    }
    if matches!(name, Name::Image | Name::Audio) && run == Some(Run::Gateway(GatewayCommand::Infer))
    {
        return Some(FILES);
    }
    let known = SOURCES.iter().find(|(known, _)| *known == name);
    known.map(|(_, source)| *source)
}

/// A completion candidate.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Candidate {
    pub value: String,
    pub doc: String,
}

impl Candidate {
    fn new(value: impl Into<String>, doc: impl Into<String>) -> Self {
        Self {
            value: value.into(),
            doc: doc.into(),
        }
    }
}

/// The node of the command tree at the cursor.
enum Node<'a> {
    Engine(Option<&'static Spec>),
    Extra(&'a Extra),
    OneShot,
}

fn first_line(doc: &str) -> String {
    doc.split(['\n', '.'])
        .next()
        .unwrap_or_default()
        .trim()
        .to_owned()
}

fn children(path: &[&str]) -> Vec<Candidate> {
    specs::SPECS
        .iter()
        .filter(|s| s.path.len() == path.len().saturating_add(1) && s.path.starts_with(path))
        .filter_map(|s| {
            let name = s.path.last()?;
            Some(Candidate::new(*name, first_line(s.doc)))
        })
        .collect()
}

/// Flags of a spec: (`--name`, takes a value, doc).
fn spec_flags(spec: &Spec) -> Vec<(String, bool, String)> {
    spec.args
        .iter()
        .filter(|a| a.flag)
        .map(|a| {
            (
                format!("--{}", a.name),
                a.kind != Kind::Bool,
                first_line(a.doc),
            )
        })
        .collect()
}

/// What the words before the cursor mean.
struct State<'a> {
    node: Node<'a>,
    path: Vec<&'static str>,
    positionals: usize,
    /// The flag before the cursor that waits for its value.
    pending: Option<Name>,
}

fn walk<'a>(words: &[String], extra: &'a [Extra]) -> State<'a> {
    let mut state = State {
        node: Node::Engine(None),
        path: Vec::new(),
        positionals: 0,
        pending: None,
    };
    let mut iter = words.iter().peekable();
    while let Some(word) = iter.next() {
        let word = word.as_str();
        if word == "--" {
            state.positionals = state.positionals.saturating_add(iter.len());
            return State {
                pending: None,
                ..state
            };
        }
        if let Some(flag) = word.strip_prefix("--").or_else(|| word.strip_prefix('-')) {
            if word.contains('=') {
                continue;
            }
            if state.path.is_empty()
                && matches!(state.node, Node::Engine(None))
                && matches!(word, "-p" | "--print")
            {
                state.node = Node::OneShot;
                continue;
            }
            if let Some(name) = Name::read(flag).filter(|name| takes_value(&state, *name))
                && iter.next().is_none()
            {
                state.pending = Some(name);
            }
            continue;
        }
        if matches!(state.node, Node::Engine(_)) && state.positionals == 0 {
            if state.path.is_empty()
                && let Some(e) = extra.iter().find(|e| e.name == word)
            {
                state.node = Node::Extra(e);
                continue;
            }
            if let Some(spec) = child(&state.path, word) {
                state.path = spec.path.to_vec();
                state.node = Node::Engine(Some(spec));
                continue;
            }
        }
        state.positionals = state.positionals.saturating_add(1);
    }
    state
}

/// The spec of the subcommand `word` under `path`.
fn child(path: &[&str], word: &str) -> Option<&'static Spec> {
    specs::SPECS.iter().find(|s| {
        s.path.len() == path.len().saturating_add(1)
            && s.path.starts_with(path)
            && s.path.last() == Some(&word)
    })
}

fn takes_value(state: &State<'_>, flag: Name) -> bool {
    let at_root = state.path.is_empty();
    match &state.node {
        Node::OneShot => ONE_SHOT.iter().any(|(n, v)| *v && *n == flag),
        Node::Extra(e) => e.values.contains(&flag),
        Node::Engine(spec) => {
            (at_root && GLOBAL_VALUES.contains(&flag))
                || spec.is_some_and(|s| {
                    s.args
                        .iter()
                        .any(|a| a.flag && a.name == flag && a.kind != Kind::Bool)
                })
        }
    }
}

fn source_values(source: Source, values: &mut Values<'_>) -> Result<Vec<Candidate>, Paths> {
    match source {
        Source::Paths(paths) => Err(paths),
        Source::Fixed(list) => Ok(list.iter().map(|(v, d)| Candidate::new(*v, *d)).collect()),
        Source::Host(kind) => Ok(values(kind)
            .into_iter()
            .map(|(v, d)| Candidate::new(v, d))
            .collect()),
    }
}

type Values<'v> = dyn FnMut(HostValues) -> Vec<(String, String)> + 'v;

/// The values of the flag that waits for its value.
fn pending_values(
    state: &State<'_>,
    flag: Name,
    values: &mut Values<'_>,
) -> Result<Vec<Candidate>, Paths> {
    let run = match &state.node {
        Node::Extra(_) | Node::OneShot => None,
        Node::Engine(spec) => spec.and_then(|spec| spec.run),
    };
    source(run, flag).map_or_else(|| Ok(Vec::new()), |source| source_values(source, values))
}

/// The flags of the node at the cursor.
fn flag_candidates(state: &State<'_>) -> Vec<Candidate> {
    let mut flags: Vec<Candidate> = match &state.node {
        Node::OneShot => ONE_SHOT
            .iter()
            .map(|(n, _)| Candidate::new(format!("--{n}"), ""))
            .collect(),
        Node::Extra(e) => e
            .values
            .iter()
            .chain(e.flags)
            .map(|n| Candidate::new(format!("--{n}"), ""))
            .chain([Candidate::new("--help", "Show help.")])
            .collect(),
        Node::Engine(spec) => {
            let mut list: Vec<Candidate> = spec
                .map(spec_flags)
                .unwrap_or_default()
                .into_iter()
                .map(|(n, _, d)| Candidate::new(n, d))
                .collect();
            if state.path.is_empty() {
                list.extend(GLOBAL_FLAGS.iter().map(|(n, d)| Candidate::new(*n, *d)));
            } else {
                list.push(Candidate::new("--help", "Show help."));
            }
            list
        }
    };
    flags.dedup_by(|a, b| a.value == b.value);
    flags
}

/// Subcommands and positional values of an engine command.
fn engine_words(
    state: &State<'_>,
    spec: Option<&'static Spec>,
    extra: &[Extra],
    values: &mut Values<'_>,
) -> Result<Vec<Candidate>, Paths> {
    let mut list = Vec::new();
    if state.positionals == 0 {
        list.extend(children(&state.path));
        if state.path.is_empty() {
            list.extend(
                specs::APPS
                    .iter()
                    .map(|&(name, doc)| Candidate::new(name, doc)),
            );
            list.extend(
                extra
                    .iter()
                    .map(|e| Candidate::new(e.name, first_line(e.doc))),
            );
            list.push(Candidate::new("help", "Show help."));
            list.push(Candidate::new("version", "Show the version."));
        }
    }
    let positional = spec.and_then(|s| {
        s.args
            .iter()
            .filter(|a| !a.flag)
            .nth(state.positionals)
            .or_else(|| s.args.iter().rfind(|a| !a.flag && a.variadic))
    });
    let run = spec.and_then(|spec| spec.run);
    let Some(source) = positional.and_then(|arg| source(run, arg.name)) else {
        return Ok(list);
    };
    match source_values(source, values) {
        Ok(more) => list.extend(more),
        Err(paths) if list.is_empty() => return Err(paths),
        Err(_) => {}
    }
    Ok(list)
}

/// The candidates for the word at the cursor. `Err`: the shell completes paths.
pub fn candidates(
    words: &[String],
    current: &str,
    extra: &[Extra],
    values: &mut Values<'_>,
) -> Result<Vec<Candidate>, Paths> {
    let state = walk(words, extra);
    let mut out = if let Some(flag) = state.pending {
        pending_values(&state, flag, values)?
    } else if current.starts_with('-') {
        flag_candidates(&state)
    } else {
        match &state.node {
            Node::Extra(e) if state.positionals == 0 => match e.positional {
                Some(source) => source_values(source, values)?,
                None => Vec::new(),
            },
            Node::Extra(_) | Node::OneShot => Vec::new(),
            Node::Engine(spec) => engine_words(&state, *spec, extra, values)?,
        }
    };
    out.retain(|c| c.value.starts_with(current));
    Ok(out)
}

/// The output of `__complete` for its arguments. See the module text.
pub fn complete(args: &[String], extra: &[Extra], values: &mut Values<'_>) -> String {
    let (current, words) = match args.split_last() {
        Some((last, words)) if last.starts_with('=') => (last.get(1..).unwrap_or_default(), words),
        Some((last, words)) => (last.as_str(), words),
        None => ("", args),
    };
    match candidates(words, current, extra, values) {
        Err(paths) => format!("{}\n", paths.directive()),
        Ok(list) => {
            let mut out = String::new();
            for c in list {
                out.push_str(&c.value);
                if !c.doc.is_empty() {
                    out.push('\t');
                    out.push_str(&c.doc.replace(['\t', '\n'], " "));
                }
                out.push('\n');
            }
            out
        }
    }
}

/// A name that can be part of a shell function name.
fn ident(program: &str) -> String {
    program
        .chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
        .collect()
}

/// The completion script of `shell` for the command `program`.
pub fn script(shell: Shell, program: &str) -> String {
    let template = match shell {
        Shell::Bash => BASH,
        Shell::Zsh => ZSH,
        Shell::Fish => FISH,
        Shell::PowerShell => POWERSHELL,
    };
    template
        .replace("@PROGRAM@", program)
        .replace("@ID@", &ident(program))
}

const BASH: &str = r#"# bash completion for @PROGRAM@
_@ID@_complete() {
    local cur="${COMP_WORDS[COMP_CWORD]}" out line
    local IFS=$'\n'
    out=$("$1" __complete "${COMP_WORDS[@]:1:COMP_CWORD-1}" "=$cur" 2>/dev/null) || return 0
    COMPREPLY=()
    case "$out" in
        '!files') COMPREPLY=($(compgen -f -- "$cur")); compopt -o filenames 2>/dev/null; return 0 ;;
        '!dirs') COMPREPLY=($(compgen -d -- "$cur")); compopt -o filenames 2>/dev/null; return 0 ;;
    esac
    for line in $out; do
        COMPREPLY+=("${line%%$'\t'*}")
    done
}
complete -F _@ID@_complete @PROGRAM@
"#;

const ZSH: &str = r#"#compdef @PROGRAM@
# zsh completion for @PROGRAM@
_@ID@() {
    local out line
    local -a candidates
    out=$("${words[1]}" __complete "${(@)words[2,CURRENT-1]}" "=${words[CURRENT]}" 2>/dev/null) || return 1
    case "$out" in
        '!files') _files; return ;;
        '!dirs') _files -/; return ;;
    esac
    for line in "${(@f)out}"; do
        [[ -n "$line" ]] || continue
        if [[ "$line" == *$'\t'* ]]; then
            candidates+=("${${line%%$'\t'*}//:/\\:}:${line#*$'\t'}")
        else
            candidates+=("${line//:/\\:}")
        fi
    done
    (( ${#candidates} )) && _describe -t values '@PROGRAM@' candidates
}
if [ "$funcstack[1]" = "_@PROGRAM@" ]; then
    _@ID@ "$@"
else
    compdef _@ID@ @PROGRAM@
fi
"#;

const FISH: &str = r#"# fish completion for @PROGRAM@
function __@ID@_complete
    set -l words (commandline -opc)
    set -l cur (commandline -ct)
    set -l program $words[1]
    set -e words[1]
    set -l out (command $program __complete $words "=$cur" 2>/dev/null)
    switch "$out[1]"
        case '!files'
            __fish_complete_path "$cur"
        case '!dirs'
            __fish_complete_directories "$cur"
        case '*'
            printf '%s\n' $out
    end
end
complete -c @PROGRAM@ -f -a '(__@ID@_complete)'
"#;

const POWERSHELL: &str = r#"# PowerShell completion for @PROGRAM@
Register-ArgumentCompleter -Native -CommandName '@PROGRAM@' -ScriptBlock {
    param($wordToComplete, $commandAst, $cursorPosition)
    $words = @()
    foreach ($element in $commandAst.CommandElements) {
        if ($element.Extent.StartOffset -ge $cursorPosition) { break }
        $words += $element.Extent.Text
    }
    $program = $words[0]
    $rest = @($words | Select-Object -Skip 1)
    if ($wordToComplete -ne '' -and $rest.Count -gt 0) {
        $rest = @($rest | Select-Object -First ($rest.Count - 1))
    }
    $out = @(& $program __complete @rest "=$wordToComplete" 2>$null)
    if ($out.Count -eq 1 -and ($out[0] -eq '!files' -or $out[0] -eq '!dirs')) { return }
    foreach ($line in $out) {
        if (-not $line) { continue }
        $parts = $line -split "`t", 2
        $tip = if ($parts.Count -gt 1 -and $parts[1]) { $parts[1] } else { $parts[0] }
        [System.Management.Automation.CompletionResult]::new($parts[0], $parts[0], 'ParameterValue', $tip)
    }
}
"#;

#[cfg(test)]
mod tests {
    use super::*;

    fn words(text: &str) -> Vec<String> {
        text.split_whitespace().map(str::to_owned).collect()
    }

    fn values(kind: HostValues) -> Vec<(String, String)> {
        match kind {
            HostValues::Sessions => vec![("3a7b2c1d-0000".into(), "Fix tests".into())],
            HostValues::Providers => vec![("openai".into(), "OpenAI".into())],
            HostValues::Runtimes => vec![("demo".into(), "Demo runtime".into())],
        }
    }

    const INSTALL: Extra = Extra {
        name: "install",
        doc: "Install the vis-agent command.",
        values: &[Name::Track, Name::InstallDir],
        flags: &[Name::KeepGateway],
        positional: None,
    };
    const UPDATE: Extra = Extra {
        name: "update",
        doc: "Install a build.",
        values: &[Name::Components],
        flags: &[Name::List],
        positional: Some(BUILDS),
    };

    fn run(line: &str, current: &str) -> Vec<String> {
        candidates(&words(line), current, &[INSTALL, UPDATE], &mut values)
            .unwrap()
            .into_iter()
            .map(|c| c.value)
            .collect()
    }

    #[test]
    fn complete_named_remote_forget() {
        assert_eq!(run("--gateway office gateway", "for"), ["forget"]);
    }

    #[test]
    fn subcommands_flags_and_dynamic_values() {
        for (line, current, expected) in [
            (
                "gateway",
                "",
                &[
                    "start", "status", "stop", "activate", "recover", "login", "logout", "forget",
                    "pair",
                ][..],
            ),
            ("gateway", "st", &["start", "status", "stop"][..]),
            ("sessions show", "", &["3a7b2c1d-0000"][..]),
            ("providers status", "op", &["openai"][..]),
            ("set runtime", "", &["demo"][..]),
            ("--runtime", "", &["demo"][..]),
            ("--gateway h:1 sessions", "sh", &["show"][..]),
            ("-p --session-id", "", &["3a7b2c1d-0000"][..]),
            ("install --track", "b", &["beta"][..]),
            ("update", "l", &["latest"][..]),
        ] {
            assert_eq!(run(line, current), expected, "{line} {current}");
        }
        for (line, current, flag) in [
            ("gateway start", "--", "--port"),
            ("-p", "--js", "--json-schema"),
            ("install", "--", "--keep-gateway"),
        ] {
            assert!(
                run(line, current).contains(&flag.to_owned()),
                "{line} {current}"
            );
        }
    }

    #[test]
    fn paths_use_a_directive() {
        let mut v = values;
        for flag in ["infer --image", "infer --audio", "gateway pair --exchange"] {
            assert_eq!(
                candidates(&words(flag), "", &[], &mut v),
                Err(Paths::Files),
                "{flag}"
            );
        }
        assert_eq!(
            candidates(&words("gateway start --token-file"), "", &[], &mut v),
            Err(Paths::Files)
        );
        assert_eq!(
            candidates(&words("install --install-dir"), "", &[INSTALL], &mut v),
            Err(Paths::Dirs)
        );
        assert_eq!(
            complete(&words("sessions import ="), &[], &mut v),
            "!files\n"
        );
    }
}
