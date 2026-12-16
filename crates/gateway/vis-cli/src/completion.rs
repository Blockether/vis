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

use crate::{Kind, Spec, specs};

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
    /// Flags that take a value, without `--`.
    pub values: &'static [&'static str],
    /// Flags without a value, without `--`.
    pub flags: &'static [&'static str],
    /// The value kind of the first positional argument (see [`kind_of`]).
    pub positional: Option<&'static str>,
}

/// Flags before the command word that every command accepts.
const GLOBAL_VALUES: &[&str] = &["gateway", "gateway-token", "runtime"];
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

/// The flags of `-p`. A `true` second field means that the flag takes a value.
const ONE_SHOT: &[(&str, bool)] = &[
    ("print", false),
    ("json", false),
    ("code", false),
    ("json-schema", true),
    ("raw", false),
    ("toggles", true),
    ("full-trace-stream", false),
    ("full-trace-json-stream", false),
    ("trajectory", true),
    ("provider", true),
    ("model", true),
    ("reasoning-effort", true),
    ("name", true),
    ("db", true),
    ("session-id", true),
    ("persist", false),
    ("no-global", false),
    ("no-project", false),
    ("vanilla", false),
    ("extensions", true),
    ("tools", true),
    ("debug", false),
    ("help", false),
];

/// The value kind of a flag or a positional argument, by its name and its command.
/// A kind is a static list, a path, or a dynamic source of the host
/// (`sessions`, `providers`, `runtimes`).
pub fn kind_of(path: &[&str], name: &str) -> Option<&'static str> {
    Some(match (path, name) {
        (_, "session-id") => "sessions",
        (_, "provider") => "providers",
        (_, "runtime" | "runtimes") | (["set", "runtime"], "id") => "runtimes",
        (_, "track") => "tracks",
        (_, "components") => "components",
        (_, "only") => "parts",
        (_, "channel") => "channels",
        (_, "scope") => "scopes",
        (_, "transport") => "transports",
        (_, "precision") => "precisions",
        (_, "install-dir" | "root" | "subdirectory") => "!dirs",
        (["infer"], "image" | "audio") => "!files",
        (
            _,
            "file" | "out" | "token-file" | "snapshot" | "html" | "socket" | "db" | "trajectory"
            | "json-schema",
        ) => "!files",
        _ => return None,
    })
}

/// The fixed values of a static kind. `None` for a dynamic kind.
pub fn static_values(kind: &str) -> Option<&'static [(&'static str, &'static str)]> {
    Some(match kind {
        "tracks" => &[
            ("release", "Newest complete stable release."),
            ("beta", "Newest published beta."),
            ("dev", "Newest main source, built here with Cargo."),
        ],
        "update" => &[
            ("latest", "Newest build of the recorded track."),
            ("release", "Newest complete stable release."),
            ("beta", "Newest published beta."),
            ("dev", "Newest main source, built here with Cargo."),
        ],
        "parts" => &[
            ("gateway", "Build only the gateway on the dev track."),
            ("tui", "Build only the terminal client on the dev track."),
        ],
        "components" => &[
            ("tui,web", "The default."),
            ("all", "tui, web and desktop."),
            ("none", "No optional part."),
            ("tui", "The terminal client."),
            ("web", "The web app."),
            ("desktop", "The desktop app."),
        ],
        "channels" => &[("all", ""), ("tui", ""), ("cli", "")],
        "scopes" => &[
            ("local", "Private .vis/config.yml of this directory."),
            ("project", "Shared .mcp.json."),
            ("user", "All your projects."),
            ("group", "A group, with --target-id."),
            ("session", "A session, with --target-id."),
        ],
        "transports" => &[("stdio", ""), ("http", ""), ("sse", "")],
        "precisions" => &[("int8", ""), ("fp32", "")],
        "completion-actions" => &[
            ("install", "Install completion for detected shells."),
            ("bash", ""),
            ("zsh", ""),
            ("fish", ""),
            ("powershell", ""),
        ],
        "shells" => &[("bash", ""), ("zsh", ""), ("fish", ""), ("powershell", "")],
        _ => return None,
    })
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
    pending: Option<String>,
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
            if takes_value(&state, flag) && iter.next().is_none() {
                state.pending = Some(flag.to_owned());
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

fn takes_value(state: &State<'_>, flag: &str) -> bool {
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

fn kind_values(kind: &str, values: &mut Values<'_>) -> Result<Vec<Candidate>, &'static str> {
    if kind == "!files" {
        return Err("!files");
    }
    if kind == "!dirs" {
        return Err("!dirs");
    }
    if let Some(list) = static_values(kind) {
        return Ok(list.iter().map(|(v, d)| Candidate::new(*v, *d)).collect());
    }
    Ok(values(kind)
        .into_iter()
        .map(|(v, d)| Candidate::new(v, d))
        .collect())
}

type Values<'v> = dyn FnMut(&str) -> Vec<(String, String)> + 'v;

/// The values of the flag that waits for its value.
fn pending_values(
    state: &State<'_>,
    flag: &str,
    values: &mut Values<'_>,
) -> Result<Vec<Candidate>, &'static str> {
    let kind = match &state.node {
        Node::Extra(_) | Node::OneShot => kind_of(&[], flag),
        Node::Engine(_) => kind_of(&state.path, flag),
    };
    kind.map_or_else(|| Ok(Vec::new()), |kind| kind_values(kind, values))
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
) -> Result<Vec<Candidate>, &'static str> {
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
    let Some(kind) = positional.and_then(|arg| kind_of(&state.path, arg.name)) else {
        return Ok(list);
    };
    match kind_values(kind, values) {
        Ok(more) => list.extend(more),
        Err(directive) if list.is_empty() => return Err(directive),
        Err(_) => {}
    }
    Ok(list)
}

/// The candidates for the word at the cursor. `Err` carries a path directive.
pub fn candidates(
    words: &[String],
    current: &str,
    extra: &[Extra],
    values: &mut Values<'_>,
) -> Result<Vec<Candidate>, &'static str> {
    let state = walk(words, extra);
    let mut out = if let Some(flag) = &state.pending {
        pending_values(&state, flag, values)?
    } else if current.starts_with('-') {
        flag_candidates(&state)
    } else {
        match &state.node {
            Node::Extra(e) if state.positionals == 0 => match e.positional {
                Some(kind) => kind_values(kind, values)?,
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
        Err(directive) => format!("{directive}\n"),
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

    fn values(kind: &str) -> Vec<(String, String)> {
        match kind {
            "sessions" => vec![("3a7b2c1d-0000".into(), "Fix tests".into())],
            "providers" => vec![("openai".into(), "OpenAI".into())],
            "runtimes" => vec![("demo".into(), "Demo runtime".into())],
            _ => Vec::new(),
        }
    }

    const INSTALL: Extra = Extra {
        name: "install",
        doc: "Install the vis-agent command.",
        values: &["track", "install-dir"],
        flags: &["keep-gateway"],
        positional: None,
    };
    const UPDATE: Extra = Extra {
        name: "update",
        doc: "Install a build.",
        values: &["only"],
        flags: &["list"],
        positional: Some("update"),
    };

    fn run(line: &str, current: &str) -> Vec<String> {
        candidates(&words(line), current, &[INSTALL, UPDATE], &mut values)
            .unwrap()
            .into_iter()
            .map(|c| c.value)
            .collect()
    }

    #[test]
    fn root_lists_commands_and_host_commands() {
        let root = run("", "");
        for name in [
            "sessions",
            "gateway",
            "providers",
            "desktop",
            "tui",
            "web",
            "install",
            "update",
            "help",
        ] {
            assert!(root.iter().any(|v| v == name), "{name}: {root:?}");
        }
        assert_eq!(run("", "sess"), ["sessions"]);
        assert!(run("", "--g").contains(&"--gateway".to_owned()));
    }

    #[test]
    fn subcommands_flags_and_dynamic_values() {
        for (line, current, expected) in [
            ("gateway", "", &["start", "status", "stop", "pair"][..]),
            ("gateway", "st", &["start", "status", "stop"][..]),
            ("sessions show", "", &["3a7b2c1d-0000"][..]),
            ("providers status", "op", &["openai"][..]),
            ("set runtime", "", &["demo"][..]),
            ("--runtime", "", &["demo"][..]),
            ("--gateway h:1 sessions", "sh", &["show"][..]),
            ("-p --session-id", "", &["3a7b2c1d-0000"][..]),
            ("install --track", "b", &["beta"][..]),
            ("update", "l", &["latest"][..]),
            ("update --only", "t", &["tui"][..]),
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
        assert_eq!(kind_of(&["infer"], "image"), Some("!files"));
        assert_eq!(kind_of(&["infer"], "audio"), Some("!files"));
        let mut v = values;
        assert_eq!(
            candidates(&words("gateway start --token-file"), "", &[], &mut v),
            Err("!files")
        );
        assert_eq!(
            candidates(&words("install --install-dir"), "", &[INSTALL], &mut v),
            Err("!dirs")
        );
        assert_eq!(
            complete(&words("sessions import ="), &[], &mut v),
            "!files\n"
        );
    }

    #[test]
    fn protocol_output_has_values_and_docs() {
        let mut v = values;
        let out = complete(&words("sessions show =3a"), &[], &mut v);
        assert_eq!(out, "3a7b2c1d-0000\tFix tests\n");
        assert_eq!(
            complete(&words("gateway =sta"), &[], &mut v)
                .lines()
                .count(),
            2
        );
    }

    #[test]
    fn scripts_name_the_program() {
        for name in Shell::NAMES {
            let shell = Shell::parse(name).unwrap();
            let text = script(shell, "vis-agent");
            assert!(text.contains("__complete"), "{name}");
            assert!(text.contains("vis-agent"), "{name}");
        }
        assert!(
            script(Shell::Bash, "vis-agent").contains("complete -F _vis_agent_complete vis-agent")
        );
        assert!(script(Shell::Zsh, "vis").starts_with("#compdef vis\n"));
        assert!(script(Shell::Fish, "vis").contains("complete -c vis -f"));
        assert!(script(Shell::PowerShell, "vis").contains("-CommandName 'vis'"));
        assert_eq!(Shell::parse("pwsh"), Some(Shell::PowerShell));
        assert_eq!(Shell::parse("tcsh"), None);
    }
}
