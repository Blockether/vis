use std::collections::BTreeSet;
use std::fmt;

pub const VERBS: &[&str] = &[
    "format_code",
    "lint_code",
    "run_tests",
    "build",
    "repl_start",
    "repl_status",
    "repl_connect",
    "repl_eval",
    "repl_stop",
];

/// The public call signature supplied by the adapter that binds the tool.
/// `parameters` is the guest-facing argument list, with defaults but no types.
#[derive(Clone, Copy, Debug)]
pub struct ToolSignature<'a> {
    pub verb: &'a str,
    pub parameters: &'a str,
    pub returns: Option<&'a str>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum RoutingError {
    UnknownVerbs(Vec<String>),
    NoVerbs,
    MissingTool(String),
}

impl fmt::Display for RoutingError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnknownVerbs(verbs) => {
                write!(out, "unknown language verbs: {}", verbs.join(", "))
            }
            Self::NoVerbs => out.write_str("a language extension contributes at least one verb"),
            Self::MissingTool(name) => write!(out, "{name} has no method in the tool bindings"),
        }
    }
}

impl std::error::Error for RoutingError {}

/// Build the system prompt routing block. Pass `VERBS` for the full surface.
/// Pass adapter signatures to show actual call shapes instead of names alone.
pub fn routing(
    language: &str,
    alias: &str,
    verbs: &[&str],
    notes: &[&str],
    tools: Option<&[ToolSignature<'_>]>,
) -> Result<String, RoutingError> {
    let chosen = chosen(verbs)?;
    let mut lines = vec![format!(
        "{alias} surface active — {language} through its own toolchain:"
    )];
    let (toolchain, repl): (Vec<_>, Vec<_>) =
        chosen.into_iter().partition(|verb| work(verb).is_some());
    if let Some(tools) = tools {
        let signatures = toolchain
            .iter()
            .chain(&repl)
            .map(|verb| signature(alias, verb, tools));
        lines.extend(signatures.collect::<Result<Vec<_>, _>>()?);
    } else {
        for row in [&toolchain, &repl]
            .into_iter()
            .filter(|row| !row.is_empty())
        {
            let calls = row
                .iter()
                .map(|verb| format!("{alias}.{verb}"))
                .collect::<Vec<_>>();
            lines.push(format!("  {}", calls.join(" · ")));
        }
    }
    append_guidance(&mut lines, language, alias, &toolchain, !repl.is_empty());
    lines.extend(
        notes
            .iter()
            .map(|note| note.trim())
            .filter(|note| !note.is_empty())
            .map(str::to_owned),
    );
    Ok(lines.join("\n"))
}

fn chosen(verbs: &[&str]) -> Result<Vec<&'static str>, RoutingError> {
    let unknown: BTreeSet<_> = verbs
        .iter()
        .copied()
        .filter(|verb| !VERBS.contains(verb))
        .collect();
    if !unknown.is_empty() {
        return Err(RoutingError::UnknownVerbs(
            unknown.into_iter().map(str::to_owned).collect(),
        ));
    }
    if verbs.is_empty() {
        return Err(RoutingError::NoVerbs);
    }
    Ok(VERBS
        .iter()
        .copied()
        .filter(|verb| verbs.contains(verb))
        .collect())
}

fn signature(alias: &str, verb: &str, tools: &[ToolSignature<'_>]) -> Result<String, RoutingError> {
    let tool = tools
        .iter()
        .find(|tool| tool.verb == verb)
        .ok_or_else(|| RoutingError::MissingTool(format!("{alias}.{verb}")))?;
    let returns = tool.returns.map_or_else(String::new, |returns| {
        let returns = returns
            .trim_matches(['\'', '"'])
            .replace("typing.", "")
            .replace("collections.abc.", "");
        format!(" -> {returns}")
    });
    Ok(format!("  {alias}.{verb}({}){returns}", tool.parameters))
}

fn work(verb: &str) -> Option<&'static str> {
    match verb {
        "format_code" => Some("format"),
        "lint_code" => Some("lint"),
        "run_tests" => Some("test"),
        "build" => Some("build"),
        _ => None,
    }
}

fn append_guidance(
    lines: &mut Vec<String>,
    language: &str,
    alias: &str,
    toolchain: &[&str],
    has_repl: bool,
) {
    let tasks: Vec<_> = toolchain.iter().filter_map(|verb| work(verb)).collect();
    if let Some((&last, first)) = tasks.split_last() {
        let named = if first.is_empty() {
            last.to_owned()
        } else {
            format!("{} and {last}", first.join(", "))
        };
        lines.push(format!("Use these verbs, not a shell command, to {named} {language}, and read the typed result."));
    }
    if has_repl {
        lines.push(format!(
            "A REPL stays alive between calls, and nothing in the context shows it: \
            `{alias}.repl_status` tells you, `{alias}.repl_stop` ends it. \
            Evaluate there to check a change without a new startup."
        ));
    }
}

#[cfg(test)]
mod tests;
