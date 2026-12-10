//! The sandbox rules of a runtime package are a small template, so each runtime keeps
//! its own text and the host only gives facts.
//!
//! `{{name}}` puts in a text fact. `{{#name}}...{{/name}}` keeps its text when a flag
//! fact is true, `{{^name}}...{{/name}}` when it is false. Tags do not remove line
//! breaks: put the line break inside the section. Facts: `shell` (the shell verb),
//! `shell_setting` (the label of its setting), `shell_on` and `windows`.

/// The host facts that a sandbox rules template can use.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Facts {
    /// Whether the session lets the model run shell commands.
    pub shell_on: bool,
}

enum Fact {
    Text(&'static str),
    Flag(bool),
    Unknown,
}

impl Facts {
    fn get(self, name: &str) -> Fact {
        match name {
            "shell" => Fact::Text(super::super::extensions::SHELL_VERB),
            "shell_setting" => Fact::Text(if cfg!(windows) {
                "PowerShell commands"
            } else {
                "Bash commands"
            }),
            "shell_on" => Fact::Flag(self.shell_on),
            "windows" => Fact::Flag(cfg!(windows)),
            _ => Fact::Unknown,
        }
    }
}

/// The rules text for these facts. A malformed tag stays as written, so prompt
/// inspection shows it.
pub(crate) fn render(template: &str, facts: Facts) -> String {
    let mut out = String::with_capacity(template.len());
    fill(template, facts, &mut out);
    out
}

fn fill(mut rest: &str, facts: Facts, out: &mut String) {
    while let Some((before, after)) = rest.split_once("{{") {
        out.push_str(before);
        let Some((raw, tail)) = after.split_once("}}") else {
            out.push_str("{{");
            rest = after;
            break;
        };
        let tag = raw.trim();
        let section = tag
            .strip_prefix('#')
            .map(|name| (name.trim(), true))
            .or_else(|| tag.strip_prefix('^').map(|name| (name.trim(), false)));
        rest = tail;
        let Some((name, wanted)) = section else {
            if let Fact::Text(text) = facts.get(tag) {
                out.push_str(text);
            } else {
                out.push_str("{{");
                out.push_str(raw);
                out.push_str("}}");
            }
            continue;
        };
        let close = format!("{{{{/{name}}}}}");
        if let (Some((inner, next)), Fact::Flag(flag)) =
            (tail.split_once(close.as_str()), facts.get(name))
        {
            if flag == wanted {
                fill(inner, facts, out);
            }
            rest = next;
        } else {
            out.push_str("{{");
            out.push_str(raw);
            out.push_str("}}");
        }
    }
    out.push_str(rest);
}

#[cfg(test)]
mod tests {
    use super::{Facts, render};

    const RULES: &str = "Runtime rules.\n{{#shell_on}}Prefer `{{shell}}`.\n{{/shell_on}}{{^shell_on}}Shell is off. Turn on '{{shell_setting}}'.\n{{/shell_on}}";

    #[test]
    fn a_template_keeps_the_section_for_the_shell_setting() {
        let (verb, setting, other) = if cfg!(windows) {
            ("powershell", "PowerShell commands", "bash")
        } else {
            ("bash", "Bash commands", "powershell")
        };
        let on = render(RULES, Facts { shell_on: true });
        assert_eq!(on, format!("Runtime rules.\nPrefer `{verb}`.\n"));
        let off = render(RULES, Facts { shell_on: false });
        assert_eq!(
            off,
            format!("Runtime rules.\nShell is off. Turn on '{setting}'.\n")
        );
        assert!(!on.contains(other) && !off.contains(other));
    }

    #[test]
    fn plain_text_and_malformed_tags_stay_as_written() {
        let facts = Facts { shell_on: true };
        assert_eq!(render("No tags {here}.", facts), "No tags {here}.");
        assert_eq!(
            render("{{nope}} {{#nope}}x{{/nope}}", facts),
            "{{nope}} {{#nope}}x{{/nope}}"
        );
        assert_eq!(render("{{#shell_on}}open", facts), "{{#shell_on}}open");
        assert_eq!(
            render("{{^windows}}{{#shell_on}}a{{/shell_on}}{{/windows}}", facts),
            if cfg!(windows) { "" } else { "a" }
        );
    }
}
