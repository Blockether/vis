//! Choose the top-level turn path. Hosts execute commands and expand templates.

use crate::{
    queue::{blank, trim_command_start},
    transcript::trim_nonblank,
};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Slash {
    #[default]
    Unhandled,
    /// A handled slash whose reported reason is unknown can select a template.
    Unknown,
    Handled,
    GoalRun,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Template<'a> {
    pub request: &'a str,
    pub project_root: Option<&'a str>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Facts<'a> {
    pub automation: bool,
    pub resume: bool,
    pub slash: Slash,
    pub template: Option<Template<'a>>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Path<'a> {
    Model {
        request: &'a str,
        project_root: Option<&'a str>,
    },
    Resume,
    Automation,
    Slash,
    Command {
        text: &'a str,
        background: bool,
    },
}

pub fn select<'a>(request: &'a str, facts: Facts<'a>) -> Option<Path<'a>> {
    if blank(request) {
        return None;
    }
    if facts.automation {
        return Some(Path::Automation);
    }
    if facts.resume {
        return Some(Path::Resume);
    }
    if let Some(text) = trim_command_start(request).strip_prefix('!') {
        let background = text.starts_with('&');
        if let Some(text) = trim_nonblank(text.strip_prefix('&').unwrap_or(text)) {
            return Some(Path::Command { text, background });
        }
    }
    if facts.slash == Slash::Unknown
        && let Some(template) = facts.template
    {
        return Some(Path::Model {
            request: template.request,
            project_root: template.project_root,
        });
    }
    if matches!(facts.slash, Slash::Handled | Slash::Unknown) {
        return Some(Path::Slash);
    }
    Some(Path::Model {
        request,
        project_root: None,
    })
}
