//! The services that a session calls: one declaration for a runtime, one typed call and one
//! typed answer for the host. A model writes `grep(…)`; the runtime calls `session.grep`.

use super::{Object, ToolBinding};
use serde::Deserialize;
use serde_json::Value;
use vis_contract::runtime::{ToolParameter, ToolParameterKind};

mod answer;
mod arguments;
pub mod attachments;
pub mod discovery;
mod error;
pub mod files;
mod search;
pub mod shell;

pub use answer::{Answer, Displayed, Printed};
pub use arguments::{Arguments, Extent};
pub use error::Error;
pub use search::{GREP_DOC, Grep};

use attachments::{Attach, Target};
use discovery::{Apropos, Doc};
use files::{Edit, Ls, Show};
use shell::{Ask, ShellHandle, ShellOperation, ShellWait};

pub const SESSION_ASK_FORM: &str = "session.ask_form";

/// A service that the native host of a session answers.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Service {
    Ls,
    Show,
    Edit,
    Grep,
    Doc,
    Apropos,
    Attach,
    Visualize,
    ListAttachments,
    GetAttachment,
    ReadAttachment,
    ShowAttachment,
    Shell,
    ShellOperation,
    ShellWait,
}

/// The calls that wait for each other.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Lane {
    /// Nothing waits for a call that only reads.
    Free,
    Writes,
    Shells,
}

/// An argument that a call must give.
const fn needs(name: &'static str) -> Parameter {
    Parameter {
        name,
        kind: ToolParameterKind::PositionalOrKeyword,
        required: true,
    }
}

/// An argument that a call can leave out.
const fn may(name: &'static str) -> Parameter {
    Parameter {
        required: false,
        ..needs(name)
    }
}

/// The arguments with names of their own.
const fn others(name: &'static str) -> Parameter {
    Parameter {
        kind: ToolParameterKind::VarKeyword,
        ..may(name)
    }
}

struct Parameter {
    name: &'static str,
    kind: ToolParameterKind,
    required: bool,
}

/// What a runtime reads about a service. The order of the arguments is their place in a call.
struct Declaration {
    service: Service,
    name: &'static str,
    parameters: &'static [Parameter],
    summary: &'static str,
}

const DECLARATIONS: [Declaration; 15] = [
    Declaration {
        service: Service::Ls,
        name: "session.ls",
        parameters: &[may("paths"), may("options")],
        summary: "List files and folders at the given path.",
    },
    Declaration {
        service: Service::Show,
        name: "session.show",
        parameters: &[needs("path"), may("start"), may("end"), may("limit")],
        summary: "Read numbered lines from path. Optional start and end are 1-based and inclusive; limit defaults to 250.",
    },
    Declaration {
        service: Service::Edit,
        name: "session.edit",
        parameters: &[needs("path"), needs("old"), may("new"), may("verbose")],
        summary: "Edit an existing file. Pass path, old, new or path and a list of (old, new) pairs. Returns a diffstat and @@ hunk ranges. Set verbose to true for a full unified diff with three context lines. Each old text must be nonempty and match exactly once.",
    },
    Declaration {
        service: Service::Doc,
        name: "session.doc",
        parameters: &[needs("facts"), needs("target"), may("live")],
        summary: "Read a tool, guide or skill by name.",
    },
    Declaration {
        service: Service::Apropos,
        name: "session.apropos",
        parameters: &[needs("facts"), needs("pattern")],
        summary: "Search tools, guides and skills by regex.",
    },
    Declaration {
        service: Service::Attach,
        name: "session.attach",
        parameters: &[needs("source"), may("options")],
        summary: "Attach a file, bytes or a figure to the reply.",
    },
    Declaration {
        service: Service::Visualize,
        name: "session.visualize",
        parameters: &[needs("html"), may("name")],
        summary: include_str!("visualize.md"),
    },
    Declaration {
        service: Service::ListAttachments,
        name: "session.list_attachments",
        parameters: &[may("filename")],
        summary: "List the attachments of this session.",
    },
    Declaration {
        service: Service::GetAttachment,
        name: "session.get_attachment",
        parameters: &[needs("target"), may("version")],
        summary: "Read the metadata of one attachment.",
    },
    Declaration {
        service: Service::ReadAttachment,
        name: "session.read_attachment",
        parameters: &[needs("target"), may("version")],
        summary: "Read the bytes of one attachment.",
    },
    Declaration {
        service: Service::ShowAttachment,
        name: "session.show_attachment",
        parameters: &[needs("target"), may("version")],
        summary: "Read the id, name, media type and size of one attachment.",
    },
    Declaration {
        service: Service::Grep,
        name: "session.grep",
        parameters: &[may("query"), others("spec")],
        summary: GREP_DOC,
    },
    Declaration {
        service: Service::Shell,
        name: "session.shell",
        parameters: &[needs("options")],
        summary: "Start a confined shell process or attach to a live alias.",
    },
    Declaration {
        service: Service::ShellOperation,
        name: "session.shell_operation",
        parameters: &[may("handle"), needs("operation"), needs("options")],
        summary: "List, get, remove, read, cancel or send to a shell task. Only a started task takes a handle.",
    },
    Declaration {
        service: Service::ShellWait,
        name: "session.shell_wait",
        parameters: &[needs("handles"), needs("timeout"), may("steerable")],
        summary: "Wait for the first shell to exit. Do not stop pending shells.",
    },
];

impl Declaration {
    fn binding(&self) -> ToolBinding {
        let parameter = |parameter: &Parameter| ToolParameter {
            name: parameter.name.into(),
            kind: parameter.kind,
            required: parameter.required,
        };
        ToolBinding {
            tool: self.name.into(),
            parameters: self.parameters.iter().map(parameter).collect(),
            summary: self.summary.into(),
        }
    }
}

impl Service {
    /// The service with this name in a frame.
    pub fn named(name: &str) -> Option<Self> {
        let named = |row: &&Declaration| row.name == name;
        DECLARATIONS.iter().find(named).map(|row| row.service)
    }

    /// The name that a model writes. A policy and a message use it.
    pub const fn verb(self) -> &'static str {
        match self {
            Self::Ls => "ls",
            Self::Show => "show",
            Self::Edit => "edit",
            Self::Grep => "grep",
            Self::Doc => "doc",
            Self::Apropos => "apropos",
            Self::Attach => "attach",
            Self::Visualize => "visualize",
            Self::ListAttachments => "list_attachments",
            Self::GetAttachment => "get_attachment",
            Self::ReadAttachment => "read_attachment",
            Self::ShowAttachment => "show_attachment",
            Self::Shell | Self::ShellOperation | Self::ShellWait => "bash",
        }
    }

    pub const fn lane(self) -> Lane {
        match self {
            Self::Ls | Self::Show | Self::Grep | Self::Doc | Self::Apropos => Lane::Free,
            Self::Edit
            | Self::Attach
            | Self::Visualize
            | Self::ListAttachments
            | Self::GetAttachment
            | Self::ReadAttachment
            | Self::ShowAttachment => Lane::Writes,
            Self::Shell | Self::ShellOperation | Self::ShellWait => Lane::Shells,
        }
    }
}

/// The declarations of the services. The shell ones need a shell.
pub fn bindings(has_shell: bool) -> impl Iterator<Item = ToolBinding> {
    DECLARATIONS
        .iter()
        .filter(move |row| has_shell || row.service.lane() != Lane::Shells)
        .map(Declaration::binding)
}

/// One checked call of a service.
#[derive(Clone, Debug)]
pub enum SessionCall {
    Ls(Ls),
    Show(Show),
    Edit(Edit),
    Grep(Grep),
    Doc(Doc),
    Apropos(Apropos),
    /// Also the page of `visualize`.
    Attach(Attach),
    /// The files with this name, or all of them.
    ListAttachments(Option<String>),
    GetAttachment(Target),
    ReadAttachment(Target),
    ShowAttachment(Target),
    Shell(Ask),
    ShellOperation(ShellOperation),
    /// Look which of the shells ended.
    ShellWait(Vec<ShellHandle>),
}

/// A call that its reader refuses.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Refused {
    pub service: Service,
    /// The file or the words that the call names, to show the call that failed.
    pub subject: Option<String>,
    pub error: Error,
}

impl Refused {
    pub const fn of(service: Service, error: Error) -> Self {
        Self {
            service,
            subject: None,
            error,
        }
    }

    fn about(mut self, subject: Option<String>) -> Self {
        self.subject = subject;
        self
    }
}

impl SessionCall {
    pub const fn service(&self) -> Service {
        match self {
            Self::Ls(_) => Service::Ls,
            Self::Show(_) => Service::Show,
            Self::Edit(_) => Service::Edit,
            Self::Grep(_) => Service::Grep,
            Self::Doc(_) => Service::Doc,
            Self::Apropos(_) => Service::Apropos,
            Self::Attach(_) => Service::Attach,
            Self::ListAttachments(_) => Service::ListAttachments,
            Self::GetAttachment(_) => Service::GetAttachment,
            Self::ReadAttachment(_) => Service::ReadAttachment,
            Self::ShowAttachment(_) => Service::ShowAttachment,
            Self::Shell(_) => Service::Shell,
            Self::ShellOperation(_) => Service::ShellOperation,
            Self::ShellWait(_) => Service::ShellWait,
        }
    }

    /// The call with these arguments, each under its name.
    ///
    /// # Errors
    /// An argument is not what the service takes.
    pub fn read(service: Service, arguments: Object) -> Result<Self, Refused> {
        let call = match service {
            Service::Show => return Show::read(arguments).map(Self::Show),
            Service::Edit => return Edit::read(arguments).map(Self::Edit),
            Service::Grep => return Grep::read(arguments).map(Self::Grep),
            Service::Doc => return Ok(Self::Doc(Doc::read(arguments))),
            Service::Apropos => return Ok(Self::Apropos(Apropos::read(arguments))),
            Service::ListAttachments => {
                return Ok(Self::ListAttachments(attachments::filename(arguments)));
            }
            Service::Ls => Ls::read(arguments).map(Self::Ls),
            Service::Attach => Attach::read(arguments).map(Self::Attach),
            Service::Visualize => Attach::page(arguments).map(Self::Attach),
            Service::GetAttachment => Target::read(service, arguments).map(Self::GetAttachment),
            Service::ReadAttachment => Target::read(service, arguments).map(Self::ReadAttachment),
            Service::ShowAttachment => Target::read(service, arguments).map(Self::ShowAttachment),
            Service::Shell => Ask::read(arguments).map(Self::Shell),
            Service::ShellOperation => ShellOperation::read(arguments).map(Self::ShellOperation),
            Service::ShellWait => {
                ShellWait::read(arguments).map(|wait| Self::ShellWait(wait.handles))
            }
        };
        call.map_err(|error| Refused::of(service, error))
    }
}

/// The declaration of a tool whose arguments go by place or by name.
pub fn binding(tool: &str, required: &[&str], optional: &[&str], summary: &str) -> ToolBinding {
    let required = required.iter().map(|name| ToolParameter::new(*name, true));
    let optional = optional.iter().map(|name| ToolParameter::new(*name, false));
    ToolBinding {
        tool: tool.into(),
        parameters: required.chain(optional).collect(),
        summary: summary.into(),
    }
}

pub fn input_binding() -> ToolBinding {
    binding(SESSION_ASK_FORM, &["request"], &[], ASK_FORM_DOC)
}

/// The page of `doc("ask_form")`. A model cannot guess the shape of a form.
pub const ASK_FORM_DOC: &str = r#"Show an input form in this session and wait for an answer.

request: {"title": "Deploy", "nodes": [{"id": "env", "type": "plaintext", "label": "Which environment?"}]}
type of a node: plaintext, multiline, password, otp, checkbox, toggle, select, range, datetime.
toggle and select take options: [{"value": "prod", "label": "Production"}].
Optional in a node: description, placeholder, default, is_required.
Optional in the request: description, submit_label, cancel_label, is_cancellable, timeout_ms.
Returns is_submitted, reason and values by the id of each node."#;

/// The required fields of an activity card.
#[derive(Deserialize)]
struct ActivityText<'a> {
    headline: &'a str,
    summary: &'a str,
    content: Value,
}

pub fn activity_presentation(value: &Value) -> bool {
    let text = |text: &str| text.len() <= 16_384;
    value.as_object().is_some_and(|row| {
        row.keys().all(|key| {
            [
                "headline",
                "summary",
                "summary_format",
                "trail",
                "outcome",
                "aside",
                "content",
                "sections",
                "handle_id",
                "verdict",
            ]
            .contains(&key.as_str())
        })
    }) && ActivityText::deserialize(value)
        .is_ok_and(|card| text(card.headline) && text(card.summary) && card.content.is_array())
}

pub const ACTIVITY_PUBLISH: &str = "activity-publish";

type CouncilRead = (
    &'static str,
    &'static [&'static str],
    &'static [&'static str],
);

const COUNCIL_READS: &[CouncilRead] = &[
    ("council.threads", &[], &["space_id", "after", "limit"]),
    (
        "council.read",
        &[],
        &["space_id", "thread_id", "after", "limit"],
    ),
    ("council.get", &["entry_id"], &["space_id"]),
    ("council.members", &[], &["space_id"]),
];

pub fn council_read_options(name: &str) -> Option<&'static [&'static str]> {
    COUNCIL_READS
        .iter()
        .find_map(|&(service, _, optional)| (name == service).then_some(optional))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_service_has_one_declaration_and_shells_only_with_a_shell() {
        let names = |has_shell| {
            let tools = bindings(has_shell).map(|row| row.tool);
            tools.collect::<Vec<_>>()
        };
        let all = names(true);
        assert_eq!(all.len(), DECLARATIONS.len());
        for (name, row) in all.iter().zip(&DECLARATIONS) {
            assert_eq!(Service::named(name), Some(row.service));
        }
        let left: Vec<_> = all
            .iter()
            .filter(|name| !names(false).contains(name))
            .collect();
        assert_eq!(
            left,
            [
                "session.shell",
                "session.shell_operation",
                "session.shell_wait"
            ]
        );
        assert_eq!(Service::named("session.ask_form"), None);
    }

    #[test]
    fn a_page_of_visualize_shows_what_a_block_can_have() {
        let page = bindings(false).find(|row| row.tool == "session.visualize");
        assert!(page.unwrap().summary.contains("data-variant"));
    }
}
