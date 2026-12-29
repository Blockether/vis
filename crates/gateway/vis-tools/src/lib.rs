//! Host tool behavior over host-owned file, search, process and time ports.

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

pub mod language;

mod activity_rows;
mod attachments;
mod discovery;
mod file;
mod glob;
mod home;
mod library;
mod listing;
mod matcher;
mod page;
mod search;
mod shell;
mod shell_log;

#[cfg(feature = "native")]
pub mod native;
pub use home::tilde;
pub use library::{Guide, Library, skill_meta, valid_skill_name};

pub use attachments::{
    ATTACHMENT_LIMIT, AttachmentData, AttachmentDraft, Attachments, FileRow, MadeBy, MediaInfo,
    PendingFile, Reference, SessionFile, StoredFile,
};
pub use file::{MAX_TEXT_BYTES, spelling};
pub use glob::Pattern as PathGlob;
pub use listing::{Entry, Listing, Search, WalkOptions};
pub use search::{Candidate, Candidates, GrepSpec, Skip, Skipped};
pub use shell::{
    ContextSnapshot, ProcessSnapshot, ProcessState, Processes, Removal, ShellDoor,
    ShellEnvironment, ShellMode, ShellRequest, ShellSession, Started, StreamLog, powershell,
};
pub use vis_gateway_core::ports::{Clock, Random};
pub use vis_guest::{CallId, HostArguments, HostResult, Namespace};

use page::{Door, Page, PageCall, Pages, Replay, Window, page_count};
use serde_json::{Value, json};
use std::borrow::Cow;
use vis_codec::signal::Signal;
use vis_contract::{
    activity::{Evidence, Row},
    runtime::{FileErrorEnvelope, FileErrorKind, PrintEnvelope, ToolParameter},
    shell::ShellResult,
};

/// The peer verifies the namespace and call before dispatch. Never use payload
/// `session` as the caller. The application session can own several namespaces.
#[derive(Clone, Debug)]
pub struct Caller {
    pub session: String,
    pub namespace: Namespace,
    pub call: Option<CallId>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Error {
    pub kind: Option<FileErrorKind>,
    pub message: String,
}

impl Error {
    pub fn file(kind: FileErrorKind, message: impl Into<String>) -> Self {
        Self {
            kind: Some(kind),
            message: message.into(),
        }
    }

    pub fn tool(message: impl Into<String>) -> Self {
        Self {
            kind: None,
            message: message.into(),
        }
    }

    pub fn changed(display: &str) -> Self {
        Self::file(
            FileErrorKind::RuntimeError,
            format!("{display}: file changed during the call; no edit was written."),
        )
    }

    fn into_host(self) -> HostResult {
        match self.kind {
            Some(kind) => HostResult::Value {
                value: json!(FileErrorEnvelope::new(kind, self.message)),
            },
            None => HostResult::Error {
                error: self.message,
                error_data: None,
                cancelled: None,
            },
        }
    }
}

impl std::fmt::Display for Error {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str(&self.message)
    }
}
impl std::error::Error for Error {}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Access {
    Read,
    Write,
    List,
    Search,
    Execute,
}

/// A host-resolved name and the spelling used in the guest reply. The actual
/// file adapter must verify identity and live policy when it opens this path.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PathGrant {
    pub path: String,
    pub display: String,
}

pub trait Policy {
    fn tool(&self, caller: &Caller, name: &str) -> Result<(), Error>;
    fn path(&self, caller: &Caller, access: Access, requested: &str) -> Result<PathGrant, Error>;
}

pub trait Files {
    /// Return the checked file size and either all bytes or a bounded sniff
    /// prefix when the file is larger than `max`.
    fn attachment(
        &self,
        caller: &Caller,
        grant: &PathGrant,
        max: usize,
    ) -> Result<(Vec<u8>, u64), Error> {
        attachments::default_file_snapshot(self, caller, grant, max)
    }

    /// A regular file only. Read at most `max + 1` bytes; return that prefix
    /// to mark an oversized file. Devices, directories and pipes are not files.
    fn read(&self, caller: &Caller, file: &PathGrant, max: usize) -> Result<Vec<u8>, Error>;
    fn open_edit(
        &self,
        caller: &Caller,
        file: &PathGrant,
        max: usize,
    ) -> Result<Box<dyn EditFile + '_>, Error>;
}

pub trait EditFile {
    fn bytes(&self) -> &[u8];
    /// Compare opened identity and snapshot and recheck policy before writing.
    /// This operation must not follow a new link or create a missing target.
    fn commit(
        self: Box<Self>,
        policy: &dyn Policy,
        caller: &Caller,
        file: &PathGrant,
        replacement: &[u8],
    ) -> Result<(), Error>;
}

/// The text of the bytes, as [`String::from_utf8_lossy`] gives it. Valid text needs no slow walk.
fn lossy(bytes: &[u8]) -> Cow<'_, str> {
    std::str::from_utf8(bytes).map_or_else(|_| String::from_utf8_lossy(bytes), Cow::Borrowed)
}

fn python_text(value: &Value) -> String {
    match value {
        Value::Null => "None".into(),
        Value::Bool(v) => if *v { "True" } else { "False" }.into(),
        Value::String(s) if !s.contains('\'') => format!(
            "'{}'",
            s.replace('\\', "\\\\")
                .replace('\n', "\\n")
                .replace('\r', "\\r")
                .replace('\t', "\\t")
        ),
        Value::Array(values) => format!(
            "[{}]",
            values
                .iter()
                .map(python_text)
                .collect::<Vec<_>>()
                .join(", ")
        ),
        _ => value.to_string(),
    }
}

/// Return decimal digits when the wire value is a nonnegative JSON integer.
fn integer(value: &Value) -> Option<String> {
    let digits = value.as_number()?.to_string();
    digits.bytes().all(|b| b.is_ascii_digit()).then_some(digits)
}

/// The engine supplies the Activity sink. It is not part of the guest reply.
pub trait Activity {
    fn listing(&self, _caller: &Caller, _listings: &[Listing], _patterns: &[Option<String>]) {}
    /// `output` has both streams in the order they came.
    fn shell(&self, _caller: &Caller, _result: &ShellResult, _output: &str) {}
    /// One finished call of a file or search verb, as its Activity row.
    fn call(&self, _caller: &Caller, _row: Row) {}
}

/// Reserve a new shell Task number for this session across all native actors.
pub type TaskNumber = dyn Fn(&str) -> Option<u64> + Send + Sync;

/// Keep one dispatcher per guest context. Only an admitted peer may call it.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct Tools<'a> {
    files: &'a dyn Files,
    policy: &'a dyn Policy,
    random: &'a dyn Random,
    pages: Pages,
    display_home: Option<&'a std::path::Path>,
    search: Option<&'a dyn Search>,
    clock: Option<&'a dyn Clock>,
    activity: Option<&'a dyn Activity>,
    attachments: Option<&'a dyn Attachments>,
    processes: Option<&'a dyn Processes>,
    tasks: shell::Tasks,
    task_number: Option<&'a TaskNumber>,
    library: Option<&'a dyn Library>,
    /// Each of them ends the call that runs.
    cancel: Vec<Signal>,
}

impl<'a> Tools<'a> {
    pub fn new(files: &'a dyn Files, policy: &'a dyn Policy, random: &'a dyn Random) -> Self {
        Self {
            files,
            policy,
            random,
            pages: Pages::default(),
            display_home: None,
            search: None,
            clock: None,
            activity: None,
            attachments: None,
            processes: None,
            tasks: shell::Tasks::default(),
            task_number: None,
            library: None,
            cancel: Vec::new(),
        }
    }

    pub fn with_display_home(mut self, home: &'a std::path::Path) -> Self {
        self.display_home = Some(home);
        self
    }

    fn path_label<'b>(&self, path: &'b str) -> Cow<'b, str> {
        home::path_label(path, self.display_home)
    }

    pub fn with_search(mut self, search: &'a dyn Search, clock: &'a dyn Clock) -> Self {
        self.search = Some(search);
        self.clock = Some(clock);
        self
    }

    pub fn with_activity(mut self, activity: &'a dyn Activity) -> Self {
        self.activity = Some(activity);
        self
    }

    pub fn with_attachments(mut self, store: &'a dyn Attachments) -> Self {
        self.attachments = Some(store);
        self
    }

    /// The guides and skills that `apropos` and `doc` read.
    pub fn with_library(mut self, library: &'a dyn Library) -> Self {
        self.library = Some(library);
        self
    }

    pub fn with_task_number(mut self, next: &'a TaskNumber) -> Self {
        self.task_number = Some(next);
        self
    }

    pub fn with_processes(mut self, processes: &'a dyn Processes, clock: &'a dyn Clock) -> Self {
        self.processes = Some(processes);
        self.clock = Some(clock);
        self
    }

    pub fn close(&mut self) {
        if let Some(adapter) = self.processes {
            self.tasks.close(adapter);
        }
        self.pages = Pages::default();
    }

    fn cancelled(&self) -> bool {
        self.cancel.iter().any(Signal::is_set)
    }

    /// Each signal of `cancel` ends the call.
    pub fn call_with_cancel(
        &mut self,
        caller: &Caller,
        tool: &str,
        args: HostArguments,
        cancel: impl IntoIterator<Item = Signal>,
    ) -> Option<HostResult> {
        self.cancel.extend(cancel);
        let answer = self.call(caller, tool, args);
        self.cancel.clear();
        answer
    }

    /// Unknown names are left for the rest of the callback registry.
    pub fn call(&mut self, caller: &Caller, tool: &str, args: HostArguments) -> Option<HostResult> {
        let handler = match tool {
            "show" | "edit" | "grep" | "ls" | "doc" | "apropos" | "__vis_page_call__" => Some(tool),
            _ if attachments::owns(tool) || shell::owns(tool) => Some(tool),
            _ => None,
        }?;
        let request = Replay::new(handler, args.args, args.kwargs.unwrap_or_default());
        let result = if handler == "__vis_page_call__" {
            self.page_call(caller, request.arg(0))
        } else {
            self.invoke(caller, &request)
                .and_then(|window| self.seal(caller, window))
        };
        Some(match result {
            Ok(value) => HostResult::Value { value },
            Err(error) if self.cancelled() && error.message == "The block was cancelled." => {
                HostResult::Error {
                    error: error.message,
                    error_data: None,
                    cancelled: Some(true),
                }
            }
            Err(error) => error.with_tilde(self.display_home).into_host(),
        })
    }

    /// Describe the session shell services. Bind only when a shell launcher is available.
    pub fn session_shell_bindings() -> Vec<vis_guest::runtime::ToolBinding> {
        shell::SESSION_SERVICES
            .iter()
            .map(|(name, fields, summary)| {
                let parameter = |name: &&str| {
                    ToolParameter::new(*name, !matches!(*name, "handle" | "steerable"))
                };
                vis_guest::runtime::ToolBinding {
                    tool: (*name).into(),
                    parameters: fields.iter().map(parameter).collect(),
                    summary: (*summary).into(),
                }
            })
            .collect()
    }

    /// Only call this entry point after admitting an SDK principal. The
    /// caller namespace is the principal's namespace, not a request value.
    pub fn sdk_shell(
        &mut self,
        caller: &Caller,
        request: vis_gateway_core::services::ShellCall,
        cancel: impl IntoIterator<Item = Signal>,
    ) -> Result<Value, vis_gateway_core::ApiError> {
        self.cancel.extend(cancel);
        let answer = shell::sdk::call(self, caller, request);
        self.cancel.clear();
        answer
    }

    /// Whether an SDK process still runs. The rules of [`Self::sdk_shell`] hold here too.
    pub fn sdk_shell_runs(
        &self,
        caller: &Caller,
        id: &str,
    ) -> Result<bool, vis_gateway_core::ApiError> {
        shell::sdk::runs(self, caller, id)
    }

    /// The caller of this host-only entry point owns the session registry.
    pub fn managed_work(
        &self,
        session: &str,
        call: vis_gateway_core::services::WorkCall,
    ) -> Result<vis_gateway_core::services::WorkAnswer, vis_gateway_core::ApiError> {
        shell::work::call(self, session, call)
    }

    fn guides(&self) -> Vec<Guide> {
        self.library.map(Library::guides).unwrap_or_default()
    }

    fn invoke(&self, caller: &Caller, replay: &Replay) -> Result<Window, Error> {
        let name = replay.tool.as_str();
        self.policy.tool(
            caller,
            if shell::session_service(name) {
                "bash"
            } else {
                name
            },
        )?;
        let (result, diff) = if name == "edit" {
            match file::edit(self.files, self.policy, caller, replay) {
                Ok((preview, None)) => return Ok(Window::Edited(preview)),
                Ok((preview, evidence)) => {
                    self.changed(caller, replay);
                    (Ok(Window::Edited(preview)), evidence)
                }
                Err(error) => (Err(error), None),
            }
        } else {
            (self.run_verb(caller, replay), None)
        };
        self.report(caller, replay, result.as_ref().err(), diff);
        result
    }

    fn report(
        &self,
        caller: &Caller,
        replay: &Replay,
        error: Option<&Error>,
        diff: Option<Evidence>,
    ) {
        if let Some(activity) = self.activity
            && let Some(mut row) = activity_rows::call(replay, error)
        {
            if let Some(diff) = diff {
                row.evidence = vec![diff];
            }
            activity.call(caller, row);
        }
    }

    /// Up to `count` pages from `next` on. A search makes them all at once.
    fn following(
        &self,
        caller: &Caller,
        mut next: Option<Replay>,
        count: usize,
    ) -> Result<Vec<Page>, Error> {
        let mut pages = Vec::new();
        while let Some(request) = next.filter(|_| pages.len() < count) {
            if request.tool == "grep" {
                self.policy.tool(caller, "grep")?;
                let found = search::pages(self, caller, &request, count);
                for _ in 0..found.as_ref().map_or(1, Vec::len) {
                    self.report(caller, &request, found.as_ref().err(), None);
                }
                return found;
            }
            let Window::Page(page) = self.invoke(caller, &request)? else {
                break;
            };
            next = page.next.clone();
            pages.push(*page);
        }
        Ok(pages)
    }

    fn run_verb(&self, caller: &Caller, replay: &Replay) -> Result<Window, Error> {
        match replay.tool.as_str() {
            "grep" => search::grep(self, caller, replay),
            "ls" => listing::ls(self, caller, replay),
            "show" => file::show(self, caller, replay),
            "apropos" => discovery::apropos(
                replay.arg(0),
                replay.arg(1).as_str().unwrap_or_default(),
                self.guides(),
            )
            .map(Window::Value),
            "doc" => Ok(Window::text(discovery::doc(
                replay.arg(0),
                replay.arg(1).as_str().unwrap_or_default(),
                replay.arg(2),
                self.guides(),
            ))),
            _ if attachments::owns(&replay.tool) => attachments::invoke(self, caller, replay),
            _ if shell::owns(&replay.tool) => shell::invoke(self, caller, replay),
            _ => Err(Error::tool("The tool is not bound to this block.")),
        }
    }

    fn changed(&self, caller: &Caller, replay: &Replay) {
        let Some(search) = self.search else {
            return;
        };
        let Some(path) = replay.arg(0).as_str().map(spelling) else {
            return;
        };
        if let Ok(grant) = self.policy.path(caller, Access::Write, &path) {
            search.changed(&grant.path);
        }
    }

    fn seal(&mut self, caller: &Caller, window: Window) -> Result<Value, Error> {
        match window {
            Window::Value(value) => Ok(value),
            Window::Edited(preview) => Ok(json!(PrintEnvelope::silent(preview))),
            Window::Page(page) => self.pages.seal(self.random, caller, *page),
        }
    }

    fn page_call(&mut self, caller: &Caller, request: &Value) -> Result<Value, Error> {
        self.policy.tool(caller, "__vis_page_call__")?;
        let call = PageCall::read(request)?;
        let saved = self.pages.admit(caller, &call)?;
        match call.door {
            Door::Next => {
                let next = saved.next.ok_or_else(page::expired)?;
                let window = self.invoke(caller, &next)?;
                self.seal(caller, window)
            }
            Door::All => {
                let mut all = saved.all;
                let count = call.max_pages.unwrap_or_else(|| {
                    if all.tool == "grep" {
                        json!(10)
                    } else {
                        Value::Null
                    }
                });
                page_count(Some(&count))?;
                all.options.insert("max_pages".into(), count);
                let window = self.invoke(caller, &all)?;
                self.seal(caller, window)
            }
            Door::Pages => {
                let count = match &call.max_pages {
                    None | Some(Value::Null) => 10,
                    Some(n) => integer(n)
                        .ok_or_else(|| {
                            Error::file(
                                FileErrorKind::ValueError,
                                "The page count must be a non-negative integer.",
                            )
                        })?
                        .parse()
                        .unwrap_or(usize::MAX),
                };
                self.following(caller, saved.next, count.saturating_sub(1))?
                    .into_iter()
                    .map(|page| self.pages.seal(self.random, caller, page))
                    .collect()
            }
        }
    }
}

#[cfg(test)]
#[global_allocator]
static HEAP: vis_testkit::heap::Counting = vis_testkit::heap::Counting;

#[cfg(test)]
mod tests;

#[cfg(test)]
mod shell_tests;

#[cfg(test)]
mod attachment_tests;

#[cfg(all(test, unix, feature = "native"))]
mod native_tests;

impl Drop for Tools<'_> {
    fn drop(&mut self) {
        self.close();
    }
}
