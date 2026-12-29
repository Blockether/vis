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
pub mod browser;
mod discovery;
mod file;
mod glob;
mod home;
#[cfg(feature = "native")]
pub mod jail;
mod library;
mod listing;
pub mod log;
mod matcher;
mod search;
mod shell;
mod shell_log;
mod text;
pub mod worker;

#[cfg(feature = "native")]
pub mod native;
pub use home::tilde;
pub use library::{Guide, Library, skill_meta, valid_skill_name};

pub use attachments::{ATTACHMENT_LIMIT, AttachmentData, AttachmentDraft, Attachments, MediaInfo};
pub use file::{MAX_TEXT_BYTES, spelling};
pub use glob::Pattern as PathGlob;
pub use listing::{Entry, Listing, Search};
pub use search::{Candidate, Candidates, GrepSpec, Skip, Skipped};
pub use shell::{
    ContextSnapshot, ProcessSnapshot, ProcessState, Processes, Removal, ShellDoor, ShellRequest,
    Started, StreamLog, powershell,
};
pub use vis_contract::{
    services::{
        Error,
        shell::{ShellEnvironment, ShellMode, ShellSession},
    },
    worker::CallId,
};
pub use vis_gateway_core::ports::{Clock, Random};

use std::borrow::Cow;
use vis_codec::signal::Signal;
use vis_contract::{
    activity::{Evidence, Row},
    services::{Answer, Printed, Refused, Service, SessionCall},
    shell::ShellResult,
    worker::Namespace,
};

/// The peer verifies the namespace and call before dispatch. Never use payload
/// `session` as the caller. The application session can own several namespaces.
#[derive(Clone, Debug)]
pub struct Caller {
    pub session: String,
    pub namespace: Namespace,
    pub call: Option<CallId>,
}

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
    /// Refuse a caller that is not of this session.
    fn admit(&self, caller: &Caller) -> Result<(), Error>;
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

/// The engine supplies the Activity sink. It is not part of the guest reply.
pub trait Activity {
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
    display_home: Option<&'a std::path::Path>,
    search: Option<&'a dyn Search>,
    clock: Option<&'a dyn Clock>,
    activity: Option<&'a dyn Activity>,
    attachments: Option<&'a dyn Attachments>,
    processes: Option<&'a dyn Processes>,
    tasks: shell::Tasks,
    task_number: Option<&'a TaskNumber>,
    /// The extension that the shells work for.
    extension: Option<&'a str>,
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
            display_home: None,
            search: None,
            clock: None,
            activity: None,
            attachments: None,
            processes: None,
            tasks: shell::Tasks::default(),
            task_number: None,
            extension: None,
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

    pub fn with_extension(mut self, name: Option<&'a str>) -> Self {
        self.extension = name;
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
    }

    fn cancelled(&self) -> bool {
        self.cancel.iter().any(Signal::is_set)
    }

    /// Each signal of `cancel` ends the call.
    pub fn call_with_cancel(
        &mut self,
        caller: &Caller,
        call: Result<SessionCall, Refused>,
        cancel: impl IntoIterator<Item = Signal>,
    ) -> Result<Answer, Error> {
        self.cancel.extend(cancel);
        let answer = self.call(caller, call);
        self.cancel.clear();
        answer
    }

    /// Answer one call. A refused one still shows as a failed call.
    pub fn call(
        &self,
        caller: &Caller,
        call: Result<SessionCall, Refused>,
    ) -> Result<Answer, Error> {
        let answer = match call {
            Ok(call) => self
                .policy
                .admit(caller)
                .and_then(|()| self.run(caller, call)),
            Err(refused) => self.policy.admit(caller).and_then(|()| {
                let subject = refused.subject.unwrap_or_default();
                self.report(caller, refused.service, subject, Err(&refused.error));
                Err(refused.error)
            }),
        };
        answer.map_err(|error| home::with_tilde(error, self.display_home))
    }

    /// Only call this entry point after admitting an SDK principal. The
    /// caller namespace is the principal's namespace, not a request value.
    pub fn sdk_shell(
        &mut self,
        caller: &Caller,
        request: vis_gateway_core::services::ShellCall,
        cancel: impl IntoIterator<Item = Signal>,
    ) -> Result<vis_gateway_core::services::ShellReply, vis_gateway_core::ApiError> {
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

    fn run(&self, caller: &Caller, call: SessionCall) -> Result<Answer, Error> {
        match call {
            SessionCall::Ls(call) => listing::ls(self, caller, &call),
            SessionCall::Show(call) => {
                let shown = file::show(self, caller, &call);
                self.report(
                    caller,
                    Service::Show,
                    call.path,
                    shown.as_ref().map(|_| None),
                );
                shown.map(Answer::Text)
            }
            SessionCall::Edit(call) => {
                let (preview, diff) = match file::edit(self.files, self.policy, caller, &call) {
                    Ok((preview, Some(diff))) => (preview, diff),
                    Ok((preview, None)) => return Ok(Answer::Edited(Printed::silent(preview))),
                    Err(error) => {
                        self.report(caller, Service::Edit, call.path, Err(&error));
                        return Err(error);
                    }
                };
                self.changed(caller, &call.path);
                self.report(caller, Service::Edit, call.path, Ok(Some(diff)));
                Ok(Answer::Edited(Printed::silent(preview)))
            }
            SessionCall::Grep(call) => {
                let words = call.words();
                let found = search::grep(self, caller, call);
                self.report(caller, Service::Grep, words, found.as_ref().map(|_| None));
                found.map(Answer::Text)
            }
            SessionCall::Doc(call) => Ok(Answer::Text(discovery::doc(&call, &self.guides()))),
            SessionCall::Apropos(call) => {
                discovery::apropos(&call, &self.guides()).map(Answer::Found)
            }
            SessionCall::Attach(call) => {
                attachments::attach(self, caller, call).map(Answer::Attached)
            }
            SessionCall::ListAttachments(filename) => {
                attachments::list(self, caller, filename.as_deref()).map(Answer::Files)
            }
            SessionCall::GetAttachment(target) => {
                attachments::get(self, caller, &target).map(Answer::File)
            }
            SessionCall::ReadAttachment(target) => {
                attachments::read(self, caller, &target).map(Answer::Text)
            }
            SessionCall::ShowAttachment(target) => {
                attachments::show(self, caller, &target).map(Answer::Shown)
            }
            SessionCall::Shell(ask) => shell::open(self, caller, ask).map(Answer::Shell),
            SessionCall::ShellOperation(operation) => {
                shell::operate(self, caller, operation).map(Answer::Shell)
            }
            SessionCall::ShellWait(handles) => {
                shell::look_at(self, caller, &handles).map(Answer::Shell)
            }
        }
    }

    /// Show one finished call of a file or search verb: its change, or why it failed.
    fn report(
        &self,
        caller: &Caller,
        service: Service,
        subject: String,
        outcome: Result<Option<Evidence>, &Error>,
    ) {
        if let Some(activity) = self.activity
            && let Some(row) = activity_rows::call(service, subject, outcome)
        {
            activity.call(caller, row);
        }
    }

    fn changed(&self, caller: &Caller, path: &str) {
        if let Some(search) = self.search
            && let Ok(grant) = self.policy.path(caller, Access::Write, &spelling(path))
        {
            search.changed(&grant.path);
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
