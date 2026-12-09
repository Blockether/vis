//! Host tool behavior over host-owned file, search, process and time ports.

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
pub use home::{tilde, tilde_result};
pub use library::{Guide, Library, skill_meta, valid_skill_name};

pub use attachments::{ATTACHMENT_LIMIT, AttachmentData, AttachmentDraft, Attachments, MediaInfo};
pub use file::{MAX_TEXT_BYTES, spelling};
pub use glob::Pattern as PathGlob;
pub use listing::{Entry, Listing, Search, WalkOptions};
pub use search::{Candidate, Candidates, GrepSpec};
pub use shell::{
    ContextSnapshot, ProcessSnapshot, ProcessState, Processes, ShellDoor, ShellRequest, Started,
    powershell,
};
pub use vis_core::ports::{Clock, Random};
pub use vis_guest::{CallId, HostArguments, HostResult, Namespace};

use page::{Page, Pages, Replay, Window, page_count};
use serde_json::{Value, json};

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
    pub kind: Option<&'static str>,
    pub message: String,
}

impl Error {
    pub fn file(kind: &'static str, message: impl Into<String>) -> Self {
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
            "RuntimeError",
            format!("{display}: file changed during the call; no edit was written."),
        )
    }

    fn into_host(self) -> HostResult {
        match self.kind {
            Some(kind) => HostResult::Value {
                value: json!({"__vis_file_error__":{"kind":kind,"message":self.message}}),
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

/// Return decimal digits when the wire value is a nonnegative JSON integer.
fn truthy(value: &Value) -> bool {
    !value.is_null() && value.as_bool() != Some(false)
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

fn integer(value: &Value) -> Option<String> {
    let digits = value.as_number()?.to_string();
    digits.bytes().all(|b| b.is_ascii_digit()).then_some(digits)
}

/// The engine supplies the Activity sink. It is not part of the guest reply.
pub trait Activity {
    fn listing(&self, _caller: &Caller, _listings: &[Listing], _patterns: &[Option<String>]) {}
    fn shell(&self, _caller: &Caller, _snapshot: &Value) {}
    /// One finished call of a file or search verb, as its Activity row.
    fn call(&self, _caller: &Caller, _row: Value) {}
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
    cancel: Option<Box<dyn Fn() -> bool>>,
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
            cancel: None,
        }
    }

    pub fn with_display_home(mut self, home: &'a std::path::Path) -> Self {
        self.display_home = Some(home);
        self
    }

    fn path_label<'b>(&self, path: &'b str) -> std::borrow::Cow<'b, str> {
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
        self.cancel.as_ref().is_some_and(|check| check())
    }

    /// Use the same cancellation flag as the admitted worker callback.
    pub fn call_with_cancel(
        &mut self,
        caller: &Caller,
        tool: &str,
        args: HostArguments,
        cancel: impl Fn() -> bool + 'static,
    ) -> Option<HostResult> {
        self.cancel = Some(Box::new(cancel));
        let answer = self.call(caller, tool, args);
        self.cancel = None;
        answer
    }

    /// Unknown names are left for the rest of the callback registry.
    pub fn call(&mut self, caller: &Caller, tool: &str, args: HostArguments) -> Option<HostResult> {
        let handler = match tool {
            "show" | "edit" | "grep" | "ls" | "doc" | "apropos" | "__vis_file_call__"
            | "__vis_ls_page__" | "__vis_page_call__" => Some(tool),
            "_task_start" | "_task_invoke"
                if args
                    .args
                    .first()
                    .is_none_or(|v| v != "bash" && v != powershell::VERB) =>
            {
                None
            }
            _ if attachments::owns(tool) || shell::owns(tool) => Some(tool),
            _ => None,
        }?;
        let mut positional = args.args;
        if matches!(handler, "_task_start" | "_task_invoke")
            && let Some(tool_args) = args.tool_args
        {
            positional.truncate(1);
            positional.extend(tool_args);
        }
        let request = Replay::new(handler, positional, args.kwargs.unwrap_or_default());
        let result = if handler == "__vis_page_call__" {
            self.page_call(caller, request.arg(0))
        } else if handler == "__vis_file_call__" {
            self.file_bridge(caller, request.arg(0))
        } else if handler == "__vis_ls_page__" {
            self.ls_bridge(caller, &request)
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
            Err(error) => error.into_host(),
        })
    }

    /// Describe the session shell services. Bind only when a shell launcher is available.
    pub fn session_shell_bindings(
        descriptor: &vis_guest::runtime::Descriptor,
    ) -> Vec<vis_guest::runtime::ToolBinding> {
        let legacy = descriptor.session.as_ref().is_some_and(|session| {
            let at_most = |prefix, patch| {
                descriptor
                    .version
                    .strip_prefix(prefix)
                    .and_then(|version| version.parse::<u32>().ok())
                    .is_some_and(|version| version <= patch)
            };
            match session.tool.name.as_str() {
                // The Shell preview reused an old version. Its prompt names both shell verbs.
                "py3" => {
                    at_most("0.5.", 91) && !session.prompts.capabilities.contains("`powershell`")
                }
                "bb" => at_most("1.12.", 234),
                _ => false,
            }
        });
        shell::SESSION_SERVICES
            .iter()
            .map(|(name, fields, summary)| {
                let parameters = fields
                    .iter()
                    .map(|name| json!({"name":name,"required":true}))
                    .collect();
                vis_guest::runtime::ToolBinding {
                    // Bind one name so the worker cannot install a second verb.
                    // Remove the legacy name once the pins name Shell runtimes.
                    tool: if legacy && *name == "session.shell" {
                        "session.bash"
                    } else {
                        name
                    }
                    .into(),
                    contract: vis_guest::runtime::Object::from_iter([(
                        "parameters".into(),
                        Value::Array(parameters),
                    )]),
                    summary: (*summary).into(),
                    public_contract: None,
                }
            })
            .collect()
    }

    /// Only call this entry point after admitting an SDK principal. The
    /// caller namespace is the principal's namespace, not a request value.
    pub fn sdk_shell(
        &mut self,
        caller: &Caller,
        request: vis_core::services::ShellCall,
        cancel: impl Fn() -> bool + 'static,
    ) -> Result<Value, vis_core::ApiError> {
        self.cancel = Some(Box::new(cancel));
        let answer = shell::sdk(self, caller, request);
        self.cancel = None;
        answer
    }

    /// The caller of this host-only entry point owns the session registry.
    pub fn managed_work(
        &self,
        session: &str,
        call: vis_core::services::WorkCall,
    ) -> Result<Value, vis_core::ApiError> {
        shell::work::call(self, session, call)
    }

    fn file_bridge(&mut self, caller: &Caller, value: &Value) -> Result<Value, Error> {
        self.policy.tool(caller, "__vis_file_call__")?;
        let name = value["tool"]
            .as_str()
            .filter(|name| matches!(*name, "show" | "edit"))
            .ok_or_else(|| Error::tool("Unknown file operation."))?;
        let args = Replay::new(
            name,
            value["args"].as_array().cloned().unwrap_or_default(),
            value["kwargs"].as_object().cloned().unwrap_or_default(),
        );
        let window = self.invoke(caller, &args)?;
        let mut result = self.seal(caller, window)?;
        if name == "edit"
            && let Some(map) = result.as_object_mut()
        {
            map.remove("__vis_print__");
        }
        Ok(result)
    }

    fn ls_bridge(&mut self, caller: &Caller, request: &Replay) -> Result<Value, Error> {
        self.policy.tool(caller, "__vis_ls_page__")?;
        let positional = request
            .arg(1)
            .as_array()
            .map(Vec::as_slice)
            .unwrap_or_default();
        let mut options = request.arg(2).as_object().cloned().unwrap_or_default();
        if positional.len() > 2 {
            return Err(Error::file(
                "TypeError",
                "ls takes at most three positional arguments.",
            ));
        }
        for (key, value) in ["depth", "is_hidden"].into_iter().zip(positional) {
            if options.contains_key(key) {
                return Err(Error::file(
                    "TypeError",
                    format!("ls got multiple values for {key}."),
                ));
            }
            options.insert(key.into(), value.clone());
        }
        let window = self.invoke(
            caller,
            &Replay::new("ls", vec![request.arg(0).clone()], options),
        );
        match window {
            Ok(window) => self.seal(caller, window),
            Err(error)
                if error.message.starts_with("ls:")
                    && [
                        "non-negative integer",
                        "must be a boolean",
                        "must be an int",
                        "limit and offset require",
                    ]
                    .iter()
                    .any(|text| error.message.contains(text)) =>
            {
                Ok(json!({"error":{"message":error.message}}))
            }
            Err(error) => Err(error),
        }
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
        let result = self.run_verb(caller, replay);
        if let Some(activity) = self.activity
            && let Some(row) = activity_rows::call(replay, result.as_ref().err())
        {
            activity.call(caller, row);
        }
        result
    }

    fn run_verb(&self, caller: &Caller, replay: &Replay) -> Result<Window, Error> {
        match replay.tool.as_str() {
            "grep" => search::grep(self, caller, replay),
            "ls" => listing::ls(self, caller, replay),
            "show" => {
                let window = file::show(self, caller, replay)?;
                self.touched(caller, replay, Access::Read);
                Ok(window)
            }
            "edit" => {
                let value = file::edit(self.files, self.policy, caller, replay)?;
                self.touched(caller, replay, Access::Write);
                Ok(Window::Value(value))
            }
            "apropos" => discovery::apropos(
                replay.arg(0),
                replay.arg(1).as_str().unwrap_or_default(),
                self.guides(),
            )
            .map(Window::Value),
            "doc" => Ok(Window::Value(discovery::doc(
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

    /// Tell the search index that a tool read or wrote the file of `replay`.
    fn touched(&self, caller: &Caller, replay: &Replay, access: Access) {
        let Some(search) = self.search else {
            return;
        };
        let Some(path) = replay.arg(0).as_str().map(spelling) else {
            return;
        };
        let Ok(grant) = self.policy.path(caller, access, &path) else {
            return;
        };
        if access == Access::Write {
            search.changed(&grant.path);
        } else {
            search.accessed(&grant.path);
        }
    }

    fn seal(&mut self, caller: &Caller, window: Window) -> Result<Value, Error> {
        match window {
            Window::Value(value) => Ok(value),
            Window::Page(page) => self.pages.seal(self.random, caller, *page),
        }
    }

    fn page_call(&mut self, caller: &Caller, request: &Value) -> Result<Value, Error> {
        self.policy.tool(caller, "__vis_page_call__")?;
        let saved = self.pages.admit(caller, request)?;
        match request["door"].as_str() {
            Some("page_next") => {
                let next = saved.next.clone().ok_or_else(page::expired)?;
                let window = self.invoke(caller, &next)?;
                self.seal(caller, window)
            }
            Some("page_all") => {
                let mut all = saved.all.clone();
                let count = request.get("max_pages").cloned().unwrap_or_else(|| {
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
            Some("page_pages") => {
                let count = match &request["max_pages"] {
                    Value::Null => 10,
                    n => integer(n)
                        .ok_or_else(|| {
                            Error::file(
                                "ValueError",
                                "The page count must be a non-negative integer.",
                            )
                        })?
                        .parse()
                        .unwrap_or(usize::MAX),
                };
                let mut next = saved.next.clone();
                let mut result = Vec::new();
                for _ in 1..count {
                    let Some(request) = next else {
                        break;
                    };
                    let Window::Page(page) = self.invoke(caller, &request)? else {
                        break;
                    };
                    next = page.next.clone();
                    result.push(self.pages.seal(self.random, caller, *page)?);
                }
                Ok(json!(result))
            }
            _ => Err(page::expired()),
        }
    }
}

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
