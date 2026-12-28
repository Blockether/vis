use super::*;
use crate::{host::mcp::resources as mcp_resources, turns::task_wait::Waited};
use std::{borrow::Cow, num::NonZeroU64, time::Instant};
use vis_gateway_core::{
    agents::{GuestOutcome, GuestState},
    services::WorkCall,
    views::Owner,
};
use vis_guest::native::{session_arguments, session_result};

const WAIT_MAX: Duration = Duration::from_secs(1_800);
/// The end of a process wakes its wait. This is for a host that cannot tell.
const POLL: Duration = Duration::from_millis(250);

/// A file target as the row that a listing gave.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Named<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    filename: Option<Cow<'a, str>>,
}

/// The shells that a wait names.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Awaited {
    #[serde(deserialize_with = "foreign::rows")]
    handles: Vec<Handle>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Handle {
    #[serde(deserialize_with = "foreign::filled")]
    id: Option<String>,
}

/// A checked `task_wait_request`.
#[derive(Deserialize)]
struct TaskWait {
    handles: Vec<Value>,
    timeout: Option<f64>,
    mode: WaitMode,
}

#[derive(Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
enum WaitMode {
    One,
    First,
    All,
}

/// A checked `task_operation_request`.
#[derive(Deserialize)]
struct TaskOperation {
    handle: Value,
    operation: Operation,
}

#[derive(Deserialize)]
#[serde(rename_all = "lowercase")]
enum Operation {
    Snapshot,
    Cancel,
}

/// A part of the base64 text of an attachment, with the cursor of the next part.
#[derive(Serialize)]
struct Chunk<'a> {
    data: &'a str,
    #[serde(rename = "__vis_attachment_next__")]
    next: u64,
}

/// The arguments of `session.attach` for a file.
#[derive(Serialize)]
struct AttachFile<'a> {
    source: &'a str,
    options: AttachOptions,
}

#[derive(Serialize)]
struct AttachOptions {
    audience: &'static str,
}

/// The arguments of `session.read_attachment`.
#[derive(Serialize)]
struct AttachmentTarget<'a> {
    target: &'a str,
}

/// The reply of `session.attach`.
#[derive(Deserialize)]
struct Attached {
    value: AttachedFile,
}

#[derive(Deserialize)]
struct AttachedFile {
    id: String,
    size: Option<u64>,
}

impl Services {
    pub(super) async fn invoke(
        &self,
        call: Invoke,
        scope: &EvalScope,
        gw: &Arc<Gateway>,
        reply: &dyn Reply,
        cancel: &CallbackCancel,
    ) -> Result<Output, ApiError> {
        let Invoke {
            id,
            tool: requested,
            args,
            fold_span,
            ..
        } = call;
        let tool = scope.catalog.admit(&requested, &args)?;
        if !reply.live() || cancel.is_cancelled() {
            return Err(stale());
        }
        if crate::host::input::claims(tool) {
            let body = crate::host::input::package_request(named(args))?;
            return gw
                .views()
                .ask_input_observed(
                    self.dispatch.gw.clone(),
                    &self.dispatch.sid,
                    Owner::Guest,
                    body,
                    Box::pin(cancel.cancelled()),
                    Box::new(|waiting| reply.waiting(waiting)),
                )
                .await
                .map(Output::Value);
        }
        let request = Request {
            scope,
            gw,
            id,
            cancel,
            reply,
        };
        let Dispatch {
            sid,
            activation,
            bindings,
            ..
        } = &self.dispatch;
        // Box the larger service futures so file calls need only their own state.
        // Native work keeps its admission until the blocking call returns.
        let result = match tool {
            "session.list_attachments" => Box::pin(self.list_attachments(&request, args)).await,
            "session.get_attachment" => Box::pin(self.get_attachment(&request, args)).await,
            "session.read_attachment" => Box::pin(self.read_attachment(&request, args)).await,
            "session.view_media" => Box::pin(self.view_media(&request, Value::Object(args))).await,
            "session.shell_wait" => Box::pin(self.shell_wait(&request, args)).await,
            "session.task_wait" => {
                interruptible(
                    cancel,
                    wait_tasks(request, sid, activation, &bindings.handles, args),
                )
                .await
            }
            "session.task_operation" => {
                interruptible(
                    cancel,
                    task_operation(request, sid, activation, &bindings.handles, args),
                )
                .await
            }
            "session.app_open" | "session.app_operation" => {
                interruptible(cancel, self.app(request, tool, args)).await
            }
            _ if bindings.tools.iter().any(|row| row.tool == tool) => {
                if !gw.services().turns.active_activation(sid, activation) {
                    return Err(stale());
                }
                // The client registry cancels a dropped call.
                interruptible(
                    cancel,
                    crate::host::extensions::call_observed(
                        gw,
                        bindings.client.as_ref(),
                        tool,
                        named(args),
                        &|waiting| reply.waiting(waiting),
                    ),
                )
                .await
            }
            _ if is_gateway(tool, bindings) => {
                interruptible(cancel, self.gateway_call(&request, tool, args, fold_span)).await
            }
            _ => {
                return self
                    .native_with(&request, tool, args, native_output(reply))
                    .await;
            }
        };
        result.map(Output::Value)
    }

    /// The session's attachments, then the resources of its MCP servers.
    async fn list_attachments(&self, request: &Request<'_>, args: Object) -> Answer {
        let filename = args
            .get("filename")
            .and_then(Value::as_str)
            .map(str::to_owned);
        let mut result = self
            .native_call(request, "session.list_attachments", args)
            .await?;
        if let (Some(owners), Some(rows)) =
            (self.dispatch.bindings.mcp.as_deref(), result.as_array_mut())
        {
            let mut more = mcp_resources::rows(&request.gw.services().mcp, owners).await;
            if let Some(filename) = &filename {
                more.retain(|row| row.filename == *filename);
            }
            self.scope.recheck(request.scope)?;
            rows.extend(more.into_iter().map(|row| json!(row)));
        }
        Ok(result)
    }

    /// The MCP resource that `target` names: its `mcp:<server>:<uri>` id, or
    /// with `by_name` its filename. `None` for any other target.
    async fn mcp_resource(
        &self,
        request: &Request<'_>,
        args: &Object,
        by_name: bool,
    ) -> Result<Option<mcp_resources::Resource>, ApiError> {
        let Some(owners) = self.dispatch.bindings.mcp.as_deref() else {
            return Ok(None);
        };
        let named: Named<'_>;
        let id = match args.get("target") {
            Some(Value::String(id)) => Some(id.as_str()),
            Some(target) => {
                named = foreign::view(target);
                named.id.as_deref().or(named.filename.as_deref())
            }
            None => None,
        };
        let Some(id) = id else {
            return Ok(None);
        };
        let registry = &request.gw.services().mcp;
        if mcp_resources::target(id).is_some() {
            return mcp_resources::locate(registry, owners, id).await.map(Some);
        }
        if !by_name {
            return Ok(None);
        }
        Ok(mcp_resources::rows(registry, owners)
            .await
            .into_iter()
            .find(|row| row.filename == id))
    }

    async fn get_attachment(&self, request: &Request<'_>, args: Object) -> Answer {
        if let Some(row) = self.mcp_resource(request, &args, false).await? {
            return Ok(json!(row));
        }
        let probe = args.clone();
        match self
            .native_call(request, "session.get_attachment", args)
            .await
        {
            Err(error) => match self.mcp_resource(request, &probe, true).await {
                Ok(Some(row)) => Ok(json!(row)),
                _ => Err(error),
            },
            result => result,
        }
    }

    /// The base64 bytes of one attachment: of the session, or of an MCP resource.
    async fn attachment_bytes(&self, request: &Request<'_>, args: Object) -> Answer {
        let resource = |row: mcp_resources::Resource| async move {
            let owners = self.dispatch.bindings.mcp.as_deref().ok_or_else(invalid)?;
            let data = mcp_resources::read(&request.gw.services().mcp, owners, &row).await?;
            self.scope.recheck(request.scope)?;
            Ok(Value::String(data))
        };
        if let Some(row) = self.mcp_resource(request, &args, false).await? {
            return resource(row).await;
        }
        let probe = args.clone();
        match self
            .native_call(request, "session.read_attachment", args)
            .await
        {
            Err(error) => match self.mcp_resource(request, &probe, true).await {
                Ok(Some(row)) => resource(row).await,
                _ => Err(error),
            },
            result => result,
        }
    }

    async fn read_attachment(&self, request: &Request<'_>, args: Object) -> Answer {
        // Base64 is ASCII. Leave room for the envelope under the 1 MiB result
        // limit and keep each cursor single-use and local to this eval.
        const CHUNK: usize = 768 * 1024;
        const CACHE_BYTES: usize = 64 * 1024 * 1024;
        let reads = &self.scope.attachments;
        let (data, offset) = if let Some(cursor) = args
            .get("target")
            .and_then(|v| v.get("__vis_attachment_next__"))
        {
            let id = cursor.as_u64().ok_or_else(invalid)?;
            reads.lock().remove(&id).ok_or_else(invalid)?
        } else {
            let result = self.attachment_bytes(request, args).await?;
            let Value::String(data) = result else {
                return Ok(result);
            };
            if data.len() <= CHUNK {
                return Ok(Value::String(data));
            }
            self.scope.recheck(request.scope)?;
            let used: usize = reads.lock().values().map(|(s, _)| s.len()).sum();
            if data.len().saturating_add(used) > CACHE_BYTES {
                return Err(overloaded());
            }
            (data, 0)
        };
        let end = offset.saturating_add(CHUNK);
        if end >= data.len() {
            return Ok(Value::String(
                data.get(offset..).ok_or_else(failed)?.to_owned(),
            ));
        }
        let part = data.get(offset..end).ok_or_else(failed)?;
        let result = json!(Chunk {
            data: part,
            next: request.id,
        });
        reads.lock().insert(request.id, (data, end));
        Ok(result)
    }

    async fn gateway_call(
        &self,
        request: &Request<'_>,
        tool: &str,
        args: Object,
        fold_span: Option<std::ops::Range<usize>>,
    ) -> Answer {
        let Dispatch {
            sid,
            activation,
            bindings,
            ..
        } = &self.dispatch;
        let _fold = if tool == PACKAGE_FOLD {
            Some(self.dispatch.fold.lock().await)
        } else {
            None
        };
        self.scope.recheck(request.scope)?;
        dispatch(
            request.gw,
            sid,
            activation,
            tool,
            named(args),
            bindings,
            Control {
                cancel: request.cancel,
                waiting: &|waiting| request.reply.waiting(waiting),
                fold_span,
            },
        )
        .await
    }

    async fn native_call(&self, request: &Request<'_>, tool: &str, args: Object) -> Answer {
        self.native_with(request, tool, args, Ok).await
    }

    async fn native_with<T: Send + 'static>(
        &self,
        request: &Request<'_>,
        tool: &str,
        args: Object,
        finish: impl FnOnce(Value) -> Result<T, ApiError> + Send + 'static,
    ) -> Result<T, ApiError> {
        let _ordered = match tool {
            "session.shell" | "session.shell_operation" | "session.shell_wait" => {
                Some(self.shell_ops.lock().await)
            }
            _ if native_reads(tool) => None,
            _ => Some(self.file_writes.lock().await),
        };
        self.scope.recheck(request.scope)?;
        if request.cancel.is_cancelled() {
            return Err(stale());
        }
        if tool == "session.attach"
            && args
                .get("source")
                .is_some_and(|source| source.get("app").is_some())
        {
            return Err(ApiError::new(
                400,
                "invalid-arguments",
                "Use the app tool to open a view.",
            ));
        }
        let (name, args, kwargs) = session_arguments(tool, args).ok_or_else(invalid)?;
        let req = HostRequest {
            caller: self.namespace.clone(),
            id: NonZeroU64::new(request.id).ok_or_else(invalid)?,
            active_block: request.scope.block.clone(),
            tool: name.unwrap_or(tool).into(),
            arguments: HostArguments {
                args,
                kwargs,
                session: None,
                tool_args: None,
                call_display: None,
            },
        };
        let native = self.native.clone();
        let cancel = request.cancel.clone();
        tokio::task::spawn_blocking(move || {
            let result = native.call(req, cancel).map_err(|_| failed())?;
            finish(native_answer(name, result)?)
        })
        .await
        .map_err(|_| failed())?
    }

    /// Wait for shells. The end of a wait leaves them running. Only a stop of the turn ends the
    /// shell that the block awaits. A wait for several shells watches them, so they stay.
    async fn shell_wait(&self, request: &Request<'_>, mut args: Object) -> Answer {
        let answer = self.first_exit(request, &mut args).await;
        if request.cancel.is_cancelled() && (request.scope.stopped)() {
            let mut handles = foreign::view::<Awaited>(&args).handles;
            let awaited = handles.pop().filter(|_| handles.is_empty());
            let ids = awaited.and_then(|handle| handle.id).into_iter().collect();
            let (sid, shell) = (&self.dispatch.sid, &request.gw.services().shell);
            if let Err(error) = shell.work(sid.clone(), WorkCall::WaiterEnded(ids)).await {
                glog!(session = sid; "Cannot stop the shell of a stopped block: {error:?}");
            }
        }
        answer
    }

    async fn first_exit(&self, request: &Request<'_>, args: &mut Object) -> Answer {
        let timeout = args.insert("timeout".into(), json!(0)).unwrap_or_default();
        let timeout = wait_seconds(&timeout)?;
        // Blocking subprocess APIs promise an exit status, not a pending snapshot.
        let steerable = match args.remove("steerable") {
            None => false,
            Some(Value::Bool(value)) => value,
            Some(_) => return Err(invalid()),
        };
        let mut input = request
            .gw
            .services()
            .turns
            .wait_for_input(&self.dispatch.sid, &self.dispatch.activation);
        let deadline = Instant::now().checked_add(timeout).ok_or_else(invalid)?;
        loop {
            // Listen before the look, so that an end between them counts.
            let ended = request.gw.services().shell.next_shell_end();
            // A zero-time observation validates the handle under the shell
            // actor's authority. Never park while queued on that actor.
            request.reply.waiting(false);
            let mut result = self
                .native_call(request, "session.shell_wait", args.clone())
                .await?;
            if result.get("__vis_file_error__").is_some()
                || result
                    .get("done")
                    .and_then(Value::as_array)
                    .is_none_or(|done| !done.is_empty())
                || Instant::now() >= deadline
            {
                return Ok(result);
            }
            request.reply.waiting(true);
            tokio::select! {
                biased;
                () = request.cancel.cancelled() => return Err(stale()),
                () = &mut input, if steerable => {
                    request.reply.waiting(false);
                    result.as_object_mut().ok_or_else(invalid)?
                        .insert("steered".into(), true.into());
                    return Ok(result);
                }
                () = ended => {},
                () = tokio::time::sleep(POLL.min(deadline.saturating_duration_since(Instant::now()))) => {},
            }
        }
    }

    async fn view_media(&self, request: &Request<'_>, args: Value) -> Answer {
        require_shape("view_media_request", &args)?;
        let mut args = object(args)?;
        let mut body = object(args.remove("request").ok_or_else(invalid)?)?;
        let op = args
            .get("operation")
            .and_then(Value::as_str)
            .ok_or_else(invalid)?;
        if let Some(base64) = body.remove("base64") {
            body.insert("data".into(), tagged_bytes(base64));
        }
        let path = body.remove("path");
        let attachment = if let Some(path) = path.as_ref().and_then(Value::as_str) {
            let row = self
                .native_call(
                    request,
                    "session.attach",
                    object(json!(AttachFile {
                        source: path,
                        options: AttachOptions { audience: "user" },
                    }))?,
                )
                .await?;
            let Attached { value: file } = serde_json::from_value(row).map_err(|_| failed())?;
            if file.size.is_none_or(|size| size > 700_000) {
                return Err(ApiError::new(
                    413,
                    "result-too-large",
                    "The View media file is too large.",
                ));
            }
            let data = self
                .native_call(
                    request,
                    "session.read_attachment",
                    object(json!(AttachmentTarget { target: &file.id }))?,
                )
                .await?;
            body.insert("data".into(), tagged_bytes(data));
            Some(file.id)
        } else {
            None
        };
        let mut result = media_reply(op, &Value::Object(body))?;
        if let Some(id) = attachment
            && let Some(fields) = result.as_object_mut()
        {
            fields.insert("attachment_id".into(), id.into());
        }
        response_shape("view_media_reply", result)
    }

    async fn app(&self, request: Request<'_>, tool: &str, mut args: Object) -> Answer {
        let watch = args
            .get("operation")
            .is_some_and(|op| op == "watch" || op == "events");
        let _ordered = if watch {
            None
        } else {
            Some(self.app_writes.lock().await)
        };
        self.scope.recheck(request.scope)?;
        let views = request.gw.views();
        let sid = &self.dispatch.sid;
        if tool == "session.app_open" {
            let view = args.remove("view").ok_or_else(invalid)?;
            return views
                .guest_app_open(request.gw, sid, &self.view_owner, view)
                .await;
        }
        let body = Value::Object(args);
        require_shape("app_operation_request", &body)?;
        let result = views
            .guest_app_operation(
                request.gw,
                (sid, &self.dispatch.activation),
                &self.view_owner,
                body,
                &|waiting| request.reply.waiting(waiting),
                &|| {
                    if request.cancel.is_cancelled() || !request.reply.live() {
                        return Err(stale());
                    }
                    self.scope.recheck(request.scope)
                },
            )
            .await?;
        let definition = if result.get("events").is_some() {
            "app_events_reply"
        } else {
            "app_write_reply"
        };
        response_shape(definition, result)
    }
}

fn interruptible<'a>(
    cancel: &'a CallbackCancel,
    pending: impl Future<Output = Answer> + Send + 'a,
) -> vis_gateway_core::ports::BoxFuture<'a, Answer> {
    Box::pin(async move {
        tokio::select! {
            biased;
            () = cancel.cancelled() => Err(stale()),
            result = pending => result,
        }
    })
}

struct Request<'a> {
    scope: &'a EvalScope,
    gw: &'a Arc<Gateway>,
    id: u64,
    cancel: &'a CallbackCancel,
    reply: &'a dyn Reply,
}

fn object(value: Value) -> Result<Object, ApiError> {
    let Value::Object(map) = value else {
        return Err(invalid());
    };
    Ok(map)
}

/// Bytes in the JSON of a session frame.
#[derive(Serialize)]
struct TaggedBytes {
    #[serde(rename = "__vis_bytes__")]
    base64: Value,
}

/// `view_media_reply` without the attachment that `view_media` adds.
#[derive(Serialize)]
struct MediaReply {
    fields: Value,
}

fn tagged_bytes(data: Value) -> Value {
    json!(TaggedBytes { base64: data })
}

pub(super) fn media_reply(op: &str, body: &Value) -> Answer {
    let fields = crate::host::extensions::ui_media_fields(op, body)
        .map_err(|message| ApiError::new(400, "invalid-media", message))?;
    Ok(json!(MediaReply { fields }))
}

pub(super) fn named(args: Object) -> HostArguments {
    HostArguments {
        session: None,
        args: vec![],
        kwargs: Some(args),
        tool_args: None,
        call_display: None,
    }
}

fn is_gateway(tool: &str, bindings: &Bindings) -> bool {
    matches!(
        tool,
        GOAL | PACKAGE_FOLD | history::TOOL | history::TEXT_TOOL
    ) || secret_call(tool)
        || bindings.mcp_tools.iter().any(|row| row.id == tool)
        || council_call(tool, bindings.council, bindings.subagents)
        || bindings
            .installed
            .as_ref()
            .is_some_and(|ext| ext.contains(tool))
}

fn native_answer(name: Option<&str>, result: HostResult) -> Answer {
    match result {
        HostResult::Value { value } => session_result(name, value).ok_or_else(failed),
        HostResult::Error {
            error, error_data, ..
        } => {
            let mut fault = ApiError::new(400, "tool-failed", error);
            if let Some(data) = error_data {
                fault = fault.extra("native", Value::Object(data));
            }
            Err(fault)
        }
    }
}

fn native_reads(tool: &str) -> bool {
    matches!(
        tool,
        "session.show" | "session.grep" | "session.ls" | "session.doc" | "session.apropos"
    )
}

fn invalid() -> ApiError {
    ApiError::new(
        400,
        "invalid-arguments",
        "Invalid session service arguments.",
    )
}

/// A refusal that names the field, the expected form and the change that fixes it.
fn refuse(field: &str, problem: impl std::fmt::Display, fix: &str) -> ApiError {
    ApiError::new(
        400,
        "invalid-arguments",
        format!("Invalid session service arguments: /{field} - {problem}. {fix}"),
    )
}

/// A half-filled or textual handle. The shape only sees a type, so name the fix here.
fn handle_fault(body: &Value) -> Option<ApiError> {
    let handle = body.get("handle")?;
    match handle {
        Value::Object(fields) => {
            let missing: Vec<&str> = ["id", "token"]
                .into_iter()
                .filter(|key| fields.get(*key).and_then(Value::as_str).is_none())
                .collect();
            (!missing.is_empty())
                .then(|| {
                    refuse(
                        "handle",
                        format!("the handle has no {}", missing.join(" and no ")),
                        "Pass the handle from council.run unchanged: {\"id\", \"token\"}.",
                    )
                })
                .or_else(|| crate::host::callbacks::tasks::old_handle(handle))
        }
        Value::String(_) | Value::Number(_) => Some(refuse(
            "handle",
            "a handle is the object that council.run returned, not a task or session ID",
            "To stop a child by ID use council.cancel(task).",
        )),
        Value::Null | Value::Bool(_) | Value::Array(_) => None,
    }
}

/// `mode` decides how many handles a wait takes; a count alone reads as a broken schema.
fn mode_fault(args: &Value) -> Option<ApiError> {
    let handles = args.get("handles").and_then(Value::as_array)?;
    let mode = args.get("mode").and_then(Value::as_str)?;
    let count = handles.len();
    (mode == "one" && count != 1).then(|| {
        refuse(
            "mode",
            format!("mode=\"one\" waits for one handle, {count} given"),
            "Use mode=\"first\" to wait on several handles.",
        )
    })
}

/// A time limit under an old unit name; the wait takes `timeout` in seconds.
fn unit_fault(args: &Value) -> Option<ApiError> {
    let field = ["timeout_ms", "timeout_s"]
        .into_iter()
        .find(|key| args.get(*key).is_some())?;
    Some(refuse(field, "unknown argument", "Use timeout=<seconds>."))
}

fn failed() -> ApiError {
    ApiError::new(500, "tool-failed", "The session service did not complete.")
}

/// The `timeout` seconds of a shell wait, refused with the bound that it breaks.
fn wait_seconds(timeout: &Value) -> Result<Duration, ApiError> {
    if timeout.is_null() {
        return Ok(Duration::ZERO);
    }
    seconds(timeout, "Leave timeout out to observe the shells once.")
}

/// `timeout` in seconds from 0 to the wait bound.
fn seconds(timeout: &Value, fix: &str) -> Result<Duration, ApiError> {
    let seconds = timeout
        .as_f64()
        .filter(|n| (0.0..=WAIT_MAX.as_secs_f64()).contains(n))
        .ok_or_else(|| {
            refuse(
                "timeout",
                "expected a number of seconds from 0 to 1800",
                fix,
            )
        })?;
    Ok(Duration::from_secs_f64(seconds))
}

async fn wait_tasks(
    request: Request<'_>,
    sid: &str,
    activation: &str,
    handles: &TaskHandles,
    args: Object,
) -> Answer {
    let args = Value::Object(args);
    if let Some(fault) = mode_fault(&args).or_else(|| unit_fault(&args)) {
        return Err(fault);
    }
    require_shape("task_wait_request", &args)?;
    let TaskWait {
        handles: owned,
        timeout,
        mode,
    } = serde_json::from_value(args).map_err(|_| invalid())?;
    if let Some(fault) = owned
        .iter()
        .find_map(crate::host::callbacks::tasks::old_handle)
    {
        return Err(fault);
    }
    let timeout = timeout.map_or(Ok(WAIT_MAX), |seconds| {
        Duration::try_from_secs_f64(seconds).map_err(|_| invalid())
    })?;
    let end = Instant::now().checked_add(timeout).ok_or_else(invalid)?;
    let rows = owned
        .iter()
        .map(|handle| handles.resolve(handle))
        .collect::<Vec<_>>();
    let mut ids = Vec::with_capacity(rows.len());
    for (index, (id, handle)) in rows.iter().zip(&owned).enumerate() {
        match id.as_deref() {
            Some(id) => ids.push(id),
            None => return Err(lost_handle(request.gw, sid, handle, index).await),
        }
    }
    let request = &request;
    let ids = &ids;
    let wait = |pick: Vec<usize>| async move {
        let ids: Vec<&str> = pick.iter().filter_map(|i| ids.get(*i).copied()).collect();
        crate::turns::task_wait::wait(
            request.gw,
            sid,
            activation,
            &ids,
            end,
            &|waiting| request.reply.waiting(waiting),
            request.cancel.cancelled(),
        )
        .await?
        .ok_or_else(stale)
    };
    if mode != WaitMode::All {
        return response_shape(
            "task_wait_reply",
            json!(wait((0..ids.len()).collect()).await?),
        );
    }
    response_shape("task_wait_reply", json!(wait_all(ids.len(), wait).await?))
}

/// Wait until every task ends. An open child question, a timeout or new
/// input returns at once with what has ended so far, in handle order.
async fn wait_all<F, Fut>(count: usize, wait: F) -> Result<Waited, ApiError>
where
    F: Fn(Vec<usize>) -> Fut,
    Fut: Future<Output = Result<Waited, ApiError>>,
{
    let mut outcomes = vec![None; count];
    loop {
        let pending: Vec<usize> = (0..count)
            .filter(|i| outcomes.get(*i).is_some_and(Option::is_none))
            .collect();
        if pending.is_empty() {
            break;
        }
        let reply = wait(pending.clone()).await?;
        let is_asking = |outcome: &GuestOutcome| outcome.state == GuestState::Detached;
        let is_over = reply.done.is_empty() || reply.outcomes.iter().any(is_asking);
        for (at, outcome) in reply.done.into_iter().zip(reply.outcomes) {
            let index = pending.get(at).copied();
            let slot = index.and_then(|index| outcomes.get_mut(index));
            *slot.ok_or_else(failed)? = Some(outcome);
        }
        if is_over {
            break;
        }
    }
    let (done, pending) = (0..count).partition(|i| outcomes.get(*i).is_some_and(Option::is_some));
    Ok(Waited {
        done,
        pending,
        outcomes: outcomes.into_iter().flatten().collect(),
    })
}

async fn task_operation(
    request: Request<'_>,
    sid: &str,
    activation: &str,
    handles: &TaskHandles,
    args: Object,
) -> Answer {
    let body = Value::Object(args);
    if let Some(fault) = handle_fault(&body) {
        return Err(fault);
    }
    require_shape("task_operation_request", &body)?;
    let TaskOperation { handle, operation } =
        serde_json::from_value(body).map_err(|_| invalid())?;
    let Some(id) = handles.resolve(&handle) else {
        let turn = ended_turn(request.gw, sid, &handle).await;
        return Err(turn.map_or_else(task_not_found, |turn| task_ended_with(&turn)));
    };
    let gw = request.gw;
    let result = match operation {
        Operation::Cancel => Value::Bool(agents::cancel_task(gw, sid, activation, &id).await?),
        Operation::Snapshot => {
            json!(agents::guest_task(gw, sid, activation, &id, agents::GuestTask::Inspect).await?)
        }
    };
    response_shape("task_operation_reply", result)
}

fn task_not_found() -> ApiError {
    ApiError::new(404, "task-not-found", "This session does not own the Task.")
}

/// The cancelled leader turn that took this handle with it, if any.
async fn ended_turn(gw: &Gateway, sid: &str, handle: &Value) -> Option<String> {
    let id = handle.get("id").and_then(task)?;
    agents::cancelled_turn(gw, sid, id).await.ok().flatten()
}

async fn lost_handle(gw: &Gateway, sid: &str, handle: &Value, index: usize) -> ApiError {
    ended_turn(gw, sid, handle)
        .await
        .map_or_else(|| task_not_owned(index), |turn| task_ended_with(&turn))
}

fn task_ended_with(turn: &str) -> ApiError {
    ApiError::new(
        404,
        "task-not-found",
        format!("This task ended with the cancelled turn {turn}."),
    )
}

fn task_not_owned(index: usize) -> ApiError {
    ApiError::new(
        404,
        "task-not-found",
        format!(
            "Invalid session service arguments: /handles/{index} - this session does not own that handle. Pass the handles that council.run returned in this session; a task ID or another session's token is not a handle."
        ),
    )
}

fn shape(def: &str, value: &Value) -> Result<bool, ApiError> {
    crate::host::extensions::contract_problems("session-services", def, value)
        .map(|problems| problems.is_empty())
        .map_err(|_| failed())
}

/// Refuses `value` with the contract fault lines, so the caller sees which field broke.
fn require_shape(def: &str, value: &Value) -> Result<(), ApiError> {
    let problems = crate::host::extensions::contract_problems("session-services", def, value)
        .map_err(|_| failed())?;
    if problems.is_empty() {
        return Ok(());
    }
    Err(ApiError::new(
        400,
        "invalid-arguments",
        format!("Invalid session service arguments: {}", problems.join("; ")),
    ))
}

fn response_shape(def: &str, value: Value) -> Answer {
    shape(def, &value)?.then_some(value).ok_or_else(failed)
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_contract::council::CouncilReadiness;
    use vis_gateway_core::agents::GuestValue;

    fn refusal(args: Value) -> String {
        let error = require_shape("task_wait_request", &args).unwrap_err();
        error.envelope().to_string()
    }

    fn message(error: ApiError) -> String {
        let envelope = error.envelope();
        envelope["error"]["message"]
            .as_str()
            .unwrap_or_default()
            .into()
    }

    fn handle(id: &str) -> Value {
        json!({"id": id, "token": "t"})
    }

    #[test]
    fn a_one_handle_wait_names_the_mode_that_takes_several() {
        let several =
            json!({"handles": [handle("a18"), handle("a19"), handle("a20")], "mode": "one"});
        let text = message(mode_fault(&several).unwrap());
        assert!(text.contains("/mode"), "{text}");
        assert!(
            text.contains("3 given") && text.contains("mode=\"first\""),
            "{text}"
        );
        let one = json!({"handles": [handle("a18")], "mode": "one"});
        assert!(
            mode_fault(&one).is_none(),
            "one handle in mode one is a wait"
        );
        let first = json!({"handles": [handle("a18"), handle("a19")], "mode": "first"});
        assert!(
            mode_fault(&first).is_none(),
            "several handles in mode first"
        );
        assert!(
            mode_fault(&json!({"handles": [handle("a18")], "mode": 1})).is_none(),
            "the shape refuses a mode that is not text"
        );
    }

    #[test]
    fn a_task_operation_names_a_handle_that_is_an_id_or_has_no_token() {
        let id = message(handle_fault(&json!({"handle": "a18", "operation": "snapshot"})).unwrap());
        assert!(
            id.contains("/handle") && id.contains("council.cancel(task)"),
            "{id}"
        );
        let partial = message(
            handle_fault(&json!({"handle": json!({"id": "a1"}), "operation": "cancel"})).unwrap(),
        );
        assert!(partial.contains("no token"), "{partial}");
        assert!(
            handle_fault(&json!({"handle": handle("a1"), "operation": "snapshot"})).is_none(),
            "a full handle passes"
        );
        let saved = message(
            handle_fault(&json!({"handle": handle("council:t1"), "operation": "cancel"})).unwrap(),
        );
        assert!(
            saved.contains("council:t1") && saved.contains("a2"),
            "{saved}"
        );
        assert!(
            handle_fault(&json!({"operation": "snapshot"})).is_none(),
            "an absent handle is the shape's fault"
        );
    }

    /// The tasks that each wait call asked for.
    type Picks = Arc<Lock<Vec<Vec<usize>>>>;

    /// A wait that answers each call with the next scripted reply.
    fn scripted(
        replies: Vec<Waited>,
    ) -> (
        Picks,
        impl Fn(Vec<usize>) -> std::future::Ready<Result<Waited, ApiError>>,
    ) {
        let seen = Arc::new(Lock::new(Vec::new()));
        let replies = Lock::new(replies.into_iter());
        let log = seen.clone();
        let wait = move |pick: Vec<usize>| {
            log.lock().push(pick);
            std::future::ready(Ok(replies.lock().next().unwrap()))
        };
        (seen, wait)
    }

    fn block_on<T>(future: impl Future<Output = T>) -> T {
        tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap()
            .block_on(future)
    }

    fn waited(done: &[usize], pending: &[usize], outcomes: Vec<GuestOutcome>) -> Waited {
        Waited {
            done: done.to_vec(),
            pending: pending.to_vec(),
            outcomes,
        }
    }

    /// The end of a watch, with a cursor to tell it from another one.
    fn ready(cursor: &str) -> GuestOutcome {
        let value = CouncilReadiness {
            cursor: cursor.into(),
            pings: vec![],
            requests: vec![],
        };
        GuestOutcome {
            value: Some(GuestValue::Batch(value)),
            ..GuestState::Done.into()
        }
    }

    #[test]
    fn mode_all_waits_for_every_task_and_keeps_handle_order() {
        let (seen, wait) = scripted(vec![
            waited(&[1], &[0, 2], vec![ready("b")]),
            waited(&[0, 1], &[], vec![ready("a"), GuestState::Cancelled.into()]),
        ]);
        let reply = json!(block_on(wait_all(3, wait)).unwrap());
        assert_eq!(*seen.lock(), vec![vec![0, 1, 2], vec![0, 2]]);
        assert_eq!(reply["done"], json!([0, 1, 2]));
        assert_eq!(reply["pending"], json!([]));
        assert_eq!(
            reply["outcomes"],
            json!([ready("a"), ready("b"), {"state":"cancelled"}])
        );
        assert!(shape("task_wait_reply", &reply).unwrap());
    }

    #[test]
    fn mode_all_returns_at_once_on_a_question_or_a_timeout() {
        let detached = || waited(&[0], &[1], vec![GuestState::Detached.into()]);
        let (seen, wait) = scripted(vec![detached()]);
        assert_eq!(block_on(wait_all(2, wait)).unwrap(), detached());
        assert_eq!(seen.lock().len(), 1);
        let (_, wait) = scripted(vec![waited(&[], &[0, 1], vec![])]);
        let reply = block_on(wait_all(2, wait)).unwrap();
        assert_eq!(reply, waited(&[], &[0, 1], vec![]));
    }

    #[test]
    fn a_handle_this_session_does_not_own_names_its_index() {
        let text = message(task_not_owned(2));
        assert!(text.contains("/handles/2"), "{text}");
        assert!(text.contains("council.run"), "{text}");
    }

    #[test]
    fn a_shell_wait_timeout_names_its_bound() {
        let text = message(wait_seconds(&json!(3600)).unwrap_err());
        assert!(
            text.contains("/timeout") && text.contains("0 to 1800"),
            "{text}"
        );
        assert_eq!(wait_seconds(&Value::Null).unwrap(), Duration::ZERO);
        assert_eq!(wait_seconds(&json!(1)).unwrap(), Duration::from_secs(1));
    }

    #[test]
    fn a_refused_task_wait_names_the_field_and_its_bound() {
        let one = json!({"id": "a18", "token": "t"});
        let ok = json!({"handles": [one], "mode": "one", "timeout": 1_800});
        assert!(require_shape("task_wait_request", &ok).is_ok());
        let all = json!({"handles": [one, handle("a19")], "mode": "all", "timeout": 2.5});
        assert!(require_shape("task_wait_request", &all).is_ok());
        let long = refusal(json!({"handles": [one], "mode": "one", "timeout": 3_600}));
        assert!(long.contains("/timeout") && long.contains("1800"), "{long}");
        for old in ["timeout_ms", "timeout_s"] {
            let text =
                message(unit_fault(&json!({"handles": [one], "mode": "one", old: 1})).unwrap());
            assert!(
                text.contains(old) && text.contains("timeout=<seconds>"),
                "{text}"
            );
        }
        assert!(unit_fault(&json!({"handles": [one], "mode": "one", "timeout": 1})).is_none());
        let bare = refusal(json!({"handles": ["a18"], "mode": "one"}));
        assert!(bare.contains("/handles/0"), "{bare}");
        // The contract holds the count of a one-handle wait, under the gate of its mode.
        let several = refusal(json!({"handles": [handle("a18"), handle("a19")], "mode": "one"}));
        assert!(several.contains("/handles"), "{several}");
    }
}
