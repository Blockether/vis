use super::super::{calls::OwnCall, tasks::Handle};
use super::{route::Routed, *};
use crate::host::{
    extensions::{self, Definition, media},
    mcp::resources as mcp_resources,
    runtime::bindings::{APP_OPEN, APP_OPERATION, TASK_OPERATION, TASK_WAIT, VIEW_MEDIA},
};
use std::{num::NonZeroU64, time::Instant};
use vis_contract::{
    runtime::FileErrorEnvelope,
    services::{
        self as native, AppOperation, Lane, MediaRule, OutcomeState, Refused, Service, SessionCall,
        TaskOperation, TaskOperationRequest, TaskOutcome, TaskWaitMode, TaskWaitReply,
        TaskWaitRequest,
        attachments::{Attach, Part, Reading, SessionFile, Source, Target, filename},
        shell::{ShellAnswer, ShellWait},
    },
    shell::TaskHandle,
    turns::AttachmentAudience,
};
use vis_gateway_core::{
    services::WorkCall,
    views::{Owner, ViewAnswer},
};

const WAIT_MAX: Duration = Duration::from_secs(1_800);
/// The end of a process wakes its wait. This is for a host that cannot tell.
const POLL: Duration = Duration::from_millis(250);

/// What a service answers, or why it does not.
type Native = Result<native::Answer, native::Error>;

/// What a runtime reads of a service that ran: its answer, or the file error to raise.
#[derive(Serialize)]
#[serde(untagged)]
enum Told<T> {
    Answer(T),
    Refused(FileErrorEnvelope),
}

/// An error without a kind is a failed call.
fn told<T>(result: Result<T, native::Error>) -> Result<Told<T>, ApiError> {
    result.map(Told::Answer).or_else(|error| match error.kind {
        Some(kind) => Ok(Told::Refused(FileErrorEnvelope::new(kind, error.message))),
        None => Err(tool_failed(error)),
    })
}

fn tool_failed(error: native::Error) -> ApiError {
    ApiError::new(400, "tool-failed", error.message)
}

/// A row of `list_attachments`.
#[derive(Serialize)]
#[serde(untagged)]
enum Listed {
    File(SessionFile),
    Resource(mcp_resources::Resource),
}

/// What the name of an attachment means.
enum Found {
    Resource(mcp_resources::Resource),
    /// The session looked for a file of its own.
    Session(Native),
}

/// The handle of a `task_operation_request`, before the contract checks it.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Held<'a> {
    #[serde(borrow, deserialize_with = "foreign::object")]
    handle: Handle<'a>,
}

/// A checked `view_media_request`.
#[derive(Deserialize)]
struct MediaCall {
    operation: MediaRule,
    request: MediaSource,
}

/// The bytes or the path of a medium, or what the contract of a View takes.
#[derive(Deserialize)]
struct MediaSource {
    base64: Option<String>,
    path: Option<String>,
    #[serde(flatten)]
    request: media::Request,
}

/// The `view_media_reply`.
#[derive(Serialize)]
pub(super) struct MediaReply {
    pub fields: media::Fields,
    /// The file that the medium comes from.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub attachment_id: Option<String>,
}

/// The arguments of `app.open`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct AppOpen {
    view: Value,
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
            tool,
            args,
            fold_span,
            ..
        } = call;
        let tool = tool.as_str();
        let args = scope.catalog.admit(tool, args)?;
        if !reply.live() || cancel.is_cancelled() {
            return Err(stale());
        }
        if crate::host::input::claims(tool) {
            let body = crate::host::input::package_request(args)?;
            let frame = Frame::of(reply);
            let answer = gw
                .views()
                .ask_input_observed(
                    self.dispatch.gw.clone(),
                    &self.dispatch.sid,
                    Owner::Guest,
                    body,
                    Box::pin(cancel.cancelled()),
                    Box::new(|waiting| reply.waiting(waiting)),
                )
                .await?;
            return frame.write(&answer);
        }
        let request = Request {
            scope,
            gw,
            id,
            cancel,
            reply,
        };
        // Box the larger service futures so file calls need only their own state.
        // Native work keeps its admission until the blocking call returns.
        if let Some(service) = Service::named(tool) {
            return self.serve(&request, service, args).await;
        }
        let Dispatch {
            sid,
            activation,
            bindings,
            ..
        } = &self.dispatch;
        match tool {
            VIEW_MEDIA => Box::pin(self.view_media(&request, args)).await,
            TASK_WAIT => {
                let handles = &bindings.handles;
                let work = wait_tasks(request, sid, activation, handles, args);
                interruptible(cancel, work).await
            }
            TASK_OPERATION => {
                let handles = &bindings.handles;
                let work = task_operation(request, sid, activation, handles, args);
                interruptible(cancel, work).await
            }
            APP_OPEN | APP_OPERATION => interruptible(cancel, self.app(request, tool, args)).await,
            _ if bindings.tools.iter().any(|row| row.tool == tool) => {
                if !gw.services().turns.active_activation(sid, activation) {
                    return Err(stale());
                }
                let waiting = |waiting| reply.waiting(waiting);
                let client = bindings.client.as_ref();
                let args = args.into();
                let work = extensions::call_observed(gw, client, tool, args, &waiting);
                // Cancelling the wait drops the client call. Native attach keeps
                // its admission until the blocking work returns.
                let answer = interruptible(cancel, work).await?;
                if let Some([upload]) = answer.attachments.as_deref() {
                    Box::pin(self.attach_screenshot(&request, upload)).await?;
                }
                Ok(Output::Value(answer.result.unwrap_or_default()))
            }
            _ => {
                // The catalog has only tools that a service here answers.
                let route = bindings.route(tool).ok_or_else(failed)?;
                let work = self.gateway_call(&request, route, tool, args, fold_span);
                interruptible(cancel, work).await
            }
        }
    }

    /// Answer a call of the session services.
    async fn serve(
        &self,
        request: &Request<'_>,
        service: Service,
        args: Object,
    ) -> Result<Output, ApiError> {
        match service {
            Service::ListAttachments => {
                Box::pin(self.list_attachments(request, filename(args))).await
            }
            Service::GetAttachment => Box::pin(self.get_attachment(request, args)).await,
            Service::ReadAttachment => Box::pin(self.read_attachment(request, args)).await,
            Service::ShellWait => Box::pin(self.shell_wait(request, args)).await,
            Service::Ls
            | Service::Show
            | Service::Edit
            | Service::Grep
            | Service::Doc
            | Service::Apropos
            | Service::Attach
            | Service::Visualize
            | Service::ShowAttachment
            | Service::Shell
            | Service::ShellOperation => {
                let read = move || SessionCall::read(service, args);
                self.told(request, service, read).await
            }
        }
    }

    /// The session's attachments, then the resources of its MCP servers.
    async fn list_attachments(
        &self,
        request: &Request<'_>,
        filename: Option<String>,
    ) -> Result<Output, ApiError> {
        let call = SessionCall::ListAttachments(filename.clone());
        let frame = Frame::of(request.reply);
        let files = match self.native(request, call).await? {
            Ok(native::Answer::Files(files)) => files,
            other => return frame.write(&told(other)?),
        };
        let mut rows: Vec<_> = files.into_iter().map(Listed::File).collect();
        if let Some(owners) = self.dispatch.bindings.mcp.as_deref() {
            let more = mcp_resources::rows(&request.gw.services().mcp, owners).await;
            self.scope.recheck(request.scope)?;
            let is_asked = |row: &mcp_resources::Resource| {
                filename.as_ref().is_none_or(|name| row.filename == *name)
            };
            rows.extend(more.into_iter().filter(is_asked).map(Listed::Resource));
        }
        frame.write(&rows)
    }

    /// The MCP resource with this `mcp:<server>:<uri>` id, or with `by_name` this filename.
    async fn mcp_resource(
        &self,
        request: &Request<'_>,
        name: &str,
        by_name: bool,
    ) -> Result<Option<mcp_resources::Resource>, ApiError> {
        let Some(owners) = self.dispatch.bindings.mcp.as_deref() else {
            return Ok(None);
        };
        let registry = &request.gw.services().mcp;
        if mcp_resources::target(name).is_some() {
            return mcp_resources::locate(registry, owners, name)
                .await
                .map(Some);
        }
        if !by_name {
            return Ok(None);
        }
        Ok(mcp_resources::rows(registry, owners)
            .await
            .into_iter()
            .find(|row| row.filename == name))
    }

    /// Look for an attachment: a resource by its id, a file of the session, then a resource by
    /// its filename.
    async fn find(
        &self,
        request: &Request<'_>,
        target: Target,
        call: fn(Target) -> SessionCall,
    ) -> Result<Found, ApiError> {
        if let Some(row) = self.mcp_resource(request, &target.name, false).await? {
            return Ok(Found::Resource(row));
        }
        let name = target.name.clone();
        let result = self.native(request, call(target)).await?;
        if result.as_ref().is_err_and(|error| error.kind.is_none())
            && let Ok(Some(row)) = self.mcp_resource(request, &name, true).await
        {
            return Ok(Found::Resource(row));
        }
        Ok(Found::Session(result))
    }

    async fn get_attachment(
        &self,
        request: &Request<'_>,
        args: Object,
    ) -> Result<Output, ApiError> {
        let service = Service::GetAttachment;
        let target = match Target::read(service, args) {
            Ok(target) => target,
            Err(error) => return self.refuse(request, service, error).await,
        };
        let frame = Frame::of(request.reply);
        match self
            .find(request, target, SessionCall::GetAttachment)
            .await?
        {
            Found::Resource(row) => frame.write(&row),
            Found::Session(result) => frame.write(&told(result)?),
        }
    }

    /// The base64 text of an attachment, a part at a time.
    async fn read_attachment(
        &self,
        request: &Request<'_>,
        args: Object,
    ) -> Result<Output, ApiError> {
        // Base64 is ASCII. Leave room for the envelope under the 1 MiB result
        // limit and keep each cursor single-use and local to this eval.
        const CHUNK: usize = 768 * 1024;
        const CACHE_BYTES: usize = 64 * 1024 * 1024;
        let service = Service::ReadAttachment;
        let frame = Frame::of(request.reply);
        let reads = &self.scope.attachments;
        let (data, offset) = match Reading::read(args) {
            Ok(Reading::Next(cursor)) => reads.lock().remove(&cursor).ok_or_else(invalid)?,
            Ok(Reading::File(target)) => {
                let found = self.find(request, target, SessionCall::ReadAttachment);
                let data = match found.await? {
                    Found::Resource(row) => self.resource_bytes(request, &row).await?,
                    Found::Session(Ok(native::Answer::Text(data))) => data,
                    Found::Session(other) => return frame.write(&told(other)?),
                };
                self.scope.recheck(request.scope)?;
                let used: usize = reads.lock().values().map(|(s, _)| s.len()).sum();
                if data.len() > CHUNK && data.len().saturating_add(used) > CACHE_BYTES {
                    return Err(overloaded());
                }
                // A gateway call ends its scope with the response. No cursor can outlive it.
                if request.reply.whole_attachments() {
                    return Ok(Output::Value(Value::String(data)));
                }
                (data, 0)
            }
            Err(error) => return self.refuse(request, service, error).await,
        };
        let end = offset.saturating_add(CHUNK);
        if end >= data.len() {
            return frame.write(&data.get(offset..).ok_or_else(failed)?);
        }
        let part = Part {
            data: data.get(offset..end).ok_or_else(failed)?,
            next: request.id,
        };
        let part = frame.write(&part)?;
        reads.lock().insert(request.id, (data, end));
        Ok(part)
    }

    async fn resource_bytes(
        &self,
        request: &Request<'_>,
        row: &mcp_resources::Resource,
    ) -> Result<String, ApiError> {
        let owners = self.dispatch.bindings.mcp.as_deref().ok_or_else(invalid)?;
        mcp_resources::read(&request.gw.services().mcp, owners, row).await
    }

    async fn gateway_call(
        &self,
        request: &Request<'_>,
        route: Route<'_>,
        tool: &str,
        args: Object,
        fold_span: Option<std::ops::Range<usize>>,
    ) -> Result<Output, ApiError> {
        let Dispatch {
            sid,
            activation,
            bindings,
            ..
        } = &self.dispatch;
        let is_fold = matches!(route, Route::Own(own) if own.call == OwnCall::Fold);
        let _fold = if is_fold {
            Some(self.dispatch.fold.lock().await)
        } else {
            None
        };
        self.scope.recheck(request.scope)?;
        let routed = Routed {
            gw: request.gw,
            sid,
            activation,
            bindings,
            cancel: request.cancel,
            waiting: &|waiting| request.reply.waiting(waiting),
            fold_span,
            frame: Frame::of(request.reply),
        };
        routed.answer(route, tool, args).await
    }

    /// The registry admits one upload only for browser.screenshot. Resolve it
    /// in this session and check the owner again after decoding off the executor.
    async fn attach_screenshot(&self, request: &Request<'_>, upload: &str) -> Result<(), ApiError> {
        let Dispatch {
            sid,
            activation,
            bindings,
            ..
        } = &self.dispatch;
        let gw = request.gw;
        let bytes = gw.browser_screenshot(sid, upload)?;
        let bytes = tokio::task::spawn_blocking(move || checked_png(bytes))
            .await
            .map_err(|_| failed())??;
        if request.cancel.is_cancelled()
            || !request.reply.live()
            || !gw.services().turns.active_activation(sid, activation)
            || !bindings
                .client
                .as_ref()
                .is_some_and(|binding| gw.services().client_extensions.is_current(binding))
        {
            return Err(stale());
        }
        let attach = Attach {
            filename: Some("screenshot.png".into()),
            media_type: Some("image/png".into()),
            ..Attach::of(Source::Bytes(bytes))
        };
        let attached = self.native(request, SessionCall::Attach(attach)).await?;
        let native::Answer::Attached(_) = attached.map_err(tool_failed)? else {
            return Err(failed());
        };
        Ok(())
    }

    async fn native(&self, request: &Request<'_>, call: SessionCall) -> Result<Native, ApiError> {
        let service = call.service();
        self.native_with(request, service, move || Ok(call), |result| result)
            .await
    }

    /// The answer of a service as the frame of its call.
    async fn told(
        &self,
        request: &Request<'_>,
        service: Service,
        read: impl FnOnce() -> Result<SessionCall, Refused> + Send + 'static,
    ) -> Result<Output, ApiError> {
        let frame = Frame::of(request.reply);
        self.native_with(request, service, read, |result| frame.write(&told(result)?))
            .await?
    }

    /// The native host also shows a call that its reader refused.
    async fn refuse(
        &self,
        request: &Request<'_>,
        service: Service,
        error: native::Error,
    ) -> Result<Output, ApiError> {
        self.told(request, service, move || Err(Refused::of(service, error)))
            .await
    }

    /// Read the call, ask the native host and use its answer on one thread that may block.
    async fn native_with<T: Send + 'static>(
        &self,
        request: &Request<'_>,
        service: Service,
        read: impl FnOnce() -> Result<SessionCall, Refused> + Send + 'static,
        finish: impl FnOnce(Native) -> T + Send + 'static,
    ) -> Result<T, ApiError> {
        let _ordered = match service.lane() {
            Lane::Free => None,
            Lane::Writes => Some(self.file_writes.lock().await),
            Lane::Shells => Some(self.shell_ops.lock().await),
        };
        self.scope.recheck(request.scope)?;
        if request.cancel.is_cancelled() {
            return Err(stale());
        }
        let caller = self.namespace.clone();
        let active_block = request.scope.block.clone();
        let id = NonZeroU64::new(request.id).ok_or_else(invalid)?;
        let native = self.native.clone();
        let cancel = request.cancel.clone();
        tokio::task::spawn_blocking(move || {
            let request = SessionRequest {
                caller,
                active_block,
                id,
                call: read(),
            };
            native.call(request, cancel).map(finish)
        })
        .await
        .map_err(|_| failed())?
        .map_err(|_| failed())
    }

    /// Wait for shells. The end of a wait leaves them running. Only a stop of the turn ends the
    /// shell that the block awaits. A wait for several shells watches them, so they stay.
    async fn shell_wait(&self, request: &Request<'_>, args: Object) -> Result<Output, ApiError> {
        let wait = match ShellWait::read(&args) {
            Ok(wait) => wait,
            Err(error) => return self.refuse(request, Service::ShellWait, error).await,
        };
        let answer = self.first_exit(request, &wait).await;
        if request.cancel.is_cancelled() && (request.scope.stopped)() {
            let ids = match wait.handles.as_slice() {
                [awaited] => vec![awaited.id.clone()],
                _ => Vec::new(),
            };
            let (sid, shell) = (&self.dispatch.sid, &request.gw.services().shell);
            if let Err(error) = shell.work(sid.clone(), WorkCall::WaiterEnded(ids)).await {
                glog!(session = sid; "Cannot stop the shell of a stopped block: {error:?}");
            }
        }
        Frame::of(request.reply).write(&told(answer?)?)
    }

    async fn first_exit(
        &self,
        request: &Request<'_>,
        wait: &ShellWait,
    ) -> Result<Native, ApiError> {
        let mut input = request
            .gw
            .services()
            .turns
            .wait_for_input(&self.dispatch.sid, &self.dispatch.activation);
        let deadline = Instant::now()
            .checked_add(wait.timeout)
            .ok_or_else(invalid)?;
        loop {
            // Listen before the look, so that an end between them counts.
            let ended = request.gw.services().shell.next_shell_end();
            // A zero-time observation validates the handle under the shell
            // actor's authority. Never park while queued on that actor.
            request.reply.waiting(false);
            let look = SessionCall::ShellWait(wait.handles.clone());
            let mut settled = match self.native(request, look).await? {
                Ok(native::Answer::Shell(ShellAnswer::Settled(settled)))
                    if settled.done.is_empty() && Instant::now() < deadline =>
                {
                    settled
                }
                result => return Ok(result),
            };
            request.reply.waiting(true);
            tokio::select! {
                biased;
                () = request.cancel.cancelled() => return Err(stale()),
                // Blocking subprocess APIs promise an exit status, not a pending snapshot.
                () = &mut input, if wait.is_steerable => {
                    request.reply.waiting(false);
                    settled.steered = Some(true);
                    return Ok(Ok(native::Answer::Shell(ShellAnswer::Settled(settled))));
                }
                () = ended => {},
                () = tokio::time::sleep(POLL.min(deadline.saturating_duration_since(Instant::now()))) => {},
            }
        }
    }

    async fn view_media(&self, request: &Request<'_>, args: Object) -> Result<Output, ApiError> {
        const MAX_BYTES: i64 = 700_000;
        let MediaCall {
            operation,
            request: source,
        } = checked(Definition::ViewMedia, args)?;
        let (data, attachment_id) = if let Some(path) = source.path {
            let attach = Attach {
                audience: AttachmentAudience::User,
                ..Attach::of(Source::Path(path))
            };
            let attached = self.native(request, SessionCall::Attach(attach)).await?;
            let native::Answer::Attached(row) = attached.map_err(tool_failed)? else {
                return Err(failed());
            };
            let file = row.value.file();
            if file.size > MAX_BYTES {
                return Err(ApiError::new(
                    413,
                    "result-too-large",
                    "The View media file is too large.",
                ));
            }
            let id = file.id.clone();
            let read = SessionCall::ReadAttachment(Target::newest(id.clone()));
            let native::Answer::Text(data) =
                self.native(request, read).await?.map_err(tool_failed)?
            else {
                return Err(failed());
            };
            (Some(data), Some(id))
        } else {
            (source.base64, None)
        };
        let fields = media::fields(operation, source.request.with_data(data))
            .map_err(|message| ApiError::new(400, "invalid-media", message))?;
        Frame::of(request.reply).write(&MediaReply {
            fields,
            attachment_id,
        })
    }

    async fn app(
        &self,
        request: Request<'_>,
        tool: &str,
        args: Object,
    ) -> Result<Output, ApiError> {
        let frame = Frame::of(request.reply);
        let views = request.gw.views();
        let sid = &self.dispatch.sid;
        if tool == APP_OPEN {
            let _ordered = self.app_writes.lock().await;
            self.scope.recheck(request.scope)?;
            let AppOpen { view } = foreign::view(args);
            let opened = views.guest_app_open(request.gw, sid, &self.view_owner, view);
            return frame.write(&ViewAnswer::from(opened.await?));
        }
        let call: AppOperation = checked(Definition::AppOperation, args)?;
        let _ordered = match call {
            AppOperation::Events(_) | AppOperation::Watch(_) => None,
            AppOperation::Patch(_) | AppOperation::Close(_) => Some(self.app_writes.lock().await),
        };
        self.scope.recheck(request.scope)?;
        let result = views
            .guest_app_operation(
                request.gw,
                (sid, &self.dispatch.activation),
                &self.view_owner,
                call,
                &|waiting| request.reply.waiting(waiting),
                &|| {
                    if request.cancel.is_cancelled() || !request.reply.live() {
                        return Err(stale());
                    }
                    self.scope.recheck(request.scope)
                },
            )
            .await?;
        frame.write(&result)
    }
}

/// A small compressed upload can still describe a huge bitmap.
fn checked_png(bytes: Vec<u8>) -> Result<Vec<u8>, ApiError> {
    let mut reader =
        image::ImageReader::with_format(std::io::Cursor::new(&bytes), image::ImageFormat::Png);
    let mut limits = image::Limits::default();
    limits.max_image_width = Some(8192);
    limits.max_image_height = Some(8192);
    limits.max_alloc = Some(64 * 1024 * 1024);
    reader.limits(limits);
    reader.decode().map_err(|_| {
        ApiError::new(
            400,
            "invalid-upload",
            "Invalid or oversized screenshot PNG.",
        )
    })?;
    Ok(bytes)
}

fn interruptible<'a, T>(
    cancel: &'a CallbackCancel,
    pending: impl Future<Output = Result<T, ApiError>> + Send + 'a,
) -> vis_gateway_core::ports::BoxFuture<'a, Result<T, ApiError>> {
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

/// A half-filled handle, or none. The shape only sees a type, so name the fix here.
fn handle_fault(handle: &Handle<'_>) -> Option<ApiError> {
    let missing = match (handle.id.is_empty(), handle.token.is_empty()) {
        (false, false) => return None,
        (true, true) => {
            return Some(refuse(
                "handle",
                "a handle is the object that council.run returned, not a task or session ID",
                "To stop a child by ID use council.cancel(task).",
            ));
        }
        (true, false) => "id",
        (false, true) => "token",
    };
    Some(refuse(
        "handle",
        format!("the handle has no {missing}"),
        "Pass the handle from council.run unchanged: {\"id\", \"token\"}.",
    ))
}

/// `mode` decides how many handles a wait takes; a count alone reads as a broken schema.
fn mode_fault(wait: &TaskWaitRequest) -> Option<ApiError> {
    let count = wait.handles.len();
    (wait.mode == TaskWaitMode::One && count != 1).then(|| {
        refuse(
            "mode",
            format!("mode=\"one\" waits for one handle, {count} given"),
            "Use mode=\"first\" to wait on several handles.",
        )
    })
}

fn failed() -> ApiError {
    ApiError::new(500, "tool-failed", "The session service did not complete.")
}

async fn wait_tasks(
    request: Request<'_>,
    sid: &str,
    activation: &str,
    handles: &TaskHandles,
    args: Object,
) -> Result<Output, ApiError> {
    let args = Value::Object(args);
    let asked = TaskWaitRequest::deserialize(&args);
    if let Some(fault) = asked.as_ref().ok().and_then(mode_fault) {
        return Err(fault);
    }
    require_shape(Definition::TaskWait, &args)?;
    let TaskWaitRequest {
        handles: owned,
        timeout,
        mode,
    } = asked.map_err(|_| invalid())?;
    let timeout = timeout.into_value().map_or(Ok(WAIT_MAX), |seconds| {
        Duration::try_from_secs_f64(seconds).map_err(|_| invalid())
    })?;
    let end = Instant::now().checked_add(timeout).ok_or_else(invalid)?;
    let mut ids = Vec::with_capacity(owned.len());
    for (index, handle) in owned.iter().enumerate() {
        if !handles.owns(handle) {
            return Err(lost_handle(request.gw, sid, handle, index).await);
        }
        ids.push(handle.id.as_str());
    }
    let request = &request;
    let ids = &ids;
    let wait = |pick: Vec<u64>| async move {
        let ids = (0..).zip(ids).filter(|(index, _)| pick.contains(index));
        let ids: Vec<&str> = ids.map(|(_, id)| *id).collect();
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
    let every = (0..).zip(ids).map(|(index, _)| index).collect();
    let waited = match mode {
        TaskWaitMode::All => wait_all(every, wait).await?,
        TaskWaitMode::One | TaskWaitMode::First => wait(every).await?,
    };
    Frame::of(request.reply).write(&waited)
}

/// Wait until every task ends. An open child question, a timeout or new
/// input returns at once with what has ended so far, in handle order.
async fn wait_all<F, Fut>(every: Vec<u64>, wait: F) -> Result<TaskWaitReply, ApiError>
where
    F: Fn(Vec<u64>) -> Fut,
    Fut: Future<Output = Result<TaskWaitReply, ApiError>>,
{
    let mut tasks: Vec<(u64, Option<TaskOutcome>)> =
        every.into_iter().map(|index| (index, None)).collect();
    loop {
        let mut open: Vec<_> = tasks.iter_mut().filter(|(_, end)| end.is_none()).collect();
        if open.is_empty() {
            break;
        }
        let reply = wait(open.iter().map(|(index, _)| *index).collect()).await?;
        let is_asking = |outcome: &TaskOutcome| outcome.state == OutcomeState::Detached;
        let is_over = reply.done.is_empty() || reply.outcomes.iter().any(is_asking);
        // The answer counts the tasks of this wait alone.
        let mut ended: BTreeMap<u64, _> = reply.done.into_iter().zip(reply.outcomes).collect();
        for (at, (_, end)) in (0..).zip(&mut open) {
            *end = ended.remove(&at);
        }
        if !ended.is_empty() {
            return Err(failed());
        }
        if is_over {
            break;
        }
    }
    let mut waited = TaskWaitReply {
        done: Vec::new(),
        pending: Vec::new(),
        outcomes: Vec::new(),
    };
    for (index, end) in tasks {
        if let Some(outcome) = end {
            waited.done.push(index);
            waited.outcomes.push(outcome);
        } else {
            waited.pending.push(index);
        }
    }
    Ok(waited)
}

async fn task_operation(
    request: Request<'_>,
    sid: &str,
    activation: &str,
    handles: &TaskHandles,
    args: Object,
) -> Result<Output, ApiError> {
    let frame = Frame::of(request.reply);
    let Held { handle } = foreign::view(&args);
    if let Some(fault) = handle_fault(&handle) {
        return Err(fault);
    }
    let TaskOperationRequest { handle, operation } = checked(Definition::TaskOperation, args)?;
    if !handles.owns(&handle) {
        let turn = ended_turn(request.gw, sid, &handle).await;
        return Err(turn.map_or_else(task_not_found, |turn| task_ended_with(&turn)));
    }
    let (gw, id) = (request.gw, &handle.id);
    match operation {
        TaskOperation::Cancel => frame.write(&agents::cancel_task(gw, sid, activation, id).await?),
        TaskOperation::Snapshot => {
            let look = agents::GuestTask::Inspect;
            frame.write(&agents::guest_task(gw, sid, activation, id, look).await?)
        }
    }
}

fn task_not_found() -> ApiError {
    ApiError::new(404, "task-not-found", "This session does not own the Task.")
}

/// The cancelled leader turn that took this handle with it, if any.
async fn ended_turn(gw: &Gateway, sid: &str, handle: &TaskHandle) -> Option<String> {
    let id = task(&handle.id)?;
    agents::cancelled_turn(gw, sid, id).await.ok().flatten()
}

async fn lost_handle(gw: &Gateway, sid: &str, handle: &TaskHandle, index: usize) -> ApiError {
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

/// The arguments of a service as their type, after the contract checked them.
fn checked<T: serde::de::DeserializeOwned>(
    definition: Definition,
    args: Object,
) -> Result<T, ApiError> {
    let args = Value::Object(args);
    require_shape(definition, &args)?;
    serde_json::from_value(args).map_err(|_| invalid())
}

/// Refuses `value` with the contract fault lines, so the caller sees which field broke.
fn require_shape(definition: Definition, value: &Value) -> Result<(), ApiError> {
    let problems = definition.problems(value).map_err(|_| failed())?;
    if problems.is_empty() {
        return Ok(());
    }
    Err(ApiError::new(
        400,
        "invalid-arguments",
        format!("Invalid session service arguments: {}", problems.join("; ")),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_contract::council::CouncilReadiness;
    use vis_contract::services::TaskValue;

    fn refusal(args: Value) -> String {
        let error = require_shape(Definition::TaskWait, &args).unwrap_err();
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
        let fault = |args: Value| {
            let asked = serde_json::from_value(args).ok();
            asked.as_ref().and_then(mode_fault).map(message)
        };
        let several = [handle("a18"), handle("a19"), handle("a20")];
        let text = fault(json!({"handles": several, "mode": "one"})).unwrap();
        assert!(text.contains("/mode"), "{text}");
        assert!(
            text.contains("3 given") && text.contains("mode=\"first\""),
            "{text}"
        );
        assert_eq!(
            fault(json!({"handles": [handle("a18")], "mode": "one"})),
            None
        );
        assert_eq!(fault(json!({"handles": several, "mode": "first"})), None);
        // The shape refuses a mode that is not text.
        assert_eq!(fault(json!({"handles": several, "mode": 1})), None);
    }

    #[test]
    fn a_task_operation_names_a_handle_that_is_an_id_or_has_no_token() {
        let fault = |handle: Value| {
            let body = json!({"handle": handle, "operation": "snapshot"});
            let Held { handle } = foreign::view(&body);
            handle_fault(&handle).map(message)
        };
        let id = fault(json!("a18")).unwrap();
        assert!(
            id.contains("/handle") && id.contains("council.cancel(task)"),
            "{id}"
        );
        let partial = fault(json!({"id": "a1"})).unwrap();
        assert!(partial.contains("no token"), "{partial}");
        assert_eq!(fault(handle("a1")), None, "a full handle passes");
    }

    /// The tasks that each wait call asked for.
    type Picks = Arc<Lock<Vec<Vec<u64>>>>;

    /// A wait that answers each call with the next scripted reply.
    fn scripted(
        replies: Vec<TaskWaitReply>,
    ) -> (
        Picks,
        impl Fn(Vec<u64>) -> std::future::Ready<Result<TaskWaitReply, ApiError>>,
    ) {
        let seen = Arc::new(Lock::new(Vec::new()));
        let replies = Lock::new(replies.into_iter());
        let log = seen.clone();
        let wait = move |pick: Vec<u64>| {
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

    fn waited(done: &[u64], pending: &[u64], outcomes: Vec<TaskOutcome>) -> TaskWaitReply {
        TaskWaitReply {
            done: done.to_vec(),
            pending: pending.to_vec(),
            outcomes,
        }
    }

    /// The end of a watch, with a cursor to tell it from another one.
    fn ready(cursor: &str) -> TaskOutcome {
        let value = CouncilReadiness {
            cursor: cursor.into(),
            pings: vec![],
            requests: vec![],
        };
        TaskOutcome {
            value: Some(TaskValue::CouncilReadiness(Box::new(value))),
            ..TaskOutcome::new(OutcomeState::Done)
        }
    }

    #[test]
    fn mode_all_waits_for_every_task_and_keeps_handle_order() {
        let (seen, wait) = scripted(vec![
            waited(&[1], &[0, 2], vec![ready("b")]),
            waited(
                &[0, 1],
                &[],
                vec![ready("a"), TaskOutcome::new(OutcomeState::Cancelled)],
            ),
        ]);
        let reply = json!(block_on(wait_all(vec![0, 1, 2], wait)).unwrap());
        assert_eq!(*seen.lock(), vec![vec![0, 1, 2], vec![0, 2]]);
        assert_eq!(reply["done"], json!([0, 1, 2]));
        assert_eq!(reply["pending"], json!([]));
        assert_eq!(
            reply["outcomes"],
            json!([ready("a"), ready("b"), {"state":"cancelled"}])
        );
        assert!(require_shape(Definition::TaskWaitReply, &reply).is_ok());
    }

    #[test]
    fn mode_all_returns_at_once_on_a_question_or_a_timeout() {
        let detached = || waited(&[0], &[1], vec![TaskOutcome::new(OutcomeState::Detached)]);
        let (seen, wait) = scripted(vec![detached()]);
        assert_eq!(block_on(wait_all(vec![0, 1], wait)).unwrap(), detached());
        assert_eq!(seen.lock().len(), 1);
        let (_, wait) = scripted(vec![waited(&[], &[0, 1], vec![])]);
        let reply = block_on(wait_all(vec![0, 1], wait)).unwrap();
        assert_eq!(reply, waited(&[], &[0, 1], vec![]));
    }

    #[test]
    fn a_handle_this_session_does_not_own_names_its_index() {
        let text = message(task_not_owned(2));
        assert!(text.contains("/handles/2"), "{text}");
        assert!(text.contains("council.run"), "{text}");
    }

    #[test]
    fn a_refused_task_wait_names_the_field_and_its_bound() {
        let one = json!({"id": "a18", "token": "t"});
        let ok = json!({"handles": [one], "mode": "one", "timeout": 1_800});
        assert!(require_shape(Definition::TaskWait, &ok).is_ok());
        let all = json!({"handles": [one, handle("a19")], "mode": "all", "timeout": 2.5});
        assert!(require_shape(Definition::TaskWait, &all).is_ok());
        let long = refusal(json!({"handles": [one], "mode": "one", "timeout": 3_600}));
        assert!(long.contains("/timeout") && long.contains("1800"), "{long}");
        let bare = refusal(json!({"handles": ["a18"], "mode": "one"}));
        assert!(bare.contains("/handles/0"), "{bare}");
        // The contract holds the count of a one-handle wait, under the gate of its mode.
        let several = refusal(json!({"handles": [handle("a18"), handle("a19")], "mode": "one"}));
        assert!(several.contains("/handles"), "{several}");
    }
}
