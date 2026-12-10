use super::*;
use std::{num::NonZeroU64, time::Instant};
use vis_core::views::Owner;
use vis_guest::native::{session_arguments, session_result};

const WAIT_MAX: Duration = Duration::from_secs(1_800);
const POLL: Duration = Duration::from_millis(50);

impl Services {
    pub(super) async fn invoke(
        &self,
        call: Invoke,
        reply: &dyn Reply,
        cancel: &Cancellation,
    ) -> Answer {
        let Invoke {
            ticket,
            id,
            tool,
            args,
        } = call;
        let (scope, gw) = self.authorize(ticket, &tool).await?;
        scope.catalog.admit(&tool, &args)?;
        if !reply.live() || cancel.flag.is_cancelled() {
            return Err(stale());
        }
        if crate::host::input::claims(&tool) {
            let body = crate::host::input::package_request(named(args))?;
            return gw
                .views()
                .ask_input_observed(
                    self.dispatch.gw.clone(),
                    &self.dispatch.sid,
                    Owner::Guest,
                    body,
                    Box::pin(cancel.wait()),
                    Box::new(|waiting| reply.waiting(waiting)),
                )
                .await;
        }
        let service = Request {
            scope: &scope,
            gw: &gw,
            id,
            cancel,
            reply,
        };
        // Keep native blocking operations accounted for until their actor
        // returns. Cancelling an invoke is not permission to spawn more work.
        if !is_gateway(&tool, &self.dispatch.bindings)
            && !self
                .dispatch
                .bindings
                .tools
                .iter()
                .any(|row| row.tool == tool)
            && !matches!(
                tool.as_str(),
                "session.task_wait"
                    | "session.task_operation"
                    | "session.app_open"
                    | "session.app_operation"
            )
        {
            return self.route(service, &tool, args).await;
        }
        let pending = self.route(service, &tool, args);
        tokio::select! {
            biased;
            () = cancel.wait() => Err(stale()),
            result = pending => result,
        }
    }

    async fn route(&self, request: Request<'_>, tool: &str, args: Object) -> Answer {
        let sid = &self.dispatch.sid;
        let activation = &self.dispatch.activation;
        let bindings = &self.dispatch.bindings;
        match tool {
            "session.task_wait" => {
                return wait_tasks(request, sid, activation, &bindings.handles, args).await;
            }
            "session.task_operation" => {
                return task_operation(request, sid, activation, &bindings.handles, args).await;
            }
            "session.app_open" | "session.app_operation" => {
                return self.app(request, tool, args).await;
            }
            "session.view_media" => return self.view_media(&request, &Value::Object(args)).await,
            "session.shell_wait" => return self.shell_wait(&request, args).await,
            _ => {}
        }
        if bindings.tools.iter().any(|row| row.tool == tool) {
            if !request
                .gw
                .services()
                .turns
                .active_activation(sid, activation)
            {
                return Err(stale());
            }
            // Client waits are independent and the registry cancels a dropped call.
            return crate::host::extensions::call_observed(
                request.gw,
                bindings.client.as_ref(),
                tool,
                named(args),
                &|waiting| request.reply.waiting(waiting),
            )
            .await;
        }
        if is_gateway(tool, bindings) {
            return self.gateway_call(&request, tool, args).await;
        }
        self.native_call(&request, tool, args).await
    }

    async fn gateway_call(&self, request: &Request<'_>, tool: &str, mut args: Object) -> Answer {
        let Dispatch {
            sid,
            activation,
            bindings,
            ..
        } = &self.dispatch;
        let _nested = bindings
            .installed
            .as_ref()
            .is_some_and(|ext| ext.contains(tool))
            .then(|| self.extension.admit("installed-extension"))
            .transpose()?;
        let _fold = if tool == PACKAGE_FOLD {
            Some(self.dispatch.fold.lock().await)
        } else {
            None
        };
        self.scope.get(request.scope.ticket)?;
        if tool == "council.run"
            && let Some(tasks) = args.get_mut("tasks")
        {
            wrap_child_handles(tasks);
        }
        let response = dispatch(
            request.gw,
            sid,
            activation,
            tool,
            named(args),
            bindings,
            Control {
                cancel: &request.cancel.flag,
                waiting: &|waiting| request.reply.waiting(waiting),
            },
        )
        .await?;
        task_reply(tool, response)
    }

    async fn native_call(&self, request: &Request<'_>, tool: &str, args: Object) -> Answer {
        let _ordered = match tool {
            "session.shell" | "session.shell_operation" | "session.shell_wait" => {
                Some(self.shell_ops.lock().await)
            }
            _ if native_reads(tool) => None,
            _ => Some(self.file_writes.lock().await),
        };
        self.scope.get(request.scope.ticket)?;
        if request.cancel.flag.is_cancelled() {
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
                "Open apps through session.app_open.",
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
        let cancel = request.cancel.flag.clone();
        let result = tokio::task::spawn_blocking(move || native.call(req, cancel))
            .await
            .map_err(|_| failed())?
            .map_err(|_| failed())?;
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

    async fn shell_wait(&self, request: &Request<'_>, mut args: Object) -> Answer {
        let timeout = args.insert("timeout".into(), json!(0)).unwrap_or_default();
        let timeout = if timeout.is_null() {
            Duration::ZERO
        } else {
            let seconds = timeout
                .as_f64()
                .filter(|n| (0.0..=WAIT_MAX.as_secs_f64()).contains(n))
                .ok_or_else(invalid)?;
            Duration::from_secs_f64(seconds)
        };
        let deadline = Instant::now().checked_add(timeout).ok_or_else(invalid)?;
        loop {
            // A zero-time observation validates the handle under the shell
            // actor's authority. Never park while queued on that actor.
            request.reply.waiting(false);
            let result = self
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
                () = request.cancel.wait() => return Err(stale()),
                () = tokio::time::sleep(POLL.min(deadline.saturating_duration_since(Instant::now()))) => {},
            }
        }
    }

    async fn view_media(&self, request: &Request<'_>, args: &Value) -> Answer {
        require_shape("view_media_request", args)?;
        let op = args
            .get("operation")
            .and_then(Value::as_str)
            .ok_or_else(invalid)?;
        let (mut body, path) = media_input(args.get("request").ok_or_else(invalid)?)?;
        let attachment = if let Some(path) = path {
            let row = self
                .native_call(
                    request,
                    "session.attach",
                    object(json!({
                        "source":path,"options":{"audience":"user"}
                    }))?,
                )
                .await?;
            let record = row.get("value").ok_or_else(failed)?;
            let id = record
                .get("id")
                .and_then(Value::as_str)
                .ok_or_else(failed)?;
            if record
                .get("size")
                .and_then(Value::as_u64)
                .is_none_or(|size| size > 700_000)
            {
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
                    object(json!({"target":id}))?,
                )
                .await?;
            body.insert("data".into(), json!({"__vis_bytes__":data}));
            Some(id.to_owned())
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

    async fn app(&self, request: Request<'_>, tool: &str, args: Object) -> Answer {
        let watch = args
            .get("operation")
            .is_some_and(|op| op == "watch" || op == "events");
        let _ordered = if watch {
            None
        } else {
            Some(self.app_writes.lock().await)
        };
        self.scope.get(request.scope.ticket)?;
        let views = request.gw.views();
        let sid = &self.dispatch.sid;
        if tool == "session.app_open" {
            let view = args.get("view").cloned().ok_or_else(invalid)?;
            return views
                .guest_app_open(request.gw, sid, &self.view_owner, view)
                .await;
        }
        let body = Value::Object(args);
        require_shape("app_operation_request", &body)?;
        let result = views
            .guest_app_operation(request.gw, sid, &self.view_owner, body, &|waiting| {
                request.reply.waiting(waiting)
            })
            .await?;
        let definition = if result.get("events").is_some() {
            "app_events_reply"
        } else {
            "app_write_reply"
        };
        response_shape(definition, result)
    }
}

struct Request<'a> {
    scope: &'a EvalScope,
    gw: &'a Rc<Gateway>,
    id: u64,
    cancel: &'a Cancellation,
    reply: &'a dyn Reply,
}

// Reuse the legacy ownership check without exposing its wrapper markers.
fn wrap_child_handles(tasks: &mut Value) {
    fn wrap(value: &mut Value) {
        if matches!(shape("handle", value), Ok(true)) {
            *value = json!({"__vis_handle__":value.take()});
        }
    }
    let one = |spec: &mut Value| {
        if let Some(child) = spec.get_mut("child") {
            wrap(child);
        }
        if let Some(after) = spec.get_mut("after").and_then(Value::as_array_mut) {
            after.iter_mut().for_each(wrap);
        }
    };
    if let Some(rows) = tasks.as_array_mut() {
        rows.iter_mut().for_each(one);
    } else {
        one(tasks);
    }
}

fn task_reply(tool: &str, result: Value) -> Answer {
    let handle = |row: &Value| {
        response_shape(
            "handle",
            json!({"id":row.get("id"),"token":row.get("restore_key")}),
        )
    };
    match tool {
        "council.run" => result
            .get("__vis_subagent_tasks__")
            .and_then(Value::as_array)
            .ok_or_else(failed)?
            .iter()
            .map(handle)
            .collect::<Result<Vec<_>, _>>()
            .map(Value::Array),
        "council.changed" => handle(result.get("__vis_host_task__").ok_or_else(failed)?),
        _ => Ok(result),
    }
}

fn object(value: Value) -> Result<Object, ApiError> {
    let Value::Object(map) = value else {
        return Err(invalid());
    };
    Ok(map)
}

// The caller has already checked the complete view_media_request schema.
fn media_input(input: &Value) -> Result<(Object, Option<&str>), ApiError> {
    let mut body = input.as_object().cloned().ok_or_else(invalid)?;
    let path = input.get("path").and_then(Value::as_str);
    body.remove("path");
    if let Some(base64) = body.remove("base64") {
        body.insert("data".into(), json!({"__vis_bytes__":base64}));
    }
    Ok((body, path))
}

pub(super) fn media_reply(op: &str, body: &Value) -> Answer {
    let fields = crate::host::extensions::ui_media_fields(op, body)
        .map_err(|message| ApiError::new(400, "invalid-media", message))?;
    Ok(json!({"fields":fields}))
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
        GOAL | PACKAGE_FOLD | PACKAGE_MCP_CALL | tasks::DOOR | history::TOOL
    ) || council_call(tool, bindings.council, bindings.subagents)
        || bindings
            .installed
            .as_ref()
            .is_some_and(|ext| ext.contains(tool))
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

fn failed() -> ApiError {
    ApiError::new(500, "tool-failed", "The session service did not complete.")
}

async fn wait_tasks(
    request: Request<'_>,
    sid: &str,
    activation: &str,
    handles: &TaskHandles,
    args: Object,
) -> Answer {
    let args = Value::Object(args);
    require_shape("task_wait_request", &args)?;
    let owned = args
        .get("handles")
        .and_then(Value::as_array)
        .ok_or_else(invalid)?;
    let timeout = match args.get("timeout_ms") {
        None | Some(Value::Null) => WAIT_MAX,
        Some(value) => value
            .as_u64()
            .map(Duration::from_millis)
            .filter(|time| *time <= WAIT_MAX)
            .ok_or_else(invalid)?,
    };
    let end = Instant::now().checked_add(timeout).ok_or_else(invalid)?;
    loop {
        let result = task_outcomes(request.gw, sid, activation, handles, owned).await?;
        if result
            .get("done")
            .and_then(Value::as_array)
            .is_some_and(|done| !done.is_empty())
            || Instant::now() >= end
        {
            return response_shape("task_wait_reply", result);
        }
        request.reply.waiting(true);
        tokio::time::sleep(POLL.min(end.saturating_duration_since(Instant::now()))).await;
        request.reply.waiting(false);
    }
}

async fn task_outcomes(
    gw: &Gateway,
    sid: &str,
    activation: &str,
    handles: &TaskHandles,
    owned: &[Value],
) -> Answer {
    let mut done = Vec::new();
    let mut pending = Vec::new();
    let mut results = Vec::new();
    for (index, handle) in owned.iter().enumerate() {
        let saved = handles.resolve(handle);
        let id = saved
            .as_ref()
            .and_then(|row| row.get("id").and_then(task))
            .ok_or_else(task_not_found)?;
        let result = agents::guest_task(gw, sid, activation, id, agents::GuestTask::Await).await?;
        if result.get("state").and_then(Value::as_str) == Some("running") {
            pending.push(index);
        } else {
            done.push(index);
            results.push(result);
        }
    }
    Ok(json!({"done":done,"pending":pending,"outcomes":results}))
}

async fn task_operation(
    request: Request<'_>,
    sid: &str,
    activation: &str,
    handles: &TaskHandles,
    args: Object,
) -> Answer {
    let body = Value::Object(args);
    require_shape("task_operation_request", &body)?;
    let saved = handles
        .resolve(body.get("handle").ok_or_else(invalid)?)
        .ok_or_else(task_not_found)?;
    let id = saved.get("id").and_then(task).ok_or_else(task_not_found)?;
    let gw = request.gw;
    let result = if body.get("operation").and_then(Value::as_str) == Some("cancel") {
        agents::host_call(
            gw,
            sid,
            activation,
            "subagent.cancel",
            json!({"task_id":id}),
        )
        .await?
        .get("cancelled")
        .cloned()
        .ok_or_else(failed)?
    } else {
        let mut status =
            agents::guest_task(gw, sid, activation, id, agents::GuestTask::State).await?;
        let record =
            agents::guest_task(gw, sid, activation, id, agents::GuestTask::Snapshot).await?;
        if let Some(fields) = status.as_object_mut()
            && let Some(value) = record.get("value")
        {
            fields.insert("snapshot".into(), value.clone());
        }
        status
    };
    response_shape("task_operation_reply", result)
}

fn task_not_found() -> ApiError {
    ApiError::new(404, "task-not-found", "This session does not own the Task.")
}

fn shape(def: &str, value: &Value) -> Result<bool, ApiError> {
    crate::host::extensions::contract_problems("session-services", def, value)
        .map(|problems| problems.is_empty())
        .map_err(|_| failed())
}

fn require_shape(def: &str, value: &Value) -> Result<(), ApiError> {
    shape(def, value)?.then_some(()).ok_or_else(invalid)
}

fn response_shape(def: &str, value: Value) -> Answer {
    shape(def, &value)?.then_some(value).ok_or_else(failed)
}
