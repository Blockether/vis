//! Request facts shared by stateless transports.

use super::{
    Cause, Info, Rpc,
    features::{self, Capabilities, ClientInfo, Extensions, Features, Given},
    invalid, limit,
};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::Arc,
};
use vis_contract::{
    foreign::{self, fields, filled, given, integer, number, object, word},
    mcp::McpMethod,
};
use vis_gateway_core::{
    ApiError,
    mcp::{CallInput, FormAnswer, Sampled, fault, rpc::Empty},
    ports::{Clock, Spawner},
};

pub(super) const VERSION: &str = "2026-07-28";

pub(super) fn supported(info: &Info) -> bool {
    info.supported_versions.iter().any(|v| v == VERSION)
}

/// The parameters of a call. Null is a call without parameters.
fn parameters(params: Value) -> Result<Map<String, Value>, ApiError> {
    if params.is_null() {
        return Ok(Map::new());
    }
    let Value::Object(fields) = params else {
        return Err(invalid());
    };
    Ok(fields)
}

/// The parameters of a request as the caller gives them.
#[derive(Deserialize)]
struct Asked {
    #[serde(rename = "_meta", default, deserialize_with = "fields")]
    meta: Option<Map<String, Value>>,
    #[serde(flatten)]
    params: Map<String, Value>,
}

/// The parameters of a request, with what a stateless server has to know about the client.
#[derive(Serialize)]
struct Annotated {
    #[serde(flatten)]
    params: Map<String, Value>,
    #[serde(rename = "_meta")]
    meta: Meta,
}

/// The words of the caller, then those of Vis. A word of Vis replaces the same word of the caller.
#[derive(Serialize)]
struct Meta {
    #[serde(flatten)]
    caller: Map<String, Value>,
    #[serde(rename = "io.modelcontextprotocol/protocolVersion")]
    protocol_version: &'static str,
    #[serde(rename = "io.modelcontextprotocol/clientCapabilities")]
    capabilities: Capabilities,
    #[serde(rename = "io.modelcontextprotocol/clientInfo")]
    client: ClientInfo,
}

pub(super) fn annotate(params: Value, features: &Features) -> Result<Value, ApiError> {
    let mut capabilities = features.capabilities();
    capabilities.extensions = Some(Extensions { tasks: Empty {} });
    let asked = Value::Object(parameters(params)?);
    let Asked { meta, params } = Asked::deserialize(asked).map_err(|_| invalid())?;
    Ok(json!(Annotated {
        params,
        meta: Meta {
            caller: meta.unwrap_or_default(),
            protocol_version: VERSION,
            capabilities,
            client: features::CLIENT,
        },
    }))
}

/// The parameters of a call that goes on with the answers of the person.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Resumed {
    #[serde(flatten)]
    params: Map<String, Value>,
    input_responses: Responses,
    #[serde(skip_serializing_if = "Option::is_none")]
    request_state: Option<Value>,
}

/// The parts of a result that say how the call goes on.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Step {
    result_type: Option<Value>,
    #[serde(deserialize_with = "fields")]
    input_requests: Option<Map<String, Value>>,
    #[serde(deserialize_with = "given")]
    request_state: Option<Value>,
}

/// A call that the server runs as a task.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Task {
    #[serde(deserialize_with = "filled")]
    task_id: Option<String>,
    #[serde(deserialize_with = "filled")]
    status: Option<String>,
    #[serde(deserialize_with = "fields")]
    result: Option<Map<String, Value>>,
    #[serde(deserialize_with = "object")]
    error: TaskError,
    #[serde(deserialize_with = "number")]
    poll_interval_ms: Option<f64>,
    #[serde(deserialize_with = "fields")]
    input_requests: Option<Map<String, Value>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct TaskError {
    #[serde(deserialize_with = "integer")]
    code: Option<i64>,
}

/// The answers to the inputs that a server asks for, by the names that it gave them.
type Responses = BTreeMap<String, Given>;

/// The parameters of `tasks/get` and `tasks/cancel`.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct TaskRef<'a> {
    task_id: &'a str,
}

/// The parameters of `tasks/update`.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct TaskUpdate<'a> {
    task_id: &'a str,
    input_responses: Responses,
}

/// One input that a server asks for.
#[derive(Default, Deserialize)]
#[serde(default)]
struct InputRequest {
    #[serde(deserialize_with = "method")]
    method: Option<McpMethod>,
    params: Value,
}

fn method<'de, D: Deserializer<'de>>(from: D) -> Result<Option<McpMethod>, D::Error> {
    Ok(word(from)?.and_then(|word| McpMethod::from_wire(&word)))
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Form {
    #[serde(deserialize_with = "filled")]
    mode: Option<String>,
}

pub(super) struct Client {
    clock: Arc<dyn Clock>,
    spawner: Option<Arc<dyn Spawner>>,
}

impl Client {
    pub(super) fn new(clock: Arc<dyn Clock>, spawner: Option<Arc<dyn Spawner>>) -> Self {
        Self { clock, spawner }
    }

    pub(super) async fn call(
        &self,
        rpc: &Arc<dyn Rpc>,
        method: McpMethod,
        params: Value,
        input: Option<&dyn CallInput>,
    ) -> Result<Value, ApiError> {
        let mut sent = params.clone();
        let mut input = Input {
            port: input,
            features: rpc.features(),
            left: 32,
        };
        let task = loop {
            let result = rpc.send(method, sent, true).await?;
            let step: Step = foreign::view(&result);
            match step.result_type.as_ref().map(Value::as_str) {
                None | Some(Some("complete")) => return Ok(result),
                Some(Some("task")) => break foreign::view(result),
                Some(Some("input_required")) => (),
                Some(_) => {
                    return Err(fault(
                        400,
                        "mcp/protocol",
                        "MCP result needs an unsupported input or result type.",
                    ));
                }
            }
            let responses = input.answers(step.input_requests, &BTreeSet::new()).await?;
            if responses.is_empty() {
                return Err(invalid());
            }
            sent = json!(Resumed {
                params: parameters(params.clone())?,
                input_responses: responses,
                request_state: step.request_state,
            });
        };
        let mut cancel = Cancel {
            rpc,
            spawner: self.spawner.as_deref(),
            task_id: None,
        };
        let result = self
            .complete(rpc.as_ref(), task, &mut cancel, &mut input)
            .await;
        cancel.task_id = None;
        result
    }

    async fn complete(
        &self,
        rpc: &dyn Rpc,
        mut task: Task,
        cancel: &mut Cancel<'_>,
        input: &mut Input<'_>,
    ) -> Result<Value, ApiError> {
        let id = task.task_id.clone().ok_or_else(invalid)?;
        cancel.task_id = Some(id.clone());
        let mut answered = BTreeSet::new();
        for count in 0..=1024 {
            let mut wait = true;
            match task.status.as_deref() {
                Some("completed") => {
                    return task.result.map(Value::Object).ok_or_else(invalid);
                }
                Some("failed") => {
                    let error = fault(400, "mcp/rpc-error", "MCP server refused the request");
                    return Err(match task.error.code {
                        Some(code) => error.extra("rpc_code", code),
                        None => error,
                    });
                }
                Some("cancelled") => {
                    return Err(fault(400, "mcp/task-cancelled", "MCP task was cancelled."));
                }
                Some("input_required") if count < 1024 => {
                    let responses = input.answers(task.input_requests, &answered).await?;
                    if !responses.is_empty() {
                        answered.extend(responses.keys().cloned());
                        rpc.send(
                            McpMethod::UpdateTask,
                            json!(TaskUpdate {
                                task_id: &id,
                                input_responses: responses,
                            }),
                            true,
                        )
                        .await?;
                        wait = false;
                    }
                }
                Some("input_required" | "working") => (),
                _ => return Err(invalid()),
            }
            if count == 1024 {
                break;
            }
            let interval = task.poll_interval_ms;
            let interval = interval.map_or(1000, |ms| ms.clamp(100.0, 60_000.0) as u64);
            if wait {
                self.clock.sleep(interval).await;
            }
            let result = rpc
                .send(McpMethod::GetTask, json!(TaskRef { task_id: &id }), true)
                .await?;
            task = foreign::view(result);
            if task.task_id.as_ref() != Some(&id) {
                return Err(invalid());
            }
        }
        Err(limit())
    }
}

struct Input<'a> {
    port: Option<&'a dyn CallInput>,
    features: &'a Features,
    left: usize,
}

impl Input<'_> {
    async fn answers(
        &mut self,
        requests: Option<Map<String, Value>>,
        answered: &BTreeSet<String>,
    ) -> Result<Responses, ApiError> {
        let mut responses = Responses::new();
        // Check the whole batch before opening any form.
        let requests = requests.into_iter().flatten();
        let requests: Vec<(String, InputRequest)> = requests
            .filter(|(id, _)| !answered.contains(id))
            .map(|(id, request)| (id, foreign::view(request)))
            .collect();
        self.left = self.left.checked_sub(requests.len()).ok_or_else(limit)?;
        if !requests.iter().all(|(_, request)| {
            let method = request.method;
            method.is_some_and(|method| self.features.declares(method))
        }) {
            return Err(fault(
                400,
                "mcp/protocol",
                "MCP server requested an undeclared input.",
            ));
        }
        for (id, InputRequest { method, params }) in requests {
            let reply = match method {
                Some(McpMethod::ListRoots) => self.features.read_roots().ok_or_else(invalid)?,
                Some(McpMethod::CreateMessage) => Given::Sampled(self.sample(params).await?),
                _ => Given::Form(self.form(params).await?),
            };
            responses.insert(id, reply);
        }
        Ok(responses)
    }

    /// The answer of the person to a form. An input of another mode is not possible here.
    async fn form(&self, params: Value) -> Result<FormAnswer, ApiError> {
        let mode = foreign::view::<Form>(&params).mode;
        let is_form = params.is_object() && mode.is_none_or(|mode| mode == "form");
        match self.port {
            Some(port) if is_form => port.form(params).await,
            _ => Ok(FormAnswer::Cancel),
        }
    }
}

impl Input<'_> {
    /// A refused sampling request has no result in this protocol, so it ends
    /// the call.
    async fn sample(&self, params: Value) -> Result<Sampled, ApiError> {
        let sampled = match self.port {
            Some(port) if params.is_object() => port.sample(params).await?,
            _ => None,
        };
        sampled.ok_or_else(|| {
            fault(
                400,
                "mcp/input-refused",
                "MCP server asked for a model answer, and the person refused it.",
            )
        })
    }
}

struct Cancel<'a> {
    rpc: &'a Arc<dyn Rpc>,
    spawner: Option<&'a dyn Spawner>,
    task_id: Option<String>,
}

impl Drop for Cancel<'_> {
    fn drop(&mut self) {
        if let Some((spawner, id)) = self.spawner.zip(self.task_id.take()) {
            let rpc = self.rpc.clone();
            spawner.spawn(Box::pin(async move {
                let _ = rpc
                    .send(McpMethod::CancelTask, json!(TaskRef { task_id: &id }), true)
                    .await;
            }));
        }
    }
}

pub(super) fn probe_fallback(error: &ApiError) -> bool {
    let cause = Cause::of(error);
    match cause.upstream_status {
        Some(401 | 403 | 407 | 429) => return false,
        Some(400..=499) => return true,
        _ => (),
    }
    match cause.rpc_code {
        Some(-32022..=-32020) => false,
        Some(_) => true,
        None => matches!(
            cause.kind.as_deref(),
            Some("timeout" | "rpc-invalid-response")
        ),
    }
}
