//! Request facts shared by stateless transports.

use super::{
    Rpc,
    features::{self, Features},
    invalid, limit,
};
use serde_json::{Map, Value, json};
use std::{collections::BTreeSet, sync::Arc};
use vis_gateway_core::{
    ApiError,
    mcp::{CallInput, fault},
    ports::{Clock, Spawner},
};

pub(super) const VERSION: &str = "2026-07-28";
pub(super) const DISCOVER: &str = "server/discover";

pub(super) fn supported(info: &Value) -> bool {
    info["supportedVersions"]
        .as_array()
        .is_some_and(|versions| versions.iter().any(|v| v == VERSION))
}

pub(super) fn annotate(mut params: Value, features: &Features) -> Result<Value, ApiError> {
    if params.is_null() {
        params = json!({});
    }
    let mut meta = params["_meta"].as_object().cloned().unwrap_or_default();
    meta.insert(
        "io.modelcontextprotocol/protocolVersion".into(),
        VERSION.into(),
    );
    let mut capabilities = features.capabilities();
    if let Some(fields) = capabilities.as_object_mut() {
        fields.insert(
            "extensions".into(),
            json!({"io.modelcontextprotocol/tasks":{}}),
        );
    }
    meta.insert(
        "io.modelcontextprotocol/clientCapabilities".into(),
        capabilities,
    );
    meta.insert(
        "io.modelcontextprotocol/clientInfo".into(),
        json!({"name":"vis","version":"0.1.0"}),
    );
    params
        .as_object_mut()
        .ok_or_else(invalid)?
        .insert("_meta".into(), Value::Object(meta));
    Ok(params)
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
        method: &str,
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
            if result["resultType"] != "input_required" {
                break result;
            }
            let responses = input.answers(&result, &BTreeSet::new()).await?;
            if responses.is_empty() {
                return Err(invalid());
            }
            sent = params.clone();
            if sent.is_null() {
                sent = json!({});
            }
            let fields = sent.as_object_mut().ok_or_else(invalid)?;
            fields.insert("inputResponses".into(), Value::Object(responses));
            if let Some(state) = result.get("requestState") {
                fields.insert("requestState".into(), state.clone());
            }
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
        mut task: Value,
        cancel: &mut Cancel<'_>,
        input: &mut Input<'_>,
    ) -> Result<Value, ApiError> {
        match task["resultType"].as_str() {
            None if task["resultType"].is_null() => return Ok(task),
            Some("complete") => return Ok(task),
            Some("task") => (),
            _ => {
                return Err(fault(
                    400,
                    "mcp/protocol",
                    "MCP result needs an unsupported input or result type.",
                ));
            }
        }
        let id = task["taskId"]
            .as_str()
            .filter(|id| !id.is_empty())
            .ok_or_else(invalid)?
            .to_owned();
        cancel.task_id = Some(id.clone());
        let mut answered = BTreeSet::new();
        for count in 0..=1024 {
            let mut wait = true;
            match task["status"].as_str() {
                Some("completed") => {
                    let result = task["result"].take();
                    return result.is_object().then_some(result).ok_or_else(invalid);
                }
                Some("failed") => {
                    let error = fault(400, "mcp/rpc-error", "MCP server refused the request");
                    return Err(match task["error"]["code"].as_i64() {
                        Some(code) => error.extra("rpc_code", code),
                        None => error,
                    });
                }
                Some("cancelled") => {
                    return Err(fault(400, "mcp/task-cancelled", "MCP task was cancelled."));
                }
                Some("input_required") if count < 1024 => {
                    let responses = input.answers(&task, &answered).await?;
                    if !responses.is_empty() {
                        answered.extend(responses.keys().cloned());
                        rpc.send(
                            "tasks/update",
                            json!({"taskId":id,"inputResponses":responses}),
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
            let interval = task["pollIntervalMs"]
                .as_f64()
                .map_or(1000, |ms| ms.clamp(100.0, 60_000.0) as u64);
            if wait {
                self.clock.sleep(interval).await;
            }
            task = rpc.send("tasks/get", json!({"taskId":id}), true).await?;
            if task["taskId"] != id {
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
        result: &Value,
        answered: &BTreeSet<String>,
    ) -> Result<Map<String, Value>, ApiError> {
        let mut responses = Map::new();
        let Some(requests) = result["inputRequests"].as_object() else {
            return Ok(responses);
        };
        // Check the whole batch before opening any form.
        let requests: Vec<_> = requests
            .iter()
            .filter(|(id, _)| !answered.contains(*id))
            .collect();
        self.left = self.left.checked_sub(requests.len()).ok_or_else(limit)?;
        if requests.iter().any(|(_, request)| {
            !request
                .get("method")
                .and_then(Value::as_str)
                .is_some_and(|method| self.features.declares(method))
        }) {
            return Err(fault(
                400,
                "mcp/protocol",
                "MCP server requested an undeclared input.",
            ));
        }
        for (id, request) in requests {
            let params = &request["params"];
            match request.get("method").and_then(Value::as_str) {
                Some(features::ROOTS) => {
                    let roots = self.features.read_roots().ok_or_else(invalid)?;
                    responses.insert(id.clone(), roots);
                    continue;
                }
                Some(features::SAMPLING) => {
                    responses.insert(id.clone(), self.sample(params).await?);
                    continue;
                }
                _ => (),
            }
            let answer = match self.port {
                Some(port)
                    if params.is_object()
                        && matches!(params["mode"].as_str(), None | Some("form")) =>
                {
                    port.form(params.clone()).await?
                }
                _ => Value::Null,
            };
            let reply = match answer["action"].as_str() {
                Some("accept") if answer["content"].is_object() => {
                    json!({"action":"accept","content":answer["content"]})
                }
                Some("decline") => json!({"action":"decline"}),
                _ => json!({"action":"cancel"}),
            };
            responses.insert(id.clone(), reply);
        }
        Ok(responses)
    }
}

impl Input<'_> {
    /// A refused sampling request has no result in this protocol, so it ends
    /// the call.
    async fn sample(&self, params: &Value) -> Result<Value, ApiError> {
        let result = match self.port {
            Some(port) if params.is_object() => port.sample(params.clone()).await?,
            _ => Value::Null,
        };
        if result.is_object() {
            Ok(result)
        } else {
            Err(fault(
                400,
                "mcp/input-refused",
                "MCP server asked for a model answer, and the person refused it.",
            ))
        }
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
                let _ = rpc.send("tasks/cancel", json!({"taskId":id}), true).await;
            }));
        }
    }
}

pub(super) fn probe_fallback(error: &ApiError) -> bool {
    let envelope = error.envelope();
    let error = &envelope["error"];
    match error["upstream_status"].as_u64() {
        Some(401 | 403 | 407 | 429) => return false,
        Some(400..=499) => return true,
        _ => (),
    }
    match error["rpc_code"].as_i64() {
        Some(-32022..=-32020) => false,
        Some(_) => true,
        None => matches!(
            error["type"].as_str(),
            Some("timeout" | "rpc-invalid-response")
        ),
    }
}
