//! A gateway request that the SDK of a worker sends through the host, and its answer.

use crate::client::refusal;
use serde::{
    Deserialize, Deserializer, Serialize,
    de::{DeserializeOwned, IgnoredAny},
};
use serde_json::{Map, Value};
use vis_codec::wire::canonical_json_str;
use vis_contract::base64::{base64_decode, base64_encode};
use vis_gateway_core::{ApiError, Body, Request, Response, services::ShellCall};

/// A payload of a known shape. Serde also fills a struct from an array: refuse that.
pub(in crate::host::extensions) fn shaped<T: DeserializeOwned>(payload: Value) -> Option<T> {
    payload.is_object().then_some(())?;
    serde_json::from_value(payload).ok()
}

/// A key that a worker can leave out, but not send as null when `T` has none.
pub(super) fn given<'de, T: Deserialize<'de>, D: Deserializer<'de>>(
    from: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(from).map(Some)
}

/// The payload of `gateway-request_service` in `extension-host.json`.
#[derive(Default, Deserialize)]
#[serde(deny_unknown_fields)]
pub(in crate::host::extensions) struct GatewayCall {
    pub method: String,
    pub route: String,
    #[serde(default, deserialize_with = "given")]
    query: Option<String>,
    #[serde(default, deserialize_with = "given")]
    body: Option<Value>,
    #[serde(default, deserialize_with = "given")]
    body_json: Option<String>,
    #[serde(default, deserialize_with = "given")]
    content: Option<String>,
    #[serde(default, deserialize_with = "given")]
    headers: Option<Map<String, Value>>,
}

pub(super) fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Check the SDK request arguments.")
}

pub(super) fn denied() -> ApiError {
    ApiError::new(
        403,
        "permission-denied",
        "The extension may only publish signals or upload to its session through this service.",
    )
}

/// Whether `name` is the first part of a route tail.
fn below(tail: &str, name: &str) -> bool {
    tail.split('/').next() == Some(name)
}

impl GatewayCall {
    pub(crate) fn read(payload: Value) -> Result<Self, ApiError> {
        shaped(payload).ok_or_else(invalid)
    }

    /// The session of a route `/v1/sessions/<session>/<tail>`, and the tail.
    fn in_session(&self) -> Option<(&str, &str)> {
        self.route.strip_prefix("/v1/sessions/")?.split_once('/')
    }

    const fn has_body(&self) -> bool {
        self.body.is_some() || self.body_json.is_some()
    }

    /// No call here takes headers, and only an upload takes content.
    const fn is_plain(&self) -> bool {
        self.content.is_none() && self.headers.is_none()
    }

    /// Run local inference or read the catalogs. Extensions cannot install models.
    pub(super) fn is_inference(&self) -> bool {
        if !self.is_plain() || self.query.is_some() {
            return false;
        }
        match (self.method.as_str(), self.route.as_str()) {
            ("GET", "/v1/decisions/models" | "/v1/generate/models") => !self.has_body(),
            ("POST", "/v1/systemone" | "/v1/generate") => matches!(
                (&self.body, &self.body_json),
                (Some(Value::Object(_)), None) | (None, Some(_))
            ),
            _ => false,
        }
    }

    /// A session Shell route: `/v1/sessions/<sid>/shell[/...]`.
    pub(crate) fn is_shell(&self) -> bool {
        self.in_session()
            .is_some_and(|(_, tail)| below(tail, "shell") || below(tail, "bash"))
    }

    /// A bound extension can read its own session record and public context.
    pub(super) fn is_own_session_read(&self, session: &str) -> bool {
        let route = self.route.strip_prefix("/v1/sessions/");
        let tail = route.and_then(|route| route.strip_prefix(session));
        self.method == "GET"
            && matches!(tail, Some("" | "/context" | "/prompt"))
            && self.is_plain()
            && !self.has_body()
    }

    /// A bound runtime or extension reaches the prompt audit of a session: its own, or the
    /// session that it audits. The route checks which.
    pub(super) fn is_audit(&self) -> bool {
        matches!(self.method.as_str(), "GET" | "POST")
            && self.is_plain()
            && self
                .in_session()
                .is_some_and(|(sid, tail)| !sid.is_empty() && below(tail, "prompt-audit"))
    }

    pub(super) fn is_signal(&self) -> bool {
        self.route == "/v1/events"
    }

    /// The JSON body, if the call has one.
    fn into_body(self) -> Result<Option<Value>, ApiError> {
        match (self.body, self.body_json) {
            (Some(body), _) => Ok(Some(body)),
            (None, Some(raw)) => serde_json::from_str(&raw).map(Some).map_err(|_| invalid()),
            (None, None) => Ok(None),
        }
    }

    /// Read a Shell route of the session that the host bound.
    pub(crate) fn shell(self, sid: &str) -> Result<ShellCall, ApiError> {
        let (session, tail) = self.in_session().ok_or_else(invalid)?;
        if session != sid || sid.is_empty() {
            let message = "Use the extension's bound session.";
            return Err(ApiError::new(403, "forbidden-session", message).public(message));
        }
        let (method, tail) = (self.method.clone(), tail.to_owned());
        let query = self.query.clone().unwrap_or_default();
        ShellCall::route(
            &method,
            &tail,
            |name| ShellCall::query(&query, name),
            || {
                Ok(self
                    .into_body()?
                    .unwrap_or_else(|| Value::Object(Map::new())))
            },
        )
    }

    /// The same call of the bound session, marked as a call of an agent.
    pub(super) fn into_request(mut self, sid: &str) -> Result<Request, ApiError> {
        let mut request = Request::new(&self.method, &self.route);
        if let Some(query) = self.query.take() {
            request.raw_query = Some(query);
        }
        let request = match self.into_body()? {
            Some(body) => request.with_body(vis_codec::json::to_vec(&body).map_err(|_| invalid())?),
            None => request.owned_stdio(),
        };
        Ok(request.with_agent_session(sid))
    }

    /// The body of `events.publish`. The host names the session, not the worker.
    pub(super) fn into_signal(self, session: Option<&str>) -> Result<Value, ApiError> {
        if self.method != "POST" || !self.is_signal() || !self.is_plain() || self.query.is_some() {
            return Err(denied());
        }
        if self.body.is_some() && self.body_json.is_some() {
            return Err(invalid());
        }
        let body = self.into_body()?.ok_or_else(invalid)?;
        let own: OwnSignal = shaped(body).ok_or_else(invalid)?;
        if own
            .session
            .is_some_and(|given| session.is_none() || given.as_str() != session)
        {
            return Err(denied());
        }
        if Signal::deserialize(&own.signal).is_err() {
            return Err(invalid());
        }
        Ok(Value::Object(own.signal))
    }

    /// An upload to the bound session.
    pub(super) fn into_upload(self, session: &str) -> Result<Request, ApiError> {
        if self.method != "POST"
            || self.in_session() != Some((session, "attachments"))
            || self.has_body()
            || self.headers.is_some()
        {
            return Err(self.refused());
        }
        let content = self.content.as_deref().and_then(base64_decode);
        let mut request = Request::new("POST", "").with_body(content.ok_or_else(invalid)?);
        request.raw_query = Some(self.query.ok_or_else(invalid)?);
        Ok(request)
    }

    /// The refusal names the method and the route.
    fn refused(&self) -> ApiError {
        let message = format!(
            "An installed extension cannot call {} {}. It can publish signals, upload to its \
             session and read its session.",
            self.method, self.route
        );
        ApiError::new(403, "permission-denied", message.clone()).public(message)
    }
}

/// A signal of a worker. The host knows the session, so the worker can only repeat it.
#[derive(Deserialize)]
struct OwnSignal {
    #[serde(default, deserialize_with = "given")]
    session: Option<Value>,
    #[serde(flatten)]
    signal: Map<String, Value>,
}

/// The keys of a signal that a worker can send. The gateway checks their values.
#[expect(dead_code, reason = "only the names count")]
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Signal {
    topic: Option<IgnoredAny>,
    data: Option<IgnoredAny>,
    scope: Option<IgnoredAny>,
}

/// The status and the JSON of an answer of the gateway.
pub(super) fn json_answer(reply: Response) -> Result<(u16, Value), ApiError> {
    let failed = || ApiError::new(502, "invalid-reply", "The gateway did not return JSON.");
    let Body::Bytes(bytes) = reply.body else {
        return Err(failed());
    };
    let value = serde_json::from_slice(&bytes).map_err(|_| failed())?;
    Ok((reply.status, value))
}

/// The JSON of a success, or the refusal of the gateway.
pub(super) fn session_answer(reply: Response) -> Result<(u16, Value), ApiError> {
    let (status, value) = json_answer(reply)?;
    if (200..300).contains(&status) {
        return Ok((status, value));
    }
    let message = refusal(&value).unwrap_or_else(|| "Cannot read the session.".into());
    Err(ApiError::new(status, "session-read", message))
}

/// The answer of `gateway-request_service` in `extension-host.json`.
#[derive(Serialize)]
pub(in crate::host::extensions) struct SdkResponse {
    status: u16,
    headers: SdkHeaders,
    /// The body in base64.
    content: String,
}

/// The headers of an answer that the SDK reads.
#[derive(Serialize)]
#[serde(rename_all = "kebab-case")]
pub(super) struct SdkHeaders {
    pub(super) content_type: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) cache_control: Option<&'static str>,
}

/// The answer in the form that the SDK reads.
pub(in crate::host::extensions) fn sdk_response(
    result: Result<(u16, impl Serialize), ApiError>,
) -> SdkResponse {
    let (status, body) = match result {
        Ok((status, body)) => (status, canonical_json_str(&body)),
        Err(error) => (error.status, canonical_json_str(&error.envelope())),
    };
    SdkResponse {
        status,
        headers: SdkHeaders {
            content_type: "application/json",
            cache_control: None,
        },
        content: base64_encode(body.as_bytes()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use vis_gateway_core::QueryKey;

    fn call(frame: Value) -> GatewayCall {
        GatewayCall::read(frame).unwrap()
    }

    fn inference(frame: Value) -> bool {
        call(frame).is_inference()
    }

    fn status<T>(answer: Result<T, ApiError>) -> u16 {
        answer.err().expect("a refusal").status
    }

    #[test]
    fn inference_routes_allow_scoring_but_not_loading_or_custom_headers() {
        let mut frame = json!({"method":"POST","route":"/v1/systemone","body":{"state":"hello","task":"intent"}});
        assert!(inference(frame.clone()));
        assert!(inference(
            json!({"method":"GET","route":"/v1/decisions/models"})
        ));
        assert!(inference(
            json!({"method":"GET","route":"/v1/generate/models"})
        ));
        assert!(inference(
            json!({"method":"POST","route":"/v1/generate","body_json":"{}"})
        ));
        frame["route"] = json!("/v1/generate");
        assert!(inference(frame.clone()));
        frame["headers"] = json!({});
        assert!(!inference(frame.clone()));
        for route in [
            "/v1/decisions/models/d1-3B/load",
            "/v1/systemone?x",
            "/v1/generate?x",
            "/v1/generate/models",
            "/v1/decisions/models",
        ] {
            assert!(!inference(json!({"method":"POST","route":route,"body":{}})));
        }
    }

    #[test]
    fn a_frame_of_another_shape_is_no_call() {
        let good = json!({"method":"GET","route":"/v1/sessions/own"});
        assert!(GatewayCall::read(good.clone()).is_ok());
        for (key, wrong) in [
            ("method", json!(1)),
            ("route", Value::Null),
            ("query", Value::Null),
            ("body_json", json!({})),
            ("content", json!([1])),
            ("headers", json!("authorization")),
            ("session", json!("other")),
        ] {
            let mut frame = good.clone();
            frame[key] = wrong;
            assert_eq!(status(GatewayCall::read(frame)), 400, "{key}");
        }
        assert_eq!(
            status(GatewayCall::read(json!(["GET", "/v1/sessions/own"]))),
            400
        );
        assert_eq!(status(GatewayCall::read(Value::Null)), 400);
    }

    #[test]
    fn a_package_can_read_only_its_own_session() {
        // User report: the vis-review hook failed with Gateway HTTP 403.
        // User report: prompt_audit.snapshot() failed with Gateway HTTP 403.
        let reads = |frame: Value| call(frame).is_own_session_read("own");
        for tail in ["", "/context", "/prompt"] {
            let route = format!("/v1/sessions/own{tail}");
            assert!(reads(json!({"method":"GET","route":route})), "{route}");
        }
        for route in [
            "/v1/sessions/other",
            "/v1/sessions/other/context",
            "/v1/sessions/owner/context",
            "/v1/sessions/other/prompt",
            "/v1/sessions/own/context/../turns",
            "/v1/sessions/own/turns",
        ] {
            assert!(!reads(json!({"method":"GET","route":route})), "{route}");
        }
        let post = json!({"method":"POST","route":"/v1/sessions/own","body":{}});
        assert!(!reads(post));
    }

    #[test]
    fn a_runtime_reaches_the_prompt_audit_of_a_session() {
        // User report: the prompt audit ran in a bound extension and needed writes.
        let audits =
            |method: &str, route: &str| call(json!({"method":method,"route":route})).is_audit();
        for route in [
            "/v1/sessions/own/prompt-audit",
            "/v1/sessions/own/prompt-audit/decisions",
            "/v1/sessions/own/prompt-audit/decisions/abc/resolve",
            "/v1/sessions/own/prompt-audit/accept",
            "/v1/sessions/own/prompt-audit/auditor",
            "/v1/sessions/own/prompt-audit/send",
            "/v1/sessions/other/prompt-audit",
        ] {
            assert!(audits("GET", route), "{route}");
            assert!(audits("POST", route), "{route}");
        }
        assert!(!audits("DELETE", "/v1/sessions/own/prompt-audit"));
        for route in [
            "/v1/sessions/own/prompt",
            "/v1/sessions/own/prompt-audits",
            "/v1/sessions/own",
            "/v1/sessions//prompt-audit",
        ] {
            assert!(!audits("GET", route), "{route}");
        }
    }

    #[test]
    fn an_audit_call_carries_the_caller_session() {
        let frame = json!({
            "method": "POST",
            "route": "/v1/sessions/own/prompt-audit/decisions",
            "body": {"variant":"alpha/leader/interactive","key":"vis | Rules","verdict":"keep"},
        });
        let request = call(frame).into_request("own").unwrap();
        assert_eq!(request.method, "POST");
        assert_eq!(request.path, "/v1/sessions/own/prompt-audit/decisions");
        assert_eq!(request.agent_session(), Some("own"));
    }

    #[test]
    fn an_installed_worker_reaches_shell_only_in_its_bound_session() {
        let start = json!({"method":"POST","route":"/v1/sessions/own/shell",
                           "body_json":"{\"command\":\"true\",\"is_jailed\":true}"});
        assert!(call(start.clone()).is_shell());
        assert!(!call(json!({"method":"POST","route":"/v1/sessions/own/attachments"})).is_shell());
        assert!(
            matches!(call(start.clone()).shell("own"), Ok(ShellCall::Start(body)) if body.command == "true")
        );
        let other = call(start).shell("theirs").unwrap_err();
        assert_eq!(other.status, 403);
        assert_eq!(other.fields()["type"], "forbidden-session");
        let read =
            json!({"method":"GET","route":"/v1/sessions/own/shell/b1","query":"wait_ms=250"});
        assert_eq!(
            call(read).shell("own").unwrap(),
            ShellCall::Read {
                id: "b1".into(),
                wait_ms: 250
            }
        );
        let stop = json!({"method":"POST","route":"/v1/sessions/own/shell/b1/stop"});
        assert_eq!(
            call(stop).shell("own").unwrap(),
            ShellCall::Stop { id: "b1".into() }
        );
        let bad = json!({"method":"POST","route":"/v1/sessions/own/shell",
                         "body":{"command":"true","sudo":true}});
        assert_eq!(status(call(bad).shell("own")), 400);
        let delete = json!({"method":"DELETE","route":"/v1/sessions/own/shell/b1"});
        assert_eq!(status(call(delete).shell("own")), 405);
    }

    #[test]
    fn sdk_upload_uses_the_bound_session_without_http_authority() {
        let mut frame = json!({"method":"POST","route":"/v1/sessions/own/attachments",
                               "query":"filename=brief+note.txt&media_type=text%2Fplain",
                               "content":"SGk="});
        let upload = call(frame.clone()).into_upload("own").unwrap();
        assert_eq!(
            upload.query_str(QueryKey::Filename).as_deref(),
            Some("brief note.txt")
        );
        assert_eq!(
            upload.query_str(QueryKey::MediaType).as_deref(),
            Some("text/plain")
        );
        assert_eq!(status(call(frame.clone()).into_upload("other")), 403);
        frame["headers"] = json!({"authorization":"untrusted"});
        assert_eq!(status(call(frame.clone()).into_upload("own")), 403);
        frame.as_object_mut().unwrap().remove("headers");
        frame["content"] = json!("?");
        assert_eq!(status(call(frame).into_upload("own")), 400);
    }

    #[test]
    fn sdk_door_admits_only_publish_for_its_session() {
        let post = |body: Value| json!({"method":"POST","route":"/v1/events","body_json":body.to_string()});
        let body = json!({"topic":"tasks.done","scope":"session","session":"own","data":{}});
        let payload = post(body.clone());
        let expected = json!({"topic":"tasks.done","scope":"session","data":{}});
        let signal = |frame: &Value, session| call(frame.clone()).into_signal(session);
        assert_eq!(signal(&payload, Some("own")).unwrap(), expected);
        assert_eq!(status(signal(&payload, Some("other"))), 403);
        assert_eq!(status(signal(&payload, None)), 403);
        let mut wrong = post(body.clone());
        wrong["route"] = json!("/v1/models");
        assert_eq!(status(signal(&wrong, Some("own"))), 403);
        let mut twice = post(body.clone());
        twice["body"] = body;
        assert_eq!(status(signal(&twice, Some("own"))), 400);
        for session in [Value::Null, json!(5), json!(["own"])] {
            let named = post(json!({"topic":"tasks.done","session":session}));
            assert_eq!(status(signal(&named, Some("own"))), 403);
            assert_eq!(status(signal(&named, None)), 403);
        }
        let answer = json!({"delivered":1});
        let response = json!(sdk_response(Ok((200, answer.clone()))));
        assert_eq!(
            base64_decode(response["content"].as_str().unwrap()).unwrap(),
            answer.to_string().as_bytes()
        );
        vis_testkit::assert_schema(
            "extension-host",
            "gateway-request_service",
            &json!({"payload":post(expected),"result":response}),
        );
    }
}
