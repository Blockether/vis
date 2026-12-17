use serde_json::{Value, json};
use std::cell::{Cell, RefCell};
use std::collections::BTreeMap;
use std::rc::Rc;
use vis_gateway_core::{
    ApiError, Body, Config, Gateway, Ports, Request, Response,
    ports::Readiness,
    services::{ApiFuture, AuditLedger, AuditWrite, PromptOptions, PromptReply, Services},
    store::{
        NewSession, Session, SessionCreation, SessionFacts, SettingOwner, Settings, Store,
        StoreFuture,
    },
    testing::{CountedIds, InlineSpawner, ManualClock},
    turns::{Call, Turns},
};

const LEADER: &str = "00000000-0000-4000-8000-000000000001";
const OTHER: &str = "00000000-0000-4000-8000-000000000002";

fn digest(text: &str) -> String {
    let mut digest = vis_codec::etag::sha256_hex(text.as_bytes());
    digest.truncate(16);
    digest
}

fn facts(id: &str) -> SessionFacts {
    SessionFacts {
        session: Session {
            id: id.into(),
            kind: "main".into(),
            channel: "web".into(),
            runtime_id: "alpha".into(),
            external_id: None,
            title: None,
            goal: None,
            model: Some("model".into()),
            version: 1,
            created_at: 0,
            owner_id: None,
            project_id: None,
            project_position: 0,
            group_id: None,
            favorite_rank: None,
            archived_at: None,
            origin: None,
            imported_from: None,
            provider: Some("provider".into()),
            project_name: None,
            model_pref: None,
            forked_from: None,
        },
        root: Some("/project".into()),
        last_activity_ms: 0,
        answer_count: 0,
        turn_count: 0,
        is_claimed: false,
        was_failed: false,
        was_interrupted: false,
    }
}

/// The key of a settings owner in the fake store.
fn owner_key(owner: &SettingOwner) -> String {
    match owner {
        SettingOwner::Global => "global".into(),
        SettingOwner::Project(id) => format!("project:{id}"),
        SettingOwner::Group(id) => format!("group:{id}"),
        SettingOwner::Session(id) => format!("session:{id}"),
    }
}

/// A gateway with an in-memory ledger, one canned prompt and a turn queue.
#[derive(Default)]
struct World {
    rules: RefCell<String>,
    baseline: RefCell<Option<String>>,
    decisions: RefCell<Option<String>>,
    sessions: RefCell<Vec<SessionFacts>>,
    settings: RefCell<BTreeMap<String, Settings>>,
    created: Cell<usize>,
    sent: RefCell<Vec<Value>>,
}

impl World {
    fn with_rules(rules: &str) -> Rc<Self> {
        let world = Rc::new(Self::default());
        *world.rules.borrow_mut() = rules.into();
        world
    }

    fn document(&self, opts: &PromptOptions) -> Value {
        let runtime = opts.runtime.as_deref().unwrap_or("alpha").to_owned();
        let audience = opts.audience.as_deref().unwrap_or("leader").to_owned();
        let interactive = opts.interactive.unwrap_or(true);
        let rules = self.rules.borrow().clone();
        json!({
            "runtime": {"id": runtime, "display_name": runtime, "tool_name": runtime},
            "runtimes": ["alpha", "beta"],
            "audience": audience,
            "interactive": interactive,
            "chars": rules.len(),
            "lines": 1,
            "tokens": 9,
            "token_source": "estimate",
            "digest": digest(&rules),
            "messages": [{
                "tag": "system-prompt",
                "role": "system",
                "chars": rules.len(),
                "lines": 1,
                "tokens": 9,
                "digest": digest(&rules),
                "parts": [
                    {"id":"system-prompt/0","owner":"vis","label":"Common rules","chars":rules.len(),
                     "lines":1,"tokens":7,"digest":digest(&rules),"content":rules,
                     "path":"/project/.vis/SYSTEM.md"},
                    {"id":"system-prompt/1","owner":"project","label":"Main AGENTS.md","chars":20,
                     "lines":1,"tokens":2,"digest":digest("project"),"content":"project rules"},
                ],
            }],
        })
    }

    /// The session that the store makes for an auditor: one id per create.
    fn auditor_facts(&self) -> SessionFacts {
        let id = format!("00000000-0000-4000-8000-0000000000a{}", self.created.get());
        let mut facts = facts(&id);
        facts.session.title = Some("Prompt audit".into());
        facts
    }

    fn settings_of(&self, owner: &SettingOwner) -> Settings {
        self.settings
            .borrow()
            .get(&owner_key(owner))
            .cloned()
            .unwrap_or_default()
    }
}

impl Store for World {
    fn session_get(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
        let match_ = if id == LEADER {
            Some(facts(LEADER))
        } else if id == OTHER {
            Some(facts(OTHER))
        } else {
            self.sessions
                .borrow()
                .iter()
                .find(|facts| facts.session.id == id)
                .cloned()
        };
        Box::pin(async move { Ok(match_) })
    }

    fn session_create(&self, input: NewSession) -> StoreFuture<'_, SessionCreation> {
        if let Some(prior) = self
            .sessions
            .borrow()
            .iter()
            .find(|facts| facts.session.external_id == input.external_id)
            .cloned()
        {
            return Box::pin(async move {
                Ok(SessionCreation {
                    facts: prior,
                    is_new: false,
                })
            });
        }
        let created = self.auditor_facts();
        let mut created = created;
        created.session.external_id = input.external_id.clone();
        self.sessions.borrow_mut().push(created.clone());
        self.created.set(self.created.get() + 1);
        Box::pin(async move {
            Ok(SessionCreation {
                facts: created,
                is_new: true,
            })
        })
    }

    fn settings_read(&self, owner: SettingOwner) -> StoreFuture<'_, Settings> {
        let settings = self.settings_of(&owner);
        Box::pin(async move { Ok(settings) })
    }

    fn settings_write(
        &self,
        owner: SettingOwner,
        expected: Settings,
        changes: BTreeMap<String, Option<Value>>,
    ) -> StoreFuture<'_, Settings> {
        let mut settings = self.settings_of(&owner);
        assert_eq!(&expected, &settings);
        for (key, value) in changes {
            match value {
                Some(value) => settings.insert(key, value),
                None => settings.remove(&key),
            };
        }
        self.settings
            .borrow_mut()
            .insert(owner_key(&owner), settings.clone());
        Box::pin(async move { Ok(settings) })
    }
}

impl vis_gateway_core::services::SessionHost for World {
    fn prompt(
        &self,
        _facts: SessionFacts,
        opts: PromptOptions,
    ) -> ApiFuture<'_, Option<PromptReply>> {
        let document = self.document(&opts);
        Box::pin(async move {
            Ok(Some(PromptReply {
                json: serde_json::to_vec(&document)
                    .map_err(|_| ApiError::new(500, "internal-error", "Cannot write the prompt."))?
                    .into(),
                micros: 0,
            }))
        })
    }
}

impl vis_gateway_core::services::PromptAuditStore for World {
    fn audit_read(&self, _session: SessionFacts) -> ApiFuture<'_, AuditLedger> {
        let ledger = AuditLedger {
            baseline: self.baseline.borrow().clone(),
            decisions: self.decisions.borrow().clone(),
        };
        Box::pin(async move { Ok(ledger) })
    }

    fn audit_write(&self, _session: SessionFacts, write: AuditWrite) -> ApiFuture<'_, ()> {
        match write {
            AuditWrite::Decision(row) => {
                let mut text = self.decisions.borrow().clone().unwrap_or_default();
                text.push_str(&serde_json::to_string(&row).unwrap());
                text.push('\n');
                *self.decisions.borrow_mut() = Some(text);
            }
            AuditWrite::Baseline(doc) => {
                *self.baseline.borrow_mut() = Some(doc.to_string());
            }
        }
        Box::pin(async { Ok(()) })
    }
}

impl Turns for World {
    fn call(&self, call: Call) -> ApiFuture<'_, Response> {
        self.sent.borrow_mut().push(call.body);
        Box::pin(async { Ok(Response::json(202, &json!({"turn_id": "turn-1"}))) })
    }
}

fn gateway(world: &Rc<World>) -> Gateway {
    gateway_with(world, true)
}

fn gateway_with(world: &Rc<World>, dev: bool) -> Gateway {
    Gateway::with_services(
        Config {
            kind: if dev {
                vis_gateway_core::BuildKind::Dev
            } else {
                vis_gateway_core::BuildKind::Release
            },
            ..Config::default()
        },
        Ports {
            clock: Rc::new(ManualClock::new(1_000)),
            random: Rc::new(CountedIds::default()),
            spawner: Rc::new(InlineSpawner),
        },
        Readiness::Ready,
        Services {
            store: world.clone(),
            sessions: world.clone(),
            audit: world.clone(),
            turns: world.clone(),
            ..Default::default()
        },
    )
}

fn body(reply: &Response) -> Value {
    let Body::Bytes(bytes) = &reply.body else {
        panic!("no body");
    };
    serde_json::from_slice(bytes).expect("json")
}

async fn call(
    g: &Gateway,
    method: &str,
    path: &str,
    payload: Option<Value>,
    caller: Option<&str>,
) -> Result<(u16, Value), ApiError> {
    let mut request = match payload {
        Some(payload) => {
            Request::new(method, path).with_body(serde_json::to_vec(&payload).unwrap())
        }
        None => Request::new(method, path).owned_stdio(),
    };
    request
        .headers
        .insert("x-vis-protocol", g.protocol()["protocol"].to_string());
    if let Some(session) = caller {
        request = request.with_agent_session(session);
    }
    let reply = g.handle(request).await;
    Ok((reply.status, body(&reply)))
}

fn variant<'a>(audit: &'a Value, name: &str) -> &'a Value {
    audit["variants"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["variant"] == name)
        .expect(name)
}

#[test]
fn a_part_is_new_then_same_after_accept_then_changed() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let path = format!("/v1/sessions/{LEADER}/prompt-audit");
    let (status, audit) =
        vis_gateway_core::testing::ready(call(&g, "GET", &path, None, None)).unwrap();
    assert_eq!(status, 200);
    assert_eq!(audit["root"], "/project");
    assert_eq!(
        audit["verdicts"],
        json!(["keep", "rewrite", "move", "question"])
    );
    assert_eq!(audit["open"], 0);
    assert_eq!(audit["auditor"], Value::Null);
    let variants: Vec<&str> = audit["variants"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| row["variant"].as_str().unwrap())
        .collect();
    assert_eq!(
        variants,
        vec![
            "alpha/leader/interactive",
            "alpha/subagent/interactive",
            "beta/leader/interactive",
            "beta/subagent/interactive",
        ]
    );
    let alpha = variant(&audit, "alpha/leader/interactive");
    assert_eq!(alpha["parts"][0]["key"], "vis | Common rules");
    assert_eq!(alpha["parts"][0]["status"], "new");
    assert_eq!(alpha["by_owner"][0]["owner"], "vis");
    assert_eq!(alpha["baseline_at"], Value::Null);
    assert_eq!(alpha["removed"], json!([]));

    let accept = format!("{path}/accept");
    let (status, accepted) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &accept,
        Some(json!({"note": "start"})),
        None,
    ))
    .unwrap();
    assert_eq!(status, 200);
    assert_eq!(accepted["variants"].as_array().unwrap().len(), 4);

    let (_, audit) = vis_gateway_core::testing::ready(call(&g, "GET", &path, None, None)).unwrap();
    let alpha = variant(&audit, "alpha/leader/interactive");
    assert_eq!(alpha["parts"][0]["status"], "same");
    assert_eq!(alpha["baseline_at"], 1);

    *world.rules.borrow_mut() = "rules, longer".into();
    let (_, audit) = vis_gateway_core::testing::ready(call(&g, "GET", &path, None, None)).unwrap();
    let alpha = variant(&audit, "alpha/leader/interactive");
    assert_eq!(alpha["parts"][0]["status"], "changed");
}

// Keep the corpus symbolic. Never persist raw requests, identities or credentials.
#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Counterexample {
    invariant: Invariant,
    tool: Generator,
    seed: u8,
    trace: Vec<Claim>,
    expected: Attribution,
}

#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
enum Invariant {
    #[serde(rename = "INV-AUTH-004")]
    CallerProof,
}

#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
enum Generator {
    #[serde(rename = "audit-header-subsets/1")]
    HeaderSubsets,
}

#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
enum Claim {
    Agent,
    Session,
}

#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
enum Attribution {
    Human,
    Agent,
}

fn audit_request(g: &Gateway, trace: &[Claim]) -> Request {
    let path = format!("/v1/sessions/{LEADER}/prompt-audit/decisions");
    let mut req = Request::new("POST", &path).with_body(
        json!({
            "variant":"alpha/leader/interactive","key":"vis | Common rules","verdict":"keep"
        })
        .to_string()
        .into_bytes(),
    );
    req.headers
        .insert("x-vis-protocol", g.protocol()["protocol"].to_string());
    for claim in trace {
        match claim {
            Claim::Agent => req.headers.insert("x-vis-caller", "agent"),
            Claim::Session => req.headers.insert("x-vis-caller-session", LEADER),
        };
    }
    req
}

#[test]
fn replay_audit_counterexample() {
    let saved: Counterexample =
        serde_json::from_str(include_str!("fixtures/counterexamples/caller.json")).unwrap();
    assert_eq!(saved.expected, Attribution::Human);
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let reply = vis_gateway_core::testing::ready(g.handle(audit_request(&g, &saved.trace)));
    assert_eq!(reply.status, 200);
    assert_eq!(body(&reply)["by"], "human");
}

// The two low seed bits select agent and session headers, in that order.
// Enumerate all subsets by size. The old rule is the negative control.
fn minimize_audit_failure(seed: u8) -> Option<Counterexample> {
    assert!(seed < 4);
    let g = gateway(&World::with_rules("rules"));
    for mask in [0, 1, 2, 3] {
        if mask & seed != mask {
            continue;
        }
        let mut trace = Vec::new();
        if mask & 1 != 0 {
            trace.push(Claim::Agent);
        }
        if mask & 2 != 0 {
            trace.push(Claim::Session);
        }
        let req = audit_request(&g, &trace);
        if req.headers.get("x-vis-caller") == Some("agent") {
            return Some(Counterexample {
                invariant: Invariant::CallerProof,
                tool: Generator::HeaderSubsets,
                seed,
                trace,
                expected: Attribution::Human,
            });
        }
    }
    None
}

#[test]
fn regenerate_audit_counterexample() {
    let saved: Value =
        serde_json::from_str(include_str!("fixtures/counterexamples/caller.json")).unwrap();
    let case: Counterexample = serde_json::from_value(saved.clone()).unwrap();
    assert_eq!(case.seed, 3);
    let minimal = minimize_audit_failure(case.seed).unwrap();
    assert_eq!(serde_json::to_value(minimal).unwrap(), saved);
    assert!(minimize_audit_failure(0).is_none());
    assert!(minimize_audit_failure(2).is_none());
    assert_eq!(minimize_audit_failure(1).unwrap().trace, [Claim::Agent]);
    let mut invalid = saved.clone();
    invalid["trace"] = json!(["raw header"]);
    assert!(serde_json::from_value::<Counterexample>(invalid).is_err());
    let mut invalid = saved;
    invalid["headers"] = json!({"example": "not a symbolic claim"});
    assert!(serde_json::from_value::<Counterexample>(invalid).is_err());
}

#[test]
fn socket_headers_do_not_set_audit_provenance() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    for session in [LEADER, OTHER] {
        let mut req = audit_request(&g, &[Claim::Agent]);
        req.headers.insert("x-vis-caller-session", session);
        let reply = vis_gateway_core::testing::ready(g.handle(req));
        assert_eq!(reply.status, 200);
        assert_eq!(body(&reply)["by"], "human");
    }
}

#[test]
fn an_agent_call_records_an_agent_decision_and_another_session_is_refused() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let path = format!("/v1/sessions/{LEADER}/prompt-audit/decisions");
    let decide = json!({
        "variant": "alpha/leader/interactive",
        "key": "vis | Common rules",
        "verdict": "rewrite",
        "note": "too long",
    });
    let (status, row) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &path,
        Some(decide.clone()),
        Some(LEADER),
    ))
    .unwrap();
    assert_eq!(status, 200);
    assert_eq!(row["by"], "agent");
    assert_eq!(row["verdict"], "rewrite");
    assert_eq!(row["note"], "too long");
    assert_eq!(row["resolved"], Value::Null);
    assert_eq!(row["stale"], false);

    let (_, human) =
        vis_gateway_core::testing::ready(call(&g, "POST", &path, Some(decide), None)).unwrap();
    assert_eq!(human["by"], "human");

    let (status, _) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &path,
        Some(json!({"variant":"alpha/leader/interactive","key":"vis | Common rules","verdict":"rewrite"})),
        Some(OTHER),
    ))
    .unwrap();
    assert_eq!(status, 403);

    let unknown =
        json!({"variant":"alpha/leader/interactive","key":"vis | Common rules","verdict":"polish"});
    let (status, error) =
        vis_gateway_core::testing::ready(call(&g, "POST", &path, Some(unknown), None)).unwrap();
    assert_eq!(status, 400);
    assert_eq!(
        error["error"]["message"],
        "verdict must be keep, rewrite, move or question"
    );

    let missing = json!({"variant":"alpha/leader/interactive","key":"vis | Gone","verdict":"keep"});
    let (status, _) =
        vis_gateway_core::testing::ready(call(&g, "POST", &path, Some(missing), None)).unwrap();
    assert_eq!(status, 400);
}

/// Open the auditor of a session and answer its id.
fn open_auditor(g: &Gateway, sid: &str) -> String {
    let path = format!("/v1/sessions/{sid}/prompt-audit/auditor");
    let (status, reply) =
        vis_gateway_core::testing::ready(call(g, "POST", &path, Some(json!({})), None))
            .expect("the auditor opens");
    assert_eq!(status, 200);
    reply["session_id"].as_str().expect("an id").to_owned()
}

/// A call of the auditor `caller` on the audit of `sid`.
fn as_caller(
    g: &Gateway,
    method: &str,
    sid: &str,
    rest: &str,
    payload: Option<Value>,
    caller: &str,
) -> Response {
    let path = format!("/v1/sessions/{sid}/prompt-audit{rest}");
    let payload = payload.unwrap_or_else(|| json!({}));
    let mut request =
        Request::new(method, &path).with_body(serde_json::to_vec(&payload).expect("a body"));
    request
        .headers
        .insert("x-vis-protocol", g.protocol()["protocol"].to_string());
    vis_gateway_core::testing::ready(g.handle(request.with_agent_session(caller)))
}

#[test]
fn an_auditor_writes_the_audit_of_the_session_that_it_audits() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let auditor = open_auditor(&g, LEADER);
    let reply = as_caller(
        &g,
        "POST",
        LEADER,
        "/decisions",
        Some(json!({
            "variant":"alpha/leader/interactive","key":"vis | Common rules","verdict":"keep"
        })),
        &auditor,
    );
    assert_eq!(reply.status, 200);
    assert_eq!(body(&reply)["by"], "agent");
}

#[test]
fn only_a_developer_build_serves_the_audit_of_any_session() {
    let world = World::with_rules("rules");
    let path = format!("/v1/sessions/{LEADER}/prompt-audit");
    let release = gateway_with(&world, false);
    let (status, _) =
        vis_gateway_core::testing::ready(call(&release, "GET", &path, None, None)).unwrap();
    assert_eq!(status, 404);
    let g = gateway(&world);
    let (status, _) = vis_gateway_core::testing::ready(call(&g, "GET", &path, None, None)).unwrap();
    assert_eq!(status, 200);
}

#[test]
fn no_session_lists_the_audit_command() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let catalog = vis_gateway_core::testing::ready(vis_gateway_core::turns::slashes::catalog(
        &g,
        &facts(LEADER),
        vis_gateway_core::extensions::Channel::Web,
    ))
    .unwrap();
    let commands = catalog["commands"].as_array().unwrap();
    assert!(!commands.iter().any(|row| row["name"] == "/prompt-audit"));
}

#[test]
fn two_sessions_of_one_root_get_their_own_auditor() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let first = open_auditor(&g, LEADER);
    let second = open_auditor(&g, OTHER);
    assert_ne!(first, second);
    // The second call of each session answers the same auditor.
    assert_eq!(open_auditor(&g, LEADER), first);
    assert_eq!(open_auditor(&g, OTHER), second);
    assert_eq!(world.created.get(), 2);
    // Each audit names its own auditor, and each auditor has its own role.
    for (sid, auditor) in [(LEADER, &first), (OTHER, &second)] {
        let (status, audit) = vis_gateway_core::testing::ready(call(
            &g,
            "GET",
            &format!("/v1/sessions/{sid}/prompt-audit"),
            None,
            None,
        ))
        .expect("the audit reads");
        assert_eq!(status, 200);
        assert_eq!(audit["auditor"]["session_id"], json!(auditor));
        let role = world
            .settings_of(&SettingOwner::Session(auditor.clone()))
            .get("system_prompt")
            .and_then(Value::as_str)
            .map(str::to_owned)
            .expect("a role");
        assert!(role.starts_with(&format!("You are the prompt auditor of session {sid}.")));
    }
}

#[test]
fn an_auditor_is_refused_on_the_audit_of_another_session() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let first = open_auditor(&g, LEADER);
    let second = open_auditor(&g, OTHER);
    // The ledger is per project, but an auditor acts only for its own session.
    let read = as_caller(&g, "GET", OTHER, "", None, &first);
    assert_eq!(read.status, 403);
    let write = as_caller(
        &g,
        "POST",
        OTHER,
        "/decisions",
        Some(json!({
            "variant":"alpha/leader/interactive","key":"vis | Common rules","verdict":"keep"
        })),
        &first,
    );
    assert_eq!(write.status, 403);
    // Its own session stays open to it.
    assert_eq!(as_caller(&g, "GET", LEADER, "", None, &first).status, 200);
    assert_eq!(as_caller(&g, "GET", OTHER, "", None, &second).status, 200);
}

/// The decision rows of the fake ledger, oldest first.
fn logged(world: &World) -> Vec<Value> {
    world
        .decisions
        .borrow()
        .as_deref()
        .unwrap_or_default()
        .lines()
        .filter_map(|line| serde_json::from_str(line).ok())
        .collect()
}

#[test]
fn a_decision_is_dated_in_unix_seconds() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let path = format!("/v1/sessions/{LEADER}/prompt-audit/decisions");
    let (status, reply) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &path,
        Some(json!({
            "variant":"alpha/leader/interactive","key":"vis | Common rules","verdict":"keep"
        })),
        None,
    ))
    .expect("a decision");
    assert_eq!(status, 200);
    // The clock reads 1_000 ms, so the decision is dated 1: Unix seconds.
    assert_eq!(reply["at"], 1);
    assert_eq!(logged(&world)[0]["at"], 1);

    // The accepted baseline is dated the same way.
    let path = format!("/v1/sessions/{LEADER}/prompt-audit/accept");
    vis_gateway_core::testing::ready(call(&g, "POST", &path, Some(json!({})), None))
        .expect("accept");
    let (.., audit) = vis_gateway_core::testing::ready(call(
        &g,
        "GET",
        &format!("/v1/sessions/{LEADER}/prompt-audit"),
        None,
        None,
    ))
    .expect("the audit reads");
    assert_eq!(audit["variants"][0]["baseline_at"], 1);
}

#[test]
fn a_ledger_written_in_milliseconds_reads_in_seconds() {
    let world = World::with_rules("rules");
    *world.baseline.borrow_mut() = Some(
        json!({
            "alpha/leader/interactive": {
                "at": 1_797_101_858_695i64,
                "digest": digest("rules"),
                "tokens": 9,
                "note": "old",
                "parts": {"vis | Common rules": {"digest": digest("rules"), "tokens": 7, "owner": "vis"}},
            },
        })
        .to_string(),
    );
    *world.decisions.borrow_mut() = Some(
        "{\"id\":\"a\",\"at\":1797101858695,\"by\":\"human\",\"key\":\"vis | Common rules\",\
         \"variant\":\"alpha/leader/interactive\",\"digest\":\"0000000000000000\",\
         \"verdict\":\"keep\",\"note\":\"\"}\n"
            .to_owned(),
    );
    let g = gateway(&world);
    let (status, audit) = vis_gateway_core::testing::ready(call(
        &g,
        "GET",
        &format!("/v1/sessions/{LEADER}/prompt-audit"),
        None,
        None,
    ))
    .expect("the audit reads");
    assert_eq!(status, 200);
    assert_eq!(audit["decisions"][0]["at"], 1_797_101_858i64);
    assert_eq!(audit["variants"][0]["baseline_at"], 1_797_101_858i64);
}

#[test]
fn a_resolve_row_closes_a_decision_and_an_unknown_id_is_404() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let path = format!("/v1/sessions/{LEADER}/prompt-audit");
    let (_, row) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &format!("{path}/decisions"),
        Some(json!({"variant":"alpha/leader/interactive","key":"vis | Common rules","verdict":"move"})),
        None,
    ))
    .unwrap();
    let id = row["id"].as_str().unwrap().to_owned();

    let (status, closed) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &format!("{path}/decisions/{id}/resolve"),
        Some(json!({"note":"done in abc123"})),
        None,
    ))
    .unwrap();
    assert_eq!(status, 200);
    assert_eq!(closed["resolved"], "done in abc123");
    assert_eq!(closed["stale"], false);

    let (_, audit) = vis_gateway_core::testing::ready(call(&g, "GET", &path, None, None)).unwrap();
    assert_eq!(audit["open"], 0);
    assert_eq!(audit["decisions"][0]["resolved"], "done in abc123");

    let (status, _) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &format!("{path}/decisions/missing/resolve"),
        Some(json!({"note":"done"})),
        None,
    ))
    .unwrap();
    assert_eq!(status, 404);
}

#[test]
fn send_queues_the_open_requests_and_refuses_when_none_is_open() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let path = format!("/v1/sessions/{LEADER}/prompt-audit");
    let (status, error) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &format!("{path}/send"),
        Some(json!({})),
        None,
    ))
    .unwrap();
    assert_eq!(status, 400);
    assert_eq!(
        error["error"]["message"],
        "There is no open change request to send."
    );

    let (_, row) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &format!("{path}/decisions"),
        Some(
            json!({"variant":"alpha/leader/interactive","key":"vis | Common rules",
                    "verdict":"rewrite","note":"too long"}),
        ),
        None,
    ))
    .unwrap();
    let (status, sent) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &format!("{path}/send"),
        Some(json!({"note":"be careful"})),
        None,
    ))
    .unwrap();
    assert_eq!(status, 202);
    assert_eq!(sent["turn_id"], "turn-1");
    let queued = world.sent.borrow();
    let request = queued[0]["request"].as_str().unwrap();
    assert!(request.contains("The prompt audit sent change requests"));
    assert!(request.contains(&format!("- id: {}", row["id"].as_str().unwrap())));
    assert!(request.contains("- source: /project/.vis/SYSTEM.md"));
    assert!(request.contains("- note: too long"));
    assert!(request.contains("```text\nrules\n```"));
    assert!(request.contains("Note from the person: be careful"));
    assert_eq!(
        queued[0]["display_request"],
        "Prompt audit: apply 1 change request(s)"
    );

    // Only the named open requests go out; a closed one is not resent.
    let (status, _) = vis_gateway_core::testing::ready(call(
        &g,
        "POST",
        &format!("{path}/send"),
        Some(json!({"ids":["missing"]})),
        None,
    ))
    .unwrap();
    assert_eq!(status, 400);
}

#[test]
fn the_auditor_session_is_created_once() {
    let world = World::with_rules("rules");
    let g = gateway(&world);
    let path = format!("/v1/sessions/{LEADER}/prompt-audit/auditor");
    let (status, first) =
        vis_gateway_core::testing::ready(call(&g, "POST", &path, Some(json!({})), None)).unwrap();
    assert_eq!(status, 200);
    let (_, second) =
        vis_gateway_core::testing::ready(call(&g, "POST", &path, Some(json!({})), None)).unwrap();
    assert_eq!(first["session_id"], second["session_id"]);
    assert_eq!(world.created.get(), 1);
    // The auditor knows its role from its own system prompt.
    let auditor = first["session_id"].as_str().expect("an id").to_owned();
    let settings = world.settings_of(&SettingOwner::Session(auditor));
    let role = settings["system_prompt"].as_str().expect("a role");
    assert!(role.starts_with(&format!("You are the prompt auditor of session {LEADER}.")));
    assert!(role.contains(&format!("GET /v1/sessions/{LEADER}/prompt-audit")));

    let (_, audit) = vis_gateway_core::testing::ready(call(
        &g,
        "GET",
        &format!("/v1/sessions/{LEADER}/prompt-audit"),
        None,
        None,
    ))
    .unwrap();
    assert_eq!(audit["auditor"]["session_id"], first["session_id"]);
}

#[test]
fn the_ledger_of_the_extension_reads() {
    let world = World::with_rules("rules");
    *world.baseline.borrow_mut() = Some(
        json!({
            "alpha/leader/interactive": {
                "at": 400,
                "digest": digest("rules"),
                "tokens": 9,
                "note": "start",
                "parts": {
                    "vis | Common rules": {"digest": digest("rules"), "tokens": 7, "owner": "vis"},
                    "project | Main AGENTS.md": {"digest": digest("older"), "tokens": 2, "owner": "project"},
                    "old | Gone": {"digest": digest("gone"), "tokens": 1, "owner": "old"},
                },
            },
        })
        .to_string(),
    );
    *world.decisions.borrow_mut() = Some(
        concat!(
            "{\"id\":\"a\",\"at\":10,\"by\":\"human\",\"key\":\"vis | Common rules\",",
            "\"variant\":\"alpha/leader/interactive\",\"digest\":\"1111111111111111\",",
            "\"verdict\":\"rewrite\",\"note\":\"shorter\"}\n",
            "{\"type\":\"resolve\",\"id\":\"a\",\"note\":\"done in abc123\",\"at\":20}\n",
            "{\"id\":\"b\",\"at\":30,\"by\":\"agent\",\"key\":\"project | Main AGENTS.md\",",
            "\"variant\":\"alpha/leader/interactive\",\"digest\":\"2222222222222222\",",
            "\"verdict\":\"question\",\"note\":\"who owns this?\"}\n",
        )
        .into(),
    );
    let g = gateway(&world);
    let (status, audit) = vis_gateway_core::testing::ready(call(
        &g,
        "GET",
        &format!("/v1/sessions/{LEADER}/prompt-audit"),
        None,
        None,
    ))
    .unwrap();
    assert_eq!(status, 200);
    let alpha = variant(&audit, "alpha/leader/interactive");
    assert_eq!(alpha["parts"][0]["status"], "same");
    assert_eq!(alpha["parts"][1]["status"], "changed");
    assert_eq!(alpha["removed"], json!(["old | Gone"]));
    assert_eq!(alpha["baseline_at"], 400);
    assert_eq!(audit["open"], 1);
    assert_eq!(audit["decisions"][0]["resolved"], "done in abc123");
    assert_eq!(audit["decisions"][0]["stale"], true);
    assert_eq!(audit["decisions"][1]["resolved"], Value::Null);
    assert_eq!(audit["decisions"][1]["stale"], true);
}
