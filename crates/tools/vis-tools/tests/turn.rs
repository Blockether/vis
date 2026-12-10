#[cfg(target_os = "macos")]
mod mac {
    use serde_json::{Value, json};
    use std::{
        cell::RefCell,
        collections::{BTreeMap, VecDeque},
        env, fs,
        future::{Future, pending},
        os::unix::fs::DirBuilderExt,
        path::{Path, PathBuf},
        pin::{Pin, pin},
        rc::Rc,
        sync::Arc,
        task::{Context, Poll, Wake, Waker},
        thread,
        time::{Duration, Instant, SystemTime, UNIX_EPOCH},
    };
    use vis_core::{
        Body, Config, Gateway, Ports as GatewayPorts, Request,
        ports::Readiness,
        services::Services,
        testing::{CountedIds, InlineSpawner, ManualClock},
    };
    use vis_engine::{
        driver::{
            self, CallRequest, Cancel, Events, Journal, Ordinary, Ports, Provider, ProviderFrame,
            ProviderStream, Record, Run, RunError, TurnPlan,
        },
        queue::{Admission, Event, Previews, RoutePick, SessionQueue, validate_submission},
        transcript::{text_message, trace_wire},
    };
    use vis_guest::jail::{
        Jail,
        files::{Authority, Identity},
    };
    use vis_guest::native::{Package, PackageRuntime, Target};
    use vis_guest::{
        Namespace,
        runtime::{self, Operation},
    };
    use vis_policy::{Access, Egress, Policy, Rule};
    use vis_providers::{
        canonical::{
            CanonicalRequest, Content, FinalResponse, FinishReason, Role, Route, StreamFailure,
            ToolCall, ToolDefinition,
        },
        ports::LocalFuture,
    };
    use vis_testkit::assert_schema;
    use vis_tools::native::{
        ActivityRecord, Environment, FileGrant, JailedShell, NativeFilesHost, Scope, SdkSession,
        SdkShell, Session, ToolPorts, worker_launcher,
    };
    use vis_tools::{Caller, Error};

    struct Temp(PathBuf);
    impl Temp {
        fn new() -> Self {
            let nonce = SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos();
            use std::sync::atomic::{AtomicUsize, Ordering};
            static NEXT: AtomicUsize = AtomicUsize::new(0);
            let id = NEXT.fetch_add(1, Ordering::Relaxed);
            let path = PathBuf::from(format!("/tmp/vis-tj-{}-{nonce}-{id}", std::process::id()));
            fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
            Self(path.canonicalize().unwrap())
        }
    }
    impl Drop for Temp {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    struct Wall(Instant);
    impl vis_tools::Clock for Wall {
        fn wall_ms(&self) -> u64 {
            SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_millis() as u64
        }
        fn monotonic_ms(&self) -> u64 {
            self.0.elapsed().as_millis() as u64
        }
        fn sleep(&self, _: u64) -> LocalFuture<'_, ()> {
            Box::pin(pending())
        }
    }
    impl driver::Clock for Wall {
        fn wall_ms(&self) -> u64 {
            vis_tools::Clock::wall_ms(self)
        }
        fn sleep(&self, _: u64) -> LocalFuture<'_, ()> {
            Box::pin(pending())
        }
    }
    struct Random;
    impl vis_tools::Random for Random {
        fn fill(&self, bytes: &mut [u8]) -> bool {
            use std::{
                io::Read,
                sync::atomic::{AtomicU8, Ordering},
            };
            static ID: AtomicU8 = AtomicU8::new(0);
            if let Some(first) = bytes.first_mut() {
                *first = ID.fetch_add(1, Ordering::Relaxed);
            }
            fs::File::open("/dev/urandom")
                .and_then(|mut file| file.read_exact(bytes))
                .is_ok()
        }
    }
    struct Live(Policy);
    impl Authority for Live {
        fn policy(&self) -> Policy {
            self.0.clone()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
    }
    struct Env(PathBuf);
    impl Environment for Env {
        fn base(&self, _: &Caller, _: &Path) -> Result<BTreeMap<String, String>, Error> {
            let home = self.0.to_str().unwrap().to_owned();
            Ok([
                (String::from("HOME"), home.clone()),
                (String::from("VIS_HOME"), home),
            ]
            .into())
        }
        fn source(
            &self,
            _: &Caller,
            _: &Path,
            _: &str,
            _: &str,
            _: &serde_json::Map<String, Value>,
        ) -> Option<String> {
            None
        }
    }

    #[derive(Default)]
    struct Script {
        answers: RefCell<VecDeque<FinalResponse>>,
        records: RefCell<Vec<Record>>,
        events: RefCell<Vec<Event>>,
    }
    struct Answer(Option<ProviderFrame>);
    impl ProviderStream for Answer {
        fn poll_frame(
            mut self: Pin<&mut Self>,
            _: &mut Context<'_>,
        ) -> Poll<Option<ProviderFrame>> {
            Poll::Ready(self.0.take())
        }
    }
    impl Provider for Script {
        fn request(
            &self,
            _: CallRequest,
        ) -> LocalFuture<'_, Result<Pin<Box<dyn ProviderStream>>, StreamFailure>> {
            let reply = self
                .answers
                .borrow_mut()
                .pop_front()
                .expect("scripted reply");
            Box::pin(async move {
                Ok(
                    Box::pin(Answer(Some(ProviderFrame::Reply(Box::new(reply)))))
                        as Pin<Box<dyn ProviderStream>>,
                )
            })
        }
    }
    impl Journal for Script {
        fn write<'a>(
            &'a self,
            _: &'a Run,
            record: Record,
        ) -> LocalFuture<'a, Result<(), RunError>> {
            Box::pin(async move {
                self.records.borrow_mut().push(record);
                Ok(())
            })
        }
    }
    impl Events for Script {
        fn emit<'a>(&'a self, _: &'a Run, event: Event) -> LocalFuture<'a, Result<(), RunError>> {
            Box::pin(async move {
                self.events.borrow_mut().push(event);
                Ok(())
            })
        }
    }

    fn wait<T>(future: impl Future<Output = T>) -> T {
        struct Thread(thread::Thread);
        impl Wake for Thread {
            fn wake(self: Arc<Self>) {
                self.0.unpark();
            }
        }
        let mut future = pin!(future);
        let waker = Waker::from(Arc::new(Thread(thread::current())));
        let mut cx = Context::from_waker(&waker);
        let deadline = Instant::now() + Duration::from_secs(30);
        loop {
            if let Poll::Ready(value) = future.as_mut().poll(&mut cx) {
                return value;
            }
            assert!(Instant::now() < deadline, "turn did not settle");
            thread::park_timeout(deadline.saturating_duration_since(Instant::now()));
        }
    }

    fn assert_first_iteration(script: &Script) {
        let events = script.events.borrow();
        let actual = events
            .iter()
            .find(|e| e.kind == "iteration.completed" && e.payload["done"] == false)
            .unwrap();
        assert_schema("gateway", "iteration_completed_payload", &actual.payload);
        assert_eq!(actual.payload["iteration"], 1);
    }

    const SID: &str = "11000000-0000-4000-8000-000000000001";

    struct SessionFixture;
    impl vis_core::store::Store for SessionFixture {
        fn session_get(
            &self,
            id: String,
        ) -> vis_core::store::StoreFuture<'_, Option<vis_core::store::SessionFacts>> {
            use vis_core::store::{Session as Row, SessionFacts};
            Box::pin(async move {
                Ok((id == SID).then_some(SessionFacts {
                    session: Row {
                        id,
                        kind: "session".into(),
                        channel: "tui".into(),
                        runtime_id: "toy".into(),
                        runtime_artifact_digest: None,
                        external_id: None,
                        title: None,
                        goal: None,
                        model: None,
                        version: 1,
                        created_at: 1,
                        owner_id: None,
                        project_id: None,
                        project_position: 0,
                        group_id: None,
                        favorite_rank: None,
                        archived_at: None,
                        origin: None,
                        imported_from: None,
                        provider: None,
                        project_name: None,
                        model_pref: None,
                        forked_from: None,
                    },
                    root: None,
                    last_activity_ms: 0,
                    answer_count: 0,
                    turn_count: 0,
                    is_claimed: false,
                    was_failed: false,
                    was_interrupted: false,
                    is_routing_locked: false,
                }))
            })
        }
    }

    fn check_routes(tools: Rc<Session>, scope: Scope, live: Arc<Live>) {
        let admitted = Rc::clone(&tools);
        let grant = move |scope: &Scope| FileGrant {
            scope: scope.clone(),
            live: live.clone(),
        };
        let gateway = Gateway::with_services(
            Config::default(),
            GatewayPorts {
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: Rc::new(SessionFixture),
                shell: Rc::new(SdkShell(move |request: &Request, sid: &str| {
                    assert_eq!(request.headers.get("x-test-lease"), Some("private"));
                    assert_eq!(sid, SID);
                    Ok(SdkSession {
                        actor: Rc::clone(&admitted),
                        extension_write_roots: Vec::new(),
                    })
                })),
                files: Rc::new(NativeFilesHost(
                    move |request: &Request,
                          _: Option<&str>,
                          call: &vis_core::services::FileCall| {
                        assert_eq!(request.headers.get("x-test-lease"), Some("private"));
                        if matches!(call, vis_core::services::FileCall::Sdk(_)) {
                            assert!(!scope.root.as_os_str().is_empty());
                        }
                        Ok(grant(&scope))
                    },
                )),
                ..Services::default()
            },
        );
        let lease = RefCell::new(None::<String>);
        let call = |method: &str, path: &str, body: Value, status: u16| {
            let mut request =
                Request::new(method, path)
                    .owned_stdio()
                    .with_body(if body.is_null() {
                        Vec::new()
                    } else {
                        serde_json::to_vec(&body).unwrap()
                    });
            if let Some(id) = lease.borrow().as_ref() {
                request.headers.insert("x-vis-client-id", id.as_str());
            }
            for (key, value) in [
                ("x-vis-protocol", "24"),
                ("x-test-lease", "private"),
                ("content-type", "application/json"),
            ] {
                request.headers.insert(key, value);
            }
            let reply = wait(gateway.handle(request));
            let Body::Bytes(bytes) = reply.body else {
                panic!("expected JSON")
            };
            let data: Value = serde_json::from_slice(&bytes).unwrap();
            assert_eq!(reply.status, status, "{method} {path}: {data}");
            data
        };
        let client = call(
            "POST",
            "/v1/clients",
            json!({"name":"native-tool-test"}),
            200,
        );
        lease.replace(Some(client["client_id"].as_str().unwrap().to_owned()));
        let started = call(
            "POST",
            &format!("/v1/sessions/{SID}/shell"),
            json!({"command":"printf sdk", "is_jailed":true,"id":"sdk"}),
            200,
        );
        assert_schema("gateway", "sdk_shell", &started);
        assert_eq!(started["shell"], "bash");
        let id = started["id"].as_str().unwrap();
        let result = call(
            "GET",
            &format!("/v1/sessions/{SID}/shell/{id}?wait_ms=1000"),
            Value::Null,
            200,
        );
        assert_schema("gateway", "sdk_shell", &result);
        assert_eq!(result["out"], "sdk");
        let listed = call(
            "GET",
            &format!("/v1/sessions/{SID}/shell"),
            Value::Null,
            200,
        );
        assert_schema("gateway", "sdk_shell_list", &listed);
        assert_eq!(listed["shell"].as_array().unwrap().len(), 1);
        let legacy = call("GET", &format!("/v1/sessions/{SID}/bash"), Value::Null, 200);
        assert_schema("gateway", "sdk_shell_list", &legacy);
        assert_eq!(legacy["shell"][0]["id"], id);
        assert!(legacy.get("bash").is_none());
        let log = call(
            "GET",
            &format!("/v1/sessions/{SID}/shell/{id}/log?start=0"),
            Value::Null,
            200,
        );
        assert_schema("gateway", "shell_log_page", &log);
        assert_eq!(log["out"], "sdk");
        let stopped = call(
            "POST",
            &format!("/v1/sessions/{SID}/shell/{id}/stop"),
            json!({}),
            200,
        );
        assert_schema("gateway", "sdk_shell", &stopped);
        let result = call(
            "POST",
            &format!("/v1/sessions/{SID}/fs/actions/read_text"),
            json!({"path":"allow.txt"}),
            200,
        );
        assert_schema("gateway", "sdk_fs_text", &result);
        assert_eq!(result["value"], "after\n");
        let stat = call(
            "POST",
            &format!("/v1/sessions/{SID}/fs/actions/stat"),
            json!({"path":"allow.txt"}),
            200,
        );
        assert_schema("gateway", "sdk_fs_metadata", &stat);
        let preview = call(
            "GET",
            &format!("/v1/sessions/{SID}/fs/file?path=allow.txt"),
            Value::Null,
            200,
        );
        assert_schema("gateway", "file_preview", &preview);
        assert_eq!(preview["lines"], json!(["after"]));
        call(
            "POST",
            &format!("/v1/sessions/{SID}/fs/actions/write"),
            json!({"path":"denied.txt","data":"no"}),
            403,
        );
        call(
            "POST",
            &format!("/v1/sessions/{SID}/fs/actions/write"),
            json!({"path":"../escape","data":"no"}),
            403,
        );
    }

    type Published = Rc<RefCell<Vec<(Run, Vec<ActivityRecord>)>>>;

    /// A session worker of the staged package. Fields drop in order: the
    /// worker goes before its folder.
    struct Started {
        tools: Session,
        scope: Scope,
        authority: Arc<Live>,
        activities: Published,
        root_dir: PathBuf,
        denied: PathBuf,
        temp: Temp,
    }

    /// Start the staged package under Seatbelt with these block limits.
    fn start(
        resources: &std::ffi::OsStr,
        package: &std::ffi::OsStr,
        limits: serde_json::Map<String, Value>,
    ) -> Started {
        let temp = Temp::new();
        let (root_dir, scratch) = (temp.0.join("project"), temp.0.join("tmp"));
        for dir in [&root_dir, &scratch] {
            fs::DirBuilder::new().mode(0o700).create(dir).unwrap();
        }
        let scope = Scope {
            session: SID.into(),
            namespace: Namespace("ns".into()),
            root: root_dir.clone(),
            scratch: Some(scratch.clone()),
            home: temp.0.clone(),
        };
        let denied = root_dir.join("denied.txt");
        fs::write(root_dir.join("allow.txt"), b"before\n").unwrap();
        fs::write(&denied, b"protected\n").unwrap();
        let authority = Arc::new(Live(Policy {
            enabled: true,
            deny_write: vec![Rule::literal(denied.clone()).unwrap()],
            ..Policy::default()
        }));
        let package =
            Arc::new(Package::read_at(Path::new(&package), Target::host().unwrap()).unwrap());
        let descriptor = package.descriptor().clone();
        let jail = Jail::load(Path::new(&resources), &temp.0).unwrap();
        let boot = vec![package.root().to_owned()];
        let launcher = worker_launcher(
            jail.clone(),
            scope.clone(),
            authority.clone(),
            scratch.clone(),
            boot,
            None,
        );
        let namespace = scope.namespace.clone();
        let (cwd, run, home) = (root_dir.clone(), scratch.clone(), temp.0.clone());
        let factory = Box::new(move |host| {
            Box::new(
                PackageRuntime::new(package, cwd, run, Arc::new(launcher), host, namespace)
                    .with_home(home),
            ) as _
        });
        let activities = Rc::new(RefCell::new(Vec::new()));
        let output = Rc::clone(&activities);
        let mut tools = wait(Session::start(
            scope.clone(),
            ToolPorts {
                authority: authority.clone(),
                random: Box::new(Random),
                clock: Box::new(Wall(Instant::now())),
                shell: Some((
                    Box::new(JailedShell {
                        jail,
                        scope: scope.clone(),
                        authority: authority.clone(),
                        temp: scratch.clone(),
                        environment: Box::new(Env(temp.0.clone())),
                        unix_connect: Vec::new(),
                        egress: Egress::Off,
                    }),
                    scratch,
                )),
                bridge: None,
                shell_logs: None,
                task_number: None,
                shell_context: None,
                attachments: None,
                other_callbacks: None,
                skills: None,
            },
            factory,
            descriptor.clone(),
            "py3".into(),
            limits,
            move |run, activity| output.borrow_mut().push((run.clone(), activity)),
        ))
        .unwrap();
        let caps = wait(tools.worker().hello(runtime::Hello {
            protocol_version: runtime::PROTOCOL_VERSION,
            role: runtime::Role::Session,
            limits: Default::default(),
        }))
        .unwrap();
        tools.use_package(caps);
        let mut add = vis_guest::native::file_bindings();
        add.extend(vis_tools::Tools::session_shell_bindings(&descriptor));
        wait(tools.worker().request(Operation::BindTools {
            add,
            remove: vec![],
        }))
        .unwrap();
        Started {
            tools,
            scope,
            authority,
            activities,
            root_dir,
            denied,
            temp,
        }
    }

    /// Run one turn: each source is one model block, then a final answer.
    fn run_blocks(tools: &Session, blocks: &[&str]) -> Script {
        let route = Route {
            provider: "scripted".into(),
            model: "local".into(),
        };
        let call = |(index, source): (usize, &&str)| FinalResponse {
            parts: vec![
                Content::ToolCall(ToolCall {
                    id: format!("call-{index}"),
                    name: "py3".into(),
                    input: json!({"code":source}),
                })
                .into(),
            ],
            finish: Some(FinishReason::ToolCalls),
            route: Some(route.clone()),
            ..FinalResponse::default()
        };
        let mut answers: VecDeque<_> = blocks.iter().enumerate().map(call).collect();
        answers.push_back(FinalResponse {
            parts: vec![
                Content::Text {
                    text: "Done".into(),
                }
                .into(),
            ],
            finish: Some(FinishReason::Stop),
            route: Some(route.clone()),
            ..FinalResponse::default()
        });
        let script = Script {
            answers: RefCell::new(answers),
            ..Script::default()
        };
        let mut turn = SessionQueue::new(SID.into())
            .submit(Admission {
                turn_id: "t".into(),
                now: 1,
                pick: RoutePick::default(),
                input: validate_submission(json!({"request":"Run the local check"}), None).unwrap(),
                previews: Previews::default(),
            })
            .unwrap()
            .turn;
        turn.position = Some(1);
        let plan = TurnPlan {
            turn,
            run_id: "r".into(),
            base: CanonicalRequest {
                model: "local".into(),
                messages: vec![text_message(Role::User, "Run the local check")],
                tools: vec![ToolDefinition {
                    name: "py3".into(),
                    description: None,
                    schema: json!({"type":"object"}),
                }],
                ..CanonicalRequest::default()
            }
            .into(),
            selected_route: Some(route),
            source_key: "code".into(),
            display_language: Some("python".into()),
            attachment_descriptors: Vec::new(),
            limits: vis_engine::limits::TurnLimits::default(),
            resumed: false,
            was_queued: false,
            steps: Vec::new(),
            cache_ttl: None,
            standing_context: None,
            root: None,
            leader_id: None,
            no_output_text: None,
        };
        wait(driver::run_turn(
            Ports {
                provider: &script,
                tools,
                clock: &Wall(Instant::now()),
                journal: &script,
                events: &script,
                policy: &Ordinary,
            },
            plan,
            &Cancel::default(),
        ))
        .unwrap();
        assert!(script.answers.borrow().is_empty());
        script
    }

    fn staged_paths() -> Option<(std::ffi::OsString, std::ffi::OsString)> {
        let paths =
            env::var_os("VIS_JAIL_TEST_RESOURCES").zip(env::var_os("VIS_TEST_SESSION_PACKAGE"));
        if paths.is_none() {
            eprintln!("Skip: set VIS_JAIL_TEST_RESOURCES and VIS_TEST_SESSION_PACKAGE.");
        }
        paths
    }

    #[test]
    fn worker_binds_one_shell_verb() {
        let Some((resources, package)) = staged_paths() else {
            return;
        };
        let started = start(&resources, &package, Default::default());
        let script = run_blocks(
            &started.tools,
            &[r#"sh = await bash('printf shell-wire', wait=3)
print(sh.out)
assert 'session_bash' not in globals() and 'session_shell' not in globals()
import os, pathlib
home = (await bash('printf %s "$HOME"', wait=3)).out
assert str(pathlib.Path.home()) == home, (str(pathlib.Path.home()), home)
assert os.environ['TMPDIR'] != home"#],
        );
        let records = script.records.borrow();
        let result = records
            .iter()
            .find_map(|r| match r {
                Record::Step(step) => step.forms.first().map(|form| &form.result),
                _ => None,
            })
            .expect("stored shell call");
        assert_eq!(result.error, None);
        assert_eq!(result.stdout.as_deref(), Some("shell-wire\n"));
        wait(started.tools.worker().stop()).unwrap();
    }

    #[test]
    fn pinned_worker_under_seatbelt() {
        let Some((resources, package)) = staged_paths() else {
            return;
        };
        let Started {
            tools,
            scope,
            authority,
            activities,
            root_dir,
            denied,
            temp: _temp,
        } = start(&resources, &package, Default::default());
        let source = r#"print(await show('allow.txt'))
print(await edit('allow.txt', 'before', 'after'))
try:
    await edit('denied.txt', 'protected', 'wrong')
except PermissionError as error:
    print(f'{type(error).__name__}: {error}')
sh = await bash('printf terminal; test -t 1', is_tty=True, wait=3)
print(sh.result())
piped = await bash('test -t 0 || printf pipe; read line; printf "<%s>" "$line"', stdin='fed\n', args=['a b', '$HOME'], wait=3)
print(piped.out)
raw = await bash('od -An -tx1', stdin=b'\x00\xff', wait=3)
print(raw.out.split())
try:
    open('denied.txt', 'w').write('wrong')
except PermissionError:
    print('kernel denied')"#;
        let script = run_blocks(&tools, &[source]);
        assert!(script.answers.borrow().is_empty());
        let records = script.records.borrow();
        let step = records
            .iter()
            .find_map(|r| match r {
                Record::Step(step) if !step.forms.is_empty() => Some(step.as_ref()),
                _ => None,
            })
            .expect("stored iteration");
        assert_schema(
            "gateway",
            "turn_trace",
            &trace_wire(std::slice::from_ref(step)),
        );
        assert_eq!(step.forms[0].result.error, None);
        let stdout = step.forms[0].result.stdout.as_deref().unwrap();
        assert!(
            stdout.contains("before") && stdout.contains("kernel denied"),
            "{stdout}"
        );
        // The reply shows the home folder as `~`.
        let shown = "~/project/denied.txt";
        let refusal = format!(
            "{shown}: Blocked by jail.filesystem.deny_write: {shown} is closed to writes in this session: nothing here can change it — continue without that file, or ask the operator to change the rule."
        );
        assert!(stdout.contains(&refusal), "{stdout}");
        // Without a terminal the jail gets stdin bytes on a pipe and each word as it is.
        assert!(stdout.contains("pipe<fed><a b><$HOME>"), "{stdout}");
        assert!(stdout.contains("['00', 'ff']"), "{stdout}");
        assert_eq!(
            fs::read_to_string(root_dir.join("allow.txt")).unwrap(),
            "after\n"
        );
        assert_eq!(fs::read_to_string(denied).unwrap(), "protected\n");
        // User report: every block read RAW EXECUTION. Each verb is now an Activity row.
        let activity = step.forms[0]
            .result
            .activity
            .as_ref()
            .expect("block Activity");
        assert_schema("activity", "projection", activity);
        let rows: Vec<_> = activity["rows"]
            .as_array()
            .unwrap()
            .iter()
            .map(|row| {
                (
                    row["operation"].as_str().unwrap(),
                    row["state"].as_str().unwrap(),
                )
            })
            .collect();
        assert_eq!(
            rows,
            [
                ("cat", "succeeded"),
                ("patch", "succeeded"),
                ("patch", "failed"),
                ("bash", "succeeded"),
                ("bash", "succeeded"),
                ("bash", "succeeded"),
            ]
        );
        let activities = activities.borrow();
        let (run, items) = activities.first().expect("tool Activity");
        assert_eq!(run.run_id, "r");
        let Some(ActivityRecord::Shell(shell)) = items
            .iter()
            .find(|item| matches!(item, ActivityRecord::Shell(_)))
        else {
            panic!("expected a shell result")
        };
        assert_schema("shell-result", "shell_result", shell);
        assert_eq!(shell["exit"], 0);
        assert_eq!(shell["out"], "terminal");
        assert_first_iteration(&script);
        let tools = Rc::new(tools);
        check_routes(Rc::clone(&tools), scope, authority);
        wait(tools.worker().stop()).unwrap();
    }

    /// User report (session ed78881f): a block past its time limit failed the
    /// turn. A block that stops keeps its worker, its names and its shells, and
    /// the turn goes on.
    #[test]
    fn a_block_past_its_time_limit_is_model_input() {
        let Some((resources, package)) = staged_paths() else {
            return;
        };
        let limits = serde_json::Map::from_iter([("timeout_ms".into(), 2000.into())]);
        let started = start(&resources, &package, limits);
        let script = run_blocks(
            &started.tools,
            &[
                "kept = 41\nsh = await bash('sleep 20', background=True)\nprint('started')\nwhile True:\n    pass",
                "print(kept + 1)\nprint(sh.snapshot().status)",
            ],
        );
        assert!(script.answers.borrow().is_empty(), "the turn went on");
        let records = script.records.borrow();
        let forms: Vec<_> = records
            .iter()
            .filter_map(|r| match r {
                Record::Step(step) if !step.forms.is_empty() => Some(&step.forms[0].result),
                _ => None,
            })
            .collect();
        assert_eq!(forms.len(), 2, "{forms:?}");
        let late = forms[0];
        assert!(late.is_timeout && !late.fatal, "{late:?}");
        assert!(
            late.error
                .as_deref()
                .is_some_and(|e| e.contains("time limit")),
            "{late:?}"
        );
        assert!(
            late.stdout
                .as_deref()
                .is_some_and(|s| s.contains("started")),
            "{late:?}"
        );
        let next = forms[1];
        assert_eq!(next.error, None, "{next:?}");
        let stdout = next.stdout.as_deref().unwrap();
        assert!(
            stdout.contains("42") && stdout.contains("running"),
            "{stdout}"
        );
        assert!(!started.tools.is_stopped());
        wait(started.tools.worker().stop()).unwrap();
    }
}
