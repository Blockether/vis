use super::{TestHome, install_toy, send_json, wait_for};
use serde_json::{Value, json};
use std::{
    fs,
    io::Read,
    os::unix::fs::{DirBuilderExt, MetadataExt},
    path::Path,
    process::{Command, Stdio},
};
use vis_contract::{
    council::CouncilEntry,
    turns::{TurnList, TurnStatus},
};
use vis_store::{
    CapturedLine, CheckpointCodec, CheckpointIdentity, CouncilStore, NavigationStore,
    NewCheckpoint, NewSession, ProjectRecord, SessionRecord, SessionState, SessionStore, Space,
    Turn, TurnStore,
};
use vis_store_sqlite::{SqliteStore, ownership::session::MAIN_OWNER};

#[path = "upgrade/concurrent.rs"]
mod concurrent;
#[path = "upgrade/settings.rs"]
mod settings;

fn stop(test: &mut TestHome) {
    let child = test.daemon.as_mut().unwrap();
    super::signal(child, "-TERM");
    assert!(child.wait().unwrap().success());
    test.daemon = None;
}

// Read the token only from the isolated home, never from the launcher or environment.
fn legacy_access(test: &mut TestHome, project: &Path, sid: &str, command: Command) -> String {
    let (daemon, port) = super::start_with_auth(command, &test.root, project, true);
    test.daemon = Some(daemon);
    let saved = fs::read_to_string(test.root.join("vis-home/gateway.token")).unwrap();
    let token = saved.trim();
    assert!(!token.is_empty());
    let request = |header: &str| {
        super::exchange(port, format!("GET /v1/sessions/{sid} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\nX-Vis-Protocol: 26\r\n{header}\r\n").as_bytes())
    };
    assert!(request("").starts_with("HTTP/1.1 401 "));
    let wire = request(&format!("Authorization: Bearer {token}\r\n"));
    assert!(wire.starts_with("HTTP/1.1 200 "));
    stop(test);
    saved
}

#[derive(Debug, PartialEq, Eq)]
struct DatabaseStamp {
    device: u64,
    inode: u64,
    schema_cookie: u32,
}

// A clean shutdown checkpoints WAL. Inspect the header before reopening the store.
fn database_stamp(path: &Path) -> DatabaseStamp {
    let mut db = fs::File::open(path).unwrap();
    let metadata = db.metadata().unwrap();
    let mut header = [0; 44];
    db.read_exact(&mut header).unwrap();
    assert_eq!(&header[..16], b"SQLite format 3\0");
    let schema_cookie = u32::from_be_bytes(header[40..44].try_into().unwrap());
    DatabaseStamp {
        device: metadata.dev(),
        inode: metadata.ino(),
        schema_cookie,
    }
}

// The toy runtime cannot run, so this turn fails. Its request is still history.
fn seed_turn(port: u16, sid: &str) {
    let path = format!("/v1/sessions/{sid}/turns");
    send_json(
        port,
        "POST",
        &path,
        json!({"request":"Keep this request"}),
        202,
    );
}

fn settled_turns(port: u16, sid: &str) -> Vec<Value> {
    let path = format!("/v1/sessions/{sid}/turns");
    wait_for("the end of each turn", || {
        let page = send_json(port, "GET", &path, Value::Null, 200);
        let page: TurnList = serde_json::from_value(page).unwrap();
        let is_settled = page
            .turns
            .iter()
            .all(|turn| matches!(turn.status, TurnStatus::Completed | TurnStatus::Failed))
            && page.turns.iter().any(|turn| {
                turn.request
                    .value()
                    .is_some_and(|request| request == "Keep this request")
            });
        is_settled.then(|| {
            page.turns
                .iter()
                .map(|turn| {
                    json!([
                        turn.turn_id,
                        turn.request.value(),
                        turn.status,
                        turn.content
                    ])
                })
                .collect()
        })
    })
}

#[derive(Debug, PartialEq)]
struct LegacyData {
    project: ProjectRecord,
    spaces: [Space; 3],
    members: [Vec<String>; 3],
    session: SessionRecord,
    states: Vec<SessionState>,
    turns: Vec<Turn>,
    council: [Vec<CouncilEntry>; 3],
}

#[test]
fn existing_project_survives_legacy_restart() {
    check_legacy_restart(None);
}

#[test]
#[ignore = "requires VIS_TEST_PRIOR_BIN pointing to a trusted prior build with the same store and wire formats"]
fn upgrade_from_prior_build() {
    let prior = std::env::var_os("VIS_TEST_PRIOR_BIN").unwrap();
    let path = Path::new(&prior);
    assert!(path.is_absolute() && path.is_file());
    assert_ne!(
        path.canonicalize().unwrap(),
        Path::new(env!("CARGO_BIN_EXE_vis")).canonicalize().unwrap()
    );
    check_legacy_restart(Some(path));
}

fn check_legacy_restart(prior: Option<&Path>) {
    let root = std::env::temp_dir().canonicalize().unwrap().join(format!(
        "vis-upgrade-{}-{}",
        std::process::id(),
        prior.is_some()
    ));
    let home = root.join("vis-home");
    let project = root.join("project");
    for path in [&root, &home, &project] {
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    let mut test = TestHome {
        root: root.clone(),
        daemon: None,
    };
    install_toy(&home);
    // No retry delays: the seeded turn then fails at once.
    fs::write(
        home.join("config.yml"),
        json!({
            "providers":[{"id":"owned-test","base_url":"http://127.0.0.1:1/v1","api_style":"openai","models":["test-model"]}],
            "router":{"rate_limit":{"same_provider_delays_ms":[]}},
        })
        .to_string(),
    )
    .unwrap();
    let ensure = |port| {
        send_json(
            port,
            "POST",
            "/v1/projects/actions/ensure",
            json!({"root":project,"name":"Existing"}),
            200,
        )
    };
    let original = || match prior {
        Some(bin) => super::isolated_cli(&root, bin),
        None => super::cli(&root),
    };
    settings::invalid(&project, original);
    if prior.is_some() {
        settings::invalid(&project, || super::cli(&root));
    }
    settings::install(&project);
    let (daemon, port) = super::start_command(original(), &test.root, &project);
    test.daemon = Some(daemon);
    let pid = ensure(port)["id"].as_str().unwrap().to_owned();
    let create = |name, color| {
        send_json(
            port,
            "POST",
            "/v1/spaces",
            json!({"name":name,"color":color}),
            201,
        )["id"]
            .as_str()
            .unwrap()
            .to_owned()
    };
    let gid = create("Original", "blue");
    let empty = create("Empty", "green");
    let archived = create("Archived", "amber");
    send_json(
        port,
        "PATCH",
        &format!("/v1/spaces/{archived}"),
        json!({"archived":true}),
        200,
    );
    let session = send_json(
        port,
        "POST",
        "/v1/sessions",
        json!({"root":project,"project_id":pid,"space_ids":[gid],"runtime_id":"toy","title":"Kept"}),
        201,
    );
    let sid = session["id"].as_str().unwrap();
    settings::set_override(port, "session", sid);
    settings::unchanged(&project);
    // Seed through the original gateway, never through the upgraded store.
    let entries = format!("/v1/sessions/{sid}/council/entries");
    let wake = format!("/v1/sessions/{sid}/council/wake");
    let publish = |body| send_json(port, "POST", &wake, body, 200);
    let topic = publish(json!({"title":"Original topic", "content":"Before upgrade"}));
    let thread = topic["entry_id"].as_i64().unwrap();
    let reply = publish(json!({"thread_id":thread, "content":"Original reply"}));
    let reply_id = reply["entry_id"].as_i64().unwrap();
    seed_turn(port, sid);
    assert_ne!(thread, reply_id);
    let check = |port| {
        let page = send_json(port, "GET", &entries, Value::Null, 200);
        assert_eq!(page["has_more"], false);
        let rows = page["entries"].as_array().unwrap();
        assert_eq!(rows.len(), 2);
        for (row, id, text) in [
            (&rows[0], thread, "Before upgrade"),
            (&rows[1], reply_id, "Original reply"),
        ] {
            assert_eq!(row["entry_id"], id);
            assert_eq!(row["thread_id"], thread);
            assert_eq!(row["space_id"], gid);
            assert_eq!(row["author_session_id"], sid);
            assert_eq!(row["content"], text);
        }
        settings::check(port, "session", sid, true);
        settings::unchanged(&project);
        let saved = send_json(
            port,
            "GET",
            &format!("/v1/sessions/{sid}"),
            Value::Null,
            200,
        );
        assert_eq!(saved["id"], sid);
        assert_eq!(saved["project_id"], pid);
        assert_eq!(saved["root"], project.to_str().unwrap());
        assert_eq!(saved["space_ids"], json!([gid]));
        assert_eq!(saved["title"], "Kept");
        let list = |filter: &str| {
            let page = send_json(
                port,
                "GET",
                &format!("/v1/spaces?project={pid}{filter}"),
                Value::Null,
                200,
            );
            page["spaces"]
                .as_array()
                .unwrap()
                .iter()
                .map(|row| {
                    assert!(row.get("project_id").is_none());
                    json!([row["id"], row["name"], row["color"], row["session_count"]])
                })
                .collect::<Vec<_>>()
        };
        assert_eq!(
            list(""),
            [
                json!([empty, "Empty", "green", 0]),
                json!([gid, "Original", "blue", 1])
            ]
        );
        assert_eq!(
            list("&archived=only"),
            [json!([archived, "Archived", "amber", 0])]
        );
        assert_eq!(ensure(port)["id"], pid);
    };
    check(port);
    let history = settled_turns(port, sid);
    stop(&mut test);
    let token = legacy_access(&mut test, &project, sid, original());
    concurrent::assert_no_identity(&home);

    let database = home.join("vis.mdb");
    let space_ids = [&gid, &empty, &archived];
    let legacy_data = || {
        let store = SqliteStore::open(&database).unwrap();
        LegacyData {
            project: store.project_get(&pid).unwrap().unwrap(),
            spaces: space_ids.map(|id| store.space_get(id).unwrap().unwrap()),
            members: space_ids.map(|id| store.space_session_ids(id).unwrap()),
            session: store.session_get(sid).unwrap().unwrap(),
            states: store.session_states(sid).unwrap(),
            turns: store.session_turns(sid).unwrap(),
            council: space_ids.map(|id| store.council_page(id, None, 0, 3).unwrap()),
        }
    };
    let original_data = legacy_data();
    assert_eq!(original_data.project.owner_id, MAIN_OWNER);
    assert!(matches!(
        original_data.session.owner_id.as_deref(),
        None | Some(MAIN_OWNER)
    ));
    assert!(
        original_data
            .spaces
            .iter()
            .all(|space| space.owner_id == MAIN_OWNER)
    );
    assert_eq!(
        original_data.session.project_id.as_deref(),
        Some(pid.as_str())
    );
    assert_eq!(original_data.session.space_ids, std::slice::from_ref(&gid));
    assert_eq!(
        original_data.members,
        [vec![sid.to_owned()], vec![], vec![]]
    );
    assert!(!original_data.turns.is_empty());
    let [rows, blank, old] = &original_data.council;
    assert_eq!(
        rows.iter().map(|row| row.entry_id).collect::<Vec<_>>(),
        [thread, reply_id].map(i64::cast_unsigned)
    );
    assert!(blank.is_empty() && old.is_empty());
    // Runtime checkpoints use the explicit legacy owner, unlike ownerless sessions.
    let (identity, saved) = {
        let store = SqliteStore::open(&database).unwrap();
        let checkpoint_session = store
            .session_create(&NewSession {
                root: project.to_str().unwrap().into(),
                runtime_id: Some(original_data.session.runtime_id.clone()),
                owner_id: Some(MAIN_OWNER.into()),
                ..Default::default()
            })
            .unwrap();
        let checkpoint = NewCheckpoint {
            identity: CheckpointIdentity {
                owner: MAIN_OWNER.into(),
                session: checkpoint_session,
                runtime: original_data.session.runtime_id.clone(),
            },
            turn: String::new(),
            generation: "original-capture".into(),
            codec: CheckpointCodec {
                id: "toy-data".into(),
                version: 1,
            },
            lines: vec![CapturedLine::New(b"original line".into())],
        };
        let claimed = store
            .session_claim_checkpoint(&checkpoint.identity, &checkpoint.generation)
            .unwrap()
            .unwrap();
        assert!(claimed.current.is_none());
        let saved = store.session_commit_checkpoint(None, &checkpoint).unwrap();
        (checkpoint.identity, saved)
    };
    let store_file = database.join("store.db");
    let stamp = database_stamp(&store_file);

    // Even if identity slots cannot be opened, ordinary legacy startup must work.
    let unavailable = concurrent::slots(&home);
    for path in &unavailable {
        fs::create_dir(path).unwrap();
    }
    for first in [true, false] {
        let port = if first {
            concurrent::start(&mut test)
        } else {
            let mut command = super::cli(&root);
            command.stdin(Stdio::null());
            let (daemon, port) = super::start_command(command, &root, &project);
            test.daemon = Some(daemon);
            port
        };
        if first {
            settings::save_awake(port);
        } else {
            settings::awake(port, true);
        }
        check(port);
        assert_eq!(settled_turns(port, sid), history);
        let denied = send_json(
            port,
            "GET",
            &format!("{entries}?space_id={empty}"),
            Value::Null,
            404,
        );
        assert_eq!(denied["error"]["type"], "space-not-found");
        stop(&mut test);
    }
    for path in unavailable {
        fs::remove_dir(path).unwrap();
    }
    let access = |test: &mut TestHome, command| {
        assert!(
            legacy_access(test, &project, sid, command) == token,
            "legacy token changed"
        );
        concurrent::assert_no_identity(&home);
        assert_eq!(database_stamp(&store_file), stamp);
    };
    access(&mut test, super::cli(&root));
    if prior.is_some() {
        // Both directions use the same schema generation and the same bearer token.
        access(&mut test, original());
    }
    assert_eq!(legacy_data(), original_data);
    let store = SqliteStore::open(&database).unwrap();
    let head = store
        .session_claim_checkpoint(&identity, "after-restart")
        .unwrap()
        .unwrap();
    assert_eq!(head.current, saved);
    let id = saved.unwrap().id;
    assert!(store.session_checkpoint_lines(sid, id).is_err());
    let lines = store
        .session_checkpoint_lines(&identity.session, id)
        .unwrap();
    assert_eq!(lines, [b"original line"]);
    settings::unchanged(&project);
}
