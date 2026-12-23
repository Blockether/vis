use super::{TestHome, install_toy, send_json, start_ready};
use serde_json::{Value, json};
use std::{fs, os::unix::fs::DirBuilderExt, path::Path};
use vis_gateway_core::ports::identity::StoreError;
use vis_gateway_server::{
    KeyStore,
    identity_files::{
        Custodian::{Gateway, Human},
        LocalFiles, WrappingKey,
        bootstrap::{
            Activation, ActivationHost, Installation, Migration, Slot, Startup, StoragePlan,
        },
        protection::{Policy, Protection, Secrets},
    },
};

#[path = "upgrade/clients.rs"]
mod clients;
#[path = "upgrade/concurrent.rs"]
mod concurrent;
#[path = "upgrade/interruption.rs"]
mod interruption;
#[path = "upgrade/settings.rs"]
mod settings;

use interruption::After;

struct Trial<'a> {
    migration: Migration<'a>,
    interrupt: bool,
}
impl ActivationHost for Trial<'_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        assert_eq!(plan.home, self.migration.home);
        assert_eq!(plan.store, KeyStore::External);
        Ok(())
    }
    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        let digest = self.migration.stage(pair)?;
        if self.interrupt {
            return Err(StoreError::Locked);
        }
        Ok(digest)
    }
    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        self.migration.verify(activation)
    }
}

fn trial(host: &mut Trial<'_>, activate: bool) -> Result<Activation, StoreError> {
    let home = host.migration.home;
    with_startup(home, host.migration.owner_slot, activate, |startup| {
        if activate {
            startup.activate(home, KeyStore::External, host)
        } else {
            startup.activated(home, host)
        }
    })
}

fn with_startup<T>(
    home: &Path,
    owner: &Path,
    activate: bool,
    run: impl FnOnce(&Startup<'_>) -> T,
) -> T {
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let keys = [1, 2].map(|n| WrappingKey::import(vec![n; 32]).unwrap());
    let gateway = Secrets::headless(Gateway, [1; 32], policy, &keys[0]).unwrap();
    let human = Secrets::headless(Human, [2; 32], policy, &keys[1]).unwrap();
    let startup = Startup {
        home,
        gateway: Slot {
            files: &LocalFiles::open(home, Gateway).unwrap(),
            secrets: &gateway,
        },
        local: Some(Slot {
            files: &LocalFiles::open(owner, Human).unwrap(),
            secrets: &human,
        }),
        allow_first_use: activate,
    };
    run(&startup)
}

fn stop(test: &mut TestHome) {
    let child = test.daemon.as_mut().unwrap();
    assert!(
        std::process::Command::new("kill")
            .args(["-TERM", &child.id().to_string()])
            .status()
            .unwrap()
            .success()
    );
    assert!(child.wait().unwrap().success());
    test.daemon = None;
}

// Run only while the installation is still uncommitted. Read the token
// from the isolated home, never from the launcher or the user's environment.
fn legacy_access(
    test: &mut TestHome,
    project: &Path,
    sid: &str,
    command: std::process::Command,
) -> [u8; 32] {
    let (daemon, port) = super::start_with_auth(command, &test.root, project, true);
    test.daemon = Some(daemon);
    let saved = fs::read_to_string(test.root.join("vis-home/gateway.token")).unwrap();
    let token = saved.trim();
    assert!(!token.is_empty());
    let request = |header: &str| {
        super::exchange(port, format!("GET /v1/sessions/{sid} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\nX-Vis-Protocol: 26\r\n{header}\r\n").as_bytes())
    };
    assert!(request("").starts_with("HTTP/1.1 401 "));
    assert!(request(&format!("Authorization: Bearer {token}\r\n")).starts_with("HTTP/1.1 200 "));
    stop(test);
    vis_codec::etag::sha256(token.as_bytes())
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
    for _ in 0..500 {
        let page = send_json(port, "GET", &path, Value::Null, 200);
        let turns = page["turns"].as_array().unwrap();
        if turns
            .iter()
            .all(|t| matches!(t["status"].as_str(), Some("completed" | "failed")))
            && turns.iter().any(|t| t["request"] == "Keep this request")
        {
            return turns
                .iter()
                .map(|t| json!([t["turn_id"], t["request"], t["status"], t["content"]]))
                .collect();
        }
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    panic!(
        "turns did not settle: {}",
        send_json(port, "GET", &path, Value::Null, 200)
    );
}

fn check_private_read(committed: &Activation, inventory: &Value, session: &Value) {
    use std::collections::BTreeMap;
    use vis_gateway_core::membership::{Action, Actor, Role, allows};
    let gateway = json!(committed.installation.gateway.as_bytes()).to_string();
    let owner = json!(committed.installation.owner.unwrap().as_bytes()).to_string();
    let [project] = inventory["projects"].as_array().unwrap().as_slice() else {
        panic!("expected exactly one project");
    };
    assert_eq!(project["id"], session["project"]);
    for resource in [project, session] {
        let subject = resource["owner"]["Installation"].to_string();
        let read = Action::ReadPrivate {
            gateway: &gateway,
            owner: &subject,
        };
        for role in [Role::Member, Role::Guest, Role::Admin] {
            let members = BTreeMap::from([(owner.as_str(), Role::Owner), ("new", role)]);
            let permitted = |actor| allows(&gateway, &members, actor, read);
            assert!(permitted(Actor::User {
                audience: &gateway,
                subject: &owner
            }));
            assert!(!permitted(Actor::User {
                audience: &gateway,
                subject: "new"
            }));
            assert!(!permitted(Actor::Unidentified));
            assert!(!permitted(Actor::MachineOperator));
        }
    }
}

#[test]
fn existing_project_survives_restart_and_interrupted_activation() {
    rehearse(None);
}

#[test]
#[ignore = "requires VIS_TEST_PRIOR_BIN pointing to a trusted prior build"]
fn upgrade_from_prior_build() {
    let prior = std::env::var_os("VIS_TEST_PRIOR_BIN").unwrap();
    let path = Path::new(&prior);
    assert!(path.is_absolute() && path.is_file());
    assert_ne!(
        path.canonicalize().unwrap(),
        Path::new(env!("CARGO_BIN_EXE_vis")).canonicalize().unwrap()
    );
    rehearse(Some(path));
}

fn rehearse(prior: Option<&Path>) {
    let root = std::env::temp_dir().canonicalize().unwrap().join(format!(
        "vis-upgrade-{}-{}",
        std::process::id(),
        prior.is_some()
    ));
    let home = root.join("vis-home");
    let owner = root.join("owner");
    let project = root.join("project");
    for path in [&root, &home, &owner, &project] {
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
    settings::alias(&project, original());
    let (daemon, port) = super::start_command(original(), &test.root, &project);
    test.daemon = Some(daemon);
    let pid = ensure(port)["id"].as_str().unwrap().to_owned();
    // The old gateway says group, the new one says Space.
    let route = |is_old| {
        if is_old {
            "/v1/session-groups"
        } else {
            "/v1/spaces"
        }
    };
    let create = |name, color| {
        send_json(
            port,
            "POST",
            route(prior.is_some()),
            json!({"project_id":pid,"name":name,"color":color}),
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
        &format!("{}/{archived}", route(prior.is_some())),
        json!({"archived":true}),
        200,
    );
    let session = send_json(
        port,
        "POST",
        "/v1/sessions",
        if prior.is_some() {
            json!({"root":project,"project_id":pid,"group_id":gid,"runtime_id":"toy","title":"Kept"})
        } else {
            json!({"root":project,"project_id":pid,"space_ids":[gid],"runtime_id":"toy","title":"Kept"})
        },
        201,
    );
    let sid = session["id"].as_str().unwrap();
    // An old Space had settings. The upgrade copies them to its sessions.
    if prior.is_some() {
        settings::set_override(port, "group", &gid);
    } else {
        settings::set_override(port, "session", sid);
    }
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
    let check = |port, is_old: bool| {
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
            assert_eq!(row[if is_old { "group_id" } else { "space_id" }], gid);
            assert_eq!(row["author_session_id"], sid);
            assert_eq!(row["content"], text);
        }
        if is_old {
            settings::check(port, "group", &gid, true);
            settings::check(port, "group", &empty, false);
        } else {
            settings::check(port, "session", sid, true);
        }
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
        if is_old {
            assert_eq!(saved["group_id"], gid);
        } else {
            assert_eq!(saved["space_ids"], json!([gid]));
        }
        assert_eq!(saved["title"], "Kept");
        let list = |filter: &str| {
            let page = send_json(
                port,
                "GET",
                &format!("{}?project={pid}{filter}", route(is_old)),
                Value::Null,
                200,
            );
            page[if is_old { "groups" } else { "spaces" }]
                .as_array()
                .unwrap()
                .iter()
                .map(|row| {
                    assert_eq!(row.get("project_id").is_some(), is_old);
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
    check(port, prior.is_some());
    let history = settled_turns(port, sid);
    stop(&mut test);
    let token_digest = legacy_access(&mut test, &project, sid, original());
    settings::unchanged(&project);
    settings::alias(&project, super::cli(&root));
    // These slots cannot be opened as files. Local navigation must still work.
    let unavailable = concurrent::slots(&home);
    for path in &unavailable {
        fs::create_dir(path).unwrap();
    }
    // Reopen before rollback or any activation trial. No interactive input.
    for first in [true, false] {
        let port = if first {
            concurrent::start(&mut test)
        } else {
            let mut command = super::cli(&root);
            command.stdin(std::process::Stdio::null());
            let (daemon, port) = super::start_command(command, &root, &project);
            test.daemon = Some(daemon);
            port
        };
        if first {
            settings::save_awake(port);
        } else {
            settings::awake(port, true);
        }
        check(port, false);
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
    assert!(fs::read_dir(&owner).unwrap().next().is_none());
    if prior.is_some() {
        settings::alias(&project, original());
        let version = original()
            .current_dir(&project)
            .arg("--version")
            .output()
            .unwrap();
        assert!(version.status.success());
        if String::from_utf8_lossy(&version.stdout).trim() == "vis-agent 1.9.0" {
            settings::refuses_newer_store(&mut test, &project, original());
        } else {
            let (daemon, port) = super::start_command(original(), &test.root, &project);
            test.daemon = Some(daemon);
            check(port, true);
            stop(&mut test);
        }
    }
    let private_data = || {
        use vis_store::{ArchiveFilter, CouncilStore, NavigationStore};
        let store = vis_store_sqlite::SqliteStore::open(home.join("vis.mdb")).unwrap();
        let mut spaces = store.space_list(None, ArchiveFilter::Include).unwrap();
        spaces.sort_by(|a, b| a.id.cmp(&b.id));
        let pages = [&gid, &empty, &archived]
            .map(|space| store.council_page(space, None, false, 0, 3).unwrap());
        (spaces, pages)
    };
    let original_data = private_data();
    let mut ids = [&gid, &empty, &archived];
    ids.sort();
    assert_eq!(
        original_data.0.iter().map(|g| &g.id).collect::<Vec<_>>(),
        ids
    );
    let [
        vis_store::CouncilPage::Entries(rows),
        vis_store::CouncilPage::Entries(blank),
        vis_store::CouncilPage::Entries(old),
    ] = &original_data.1
    else {
        panic!("expected Council entries")
    };
    assert_eq!(
        rows.iter().map(|row| row.entry_id).collect::<Vec<_>>(),
        [thread, reply_id]
    );
    assert!(blank.is_empty() && old.is_empty());
    let pending = home.join("activation.pending");
    let keys = [home.join("identity.sealed"), owner.join("identity.sealed")];
    let pins = home.join("installation.pins");
    let file = fs::File::open(&project).unwrap();
    let mut host = Trial {
        migration: Migration {
            home: &home,
            owner_slot: &owner,
            approved: &[(&project, &file)],
        },
        interrupt: true,
    };
    let staged = || {
        fs::read_dir(&home)
            .unwrap()
            .filter_map(|entry| {
                let entry = entry.unwrap();
                entry
                    .file_name()
                    .to_str()
                    .unwrap()
                    .starts_with("ownership-")
                    .then(|| entry.path())
            })
            .collect::<Vec<_>>()
    };
    let token_path = home.join("gateway.token");
    let snapshot =
        || [&pending, &keys[0], &keys[1]].map(|p| vis_codec::etag::sha256(&fs::read(p).unwrap()));
    for interrupted in [false, true] {
        assert!(!pending.exists() && !pins.exists() && keys.iter().all(|p| !p.exists()));
        if interrupted {
            After::Pending.interrupt(&root);
            let prepared = snapshot();
            assert!(staged().is_empty());
            assert!(!pins.try_exists().unwrap());
            assert!(trial(&mut host, false).is_err());
            assert_eq!(trial(&mut host, true), Err(StoreError::Locked));
            settings::unchanged(&project);
            assert_eq!(staged().len(), 1);
            assert!(trial(&mut host, false).is_err());
            // Rebuild from the same frozen database and slots, without the
            // legacy token or a previous manifest available for reuse.
            let path = staged().pop().unwrap();
            let digest = vis_codec::etag::sha256(&fs::read(&path).unwrap());
            let saved = test.root.join("saved-token");
            fs::rename(&token_path, &saved).unwrap();
            fs::remove_file(&path).unwrap();
            assert_eq!(trial(&mut host, true), Err(StoreError::Locked));
            settings::unchanged(&project);
            assert_eq!(staged(), std::slice::from_ref(&path));
            assert_eq!(vis_codec::etag::sha256(&fs::read(path).unwrap()), digest);
            fs::rename(saved, &token_path).unwrap();
            assert_eq!(snapshot(), prepared);
        }
        let before = interrupted.then(snapshot);
        let (daemon, port) = start_ready(&test.root, &project);
        test.daemon = Some(daemon);
        settings::awake(port, true);
        check(port, false);
        stop(&mut test);
        assert!(!pins.exists());
        assert_eq!(
            legacy_access(&mut test, &project, sid, super::cli(&root)),
            token_digest
        );
        if let Some(before) = before {
            assert_eq!(snapshot(), before);
        }
    }
    // Check the whole frozen history, not just the visible title and IDs.
    let history = || {
        let db = home.join("vis.mdb");
        let digest = |path| vis_codec::etag::sha256(&fs::read(path).unwrap());
        let wal = db.join("store.db-wal");
        // A read-only SQLite open may create a zero-byte WAL.
        let log = if wal.try_exists().unwrap() {
            digest(wal)
        } else {
            vis_codec::etag::sha256(&[])
        };
        (digest(db.join("store.db")), log)
    };
    let frozen = history();
    host.interrupt = false;
    let saved_project = test.root.join("original");
    fs::rename(&project, &saved_project).unwrap();
    fs::create_dir(&project).unwrap();
    assert!(trial(&mut host, true).is_err());
    assert!(!pins.exists());
    fs::remove_dir(&project).unwrap();
    fs::rename(&saved_project, &project).unwrap();
    let prepared = snapshot();
    After::Verified.interrupt(&root);
    assert_eq!(snapshot(), prepared);
    assert_eq!(history(), frozen);
    assert!(!pins.try_exists().unwrap());
    assert!(trial(&mut host, false).is_err());
    assert_eq!(staged().len(), 1);
    let manifest = staged().pop().unwrap();
    let verified = fs::read(&manifest).unwrap();
    After::Committed.interrupt(&root);
    let published = fs::read(&pins).unwrap();
    let committed = trial(&mut host, false).unwrap();
    settings::unchanged(&project);
    assert_eq!(trial(&mut host, true), Ok(committed));
    assert_eq!(snapshot(), prepared);
    assert_eq!(fs::read(&pins).unwrap(), published);
    assert_eq!(staged(), std::slice::from_ref(&manifest));
    let path = manifest;
    let data = fs::read(&path).unwrap();
    assert_eq!(data, verified);
    let graph: Value = serde_json::from_slice(&data).unwrap();
    let inventory = graph.as_array().unwrap().last().unwrap();
    let spaces = inventory["groups"].as_array().unwrap();
    assert_eq!(
        spaces.iter().map(|space| &space["id"]).collect::<Vec<_>>(),
        ids
    );
    let [session] = inventory["sessions"].as_array().unwrap().as_slice() else {
        panic!("expected exactly one session");
    };
    assert_eq!(session["id"], sid);
    let space = spaces.iter().find(|space| space["id"] == gid).unwrap();
    assert_eq!(space["sessions"], json!([sid]));
    assert_eq!(session["project"], pid);
    let owner_id = committed.installation.owner.unwrap();
    assert_eq!(session["owner"]["Installation"], json!(owner_id.as_bytes()));
    assert_ne!(
        session["owner"]["Installation"],
        json!(committed.installation.gateway.as_bytes())
    );
    check_private_read(&committed, inventory, session);
    // The committed mapping must not depend on possession of the old token.
    let legacy = fs::read_to_string(&token_path).unwrap();
    let token = legacy.trim().as_bytes();
    assert_eq!(vis_codec::etag::sha256(token), token_digest);
    assert!(!data.windows(token.len()).any(|window| window == token));
    let authority = || {
        [&pins, &keys[0], &keys[1], &path].map(|p| vis_codec::etag::sha256(&fs::read(p).unwrap()))
    };
    let before = authority();
    clients::check(&root, &host, committed, sid, token);
    assert_eq!(authority(), before);
    assert!(!token_path.exists());
    assert_eq!(trial(&mut host, false), Ok(committed));
    assert_eq!(private_data(), original_data);
    let mut wrong = committed;
    wrong.installation.owner = Some(committed.installation.gateway);
    assert!(host.migration.verify(&wrong).is_err());
    fs::write(&path, b"tampered").unwrap();
    assert!(trial(&mut host, false).is_err());
    fs::remove_file(&path).unwrap();
    assert!(trial(&mut host, false).is_err());
    assert!(trial(&mut host, true).is_err());
    assert!(!path.exists());
    assert_eq!(history(), frozen);
    settings::unchanged(&project);
}
