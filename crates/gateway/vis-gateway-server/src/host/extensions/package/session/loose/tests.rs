use super::{super::services::contracts::broken_part, *};
use vis_contract::{event::NoticeLevel, sessions::Reach};
use vis_tools::worker::host::discover_installed;

#[test]
fn cold_provider_lookup_requires_the_exact_cached_source() {
    let mut key = Identity {
        runtime: "fixture".into(),
        release: "release".into(),
        interpreter_identity: InterpreterIdentity::Packaged,
        file: "fixture.py".into(),
        source: "original".into(),
    };
    let declaration = manifest::declared(json!({
        "providers": [{"id": "other", "label": "Other"}]
    }));
    let cache = Cache {
        epoch: 0,
        declarations: VecDeque::from([(key.clone(), declaration, 0)]),
        bytes: 0,
    };
    assert!(
        !cache
            .declares_provider(std::slice::from_ref(&key), "native")
            .unwrap()
    );
    assert!(
        cache
            .declares_provider(std::slice::from_ref(&key), "other")
            .unwrap()
    );
    key.source = "changed".into();
    assert!(cache.declares_provider(&[key], "native").is_err());
}

#[cfg(unix)]
#[tokio::test]
async fn cold_provider_lookup_reuses_a_cached_interpreter_without_probing() {
    let base = env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&base).unwrap();
    let scratch = Scratch(base);
    let home = scratch.0.join("home");
    let project = scratch.0.join("project");
    let package_dir = scratch.0.join("package");
    let executable = scratch.0.join(interpreter::SYSTEM);
    let probe_log = executable.with_extension("probes");
    let reply = json!({
        "implementation": interpreter::IMPLEMENTATION, "version": [3, 12, 1], "gil": true,
        "executable": executable, "prefix": scratch.0, "base_prefix": scratch.0
    });
    vis_testkit::write_program(
        &executable,
        format!("#!/bin/sh\nprintf x >> \"$0.probes\"\n/bin/cat <<'EOF'\n{reply}\nEOF\n"),
    )
    .unwrap();
    let raw = json!({"runtime_settings": {interpreter::SYSTEM: {"interpreter": executable}}});
    source(&home, "config.yml", raw.to_string());
    source(
        &package_dir,
        "vis-runtime.json",
        r#"{
            "descriptor_version":3,"id":"SYSTEM","display_name":"System","version":"1.0.0",
            "language":"SYSTEM","protocols":{"session":2,"extension":1},
            "roles":["session","extension"],
            "interpreter":{"token":"SYSTEM","min_version":"3.12"},
            "commands":{"session":["${SYSTEM}"],"extension":["${SYSTEM}"],"package":["${SYSTEM}"]},
            "discovery":{"include":["*.py"]},
            "session":{"tool":{"name":"py3","source_parameter":"code","description":"Run code"},
                "state":{"format_id":"test-data","format_version":1},
                "prompts":{"core":"Run code","capabilities":"Print results"}}
        }"#
        .replace("SYSTEM", interpreter::SYSTEM),
    );
    let package = Arc::new(
        Package::read_at(&package_dir, vis_contract::package::Target::host().unwrap()).unwrap(),
    );
    let file = project.join(".vis/extensions/cached.py");
    source(
        file.parent().unwrap(),
        "cached.py",
        "raise AssertionError()\n",
    );
    let realm = ConfigSources {
        global: false,
        project: true,
    };
    let cold = |provider: &str| {
        cached_declares_provider(
            home.clone(),
            scratch.0.clone(),
            Some(project.clone()),
            realm,
            package.clone(),
            provider.to_owned(),
        )
    };
    assert!(cold("native").await.is_err());
    assert!(!probe_log.exists());
    let bound = interpreter::bind(package.as_ref().clone(), &raw).unwrap();
    let (sources, failed) = scan::scan(
        &home,
        &scratch.0,
        Some(&project),
        realm,
        &[const { Value::Null }; 4],
        package.descriptor().discovery.as_ref().unwrap(),
    )
    .unwrap();
    assert!(failed.is_empty());
    assert_eq!(sources.len(), 1);
    let identity = InterpreterIdentity::of(&bound);
    assert!(identity.known());
    let key = Identity::new(&bound, &bound.digest().unwrap(), &identity, &sources[0]);
    let epoch = CACHE.lock().epoch;
    remember(
        epoch,
        key,
        manifest::declared(json!({"providers":[{"id":"other","label":"Other"}]})),
        0,
    );
    assert!(!cold("native").await.unwrap());
    assert!(cold("other").await.unwrap());

    let unknown = json!({"runtime_settings": {interpreter::SYSTEM: {"interpreter": scratch.0.join("unknown")}}});
    source(&home, "config.yml", unknown.to_string());
    assert!(cold("native").await.is_err());
    source(&home, "config.yml", raw.to_string());
    fs::write(&file, "changed").unwrap();
    assert!(cold("native").await.is_err());
    fs::write(&file, &sources[0].bytes).unwrap();
    fs::write(&executable, "changed interpreter").unwrap();
    assert!(cold("native").await.is_err());
    assert_eq!(fs::read(probe_log).unwrap(), b"x");
}

#[tokio::test]
async fn cold_provider_lookup_rejects_unreadable_glob_configuration() {
    let base = env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&base).unwrap();
    let scratch = Scratch(base);
    let project = scratch.0.join("project");
    fs::create_dir(&project).unwrap();
    fs::write(project.join("vis.yml"), [0xff]).unwrap();
    let realm = ConfigSources {
        global: false,
        project: true,
    };
    assert!(
        cold_discovery_config(&scratch.0, Some(&project), realm)
            .await
            .is_err()
    );
}

fn path(name: &str) -> PathBuf {
    PathBuf::from(env::var_os(name).unwrap_or_else(|| panic!("Set {name}.")))
}

fn pinned_package(home: &Path) -> Package {
    let id = env::var("VIS_UPSYNC_RUNTIME_ID").expect("Set the ID of the pinned SDK runtime.");
    let mut matching = discover_installed(home)
        .unwrap()
        .into_iter()
        .filter(|package| package.descriptor().id == id);
    let package = matching
        .next()
        .expect("Stage the exact pinned SDK package.");
    assert!(matching.next().is_none(), "Stage only the pinned release.");
    interpreter::bind(package, &Value::Null).unwrap()
}

fn names(declarations: &[Declaration]) -> Vec<&str> {
    declarations.iter().map(|row| row.name.as_str()).collect()
}

fn source(directory: &Path, name: &str, data: impl AsRef<[u8]>) {
    fs::create_dir_all(directory).unwrap();
    fs::write(directory.join(name), data).unwrap();
}

fn fixture(name: &str, answer: &str) -> String {
    format!(
        r#"from __future__ import annotations

import errno
from pathlib import Path
from blockether import vis

ext = vis.Extension({name:?}, description="Test a loose extension.", prompt="Use greet.")
base = Path(__file__).parent
message = (base / "message.txt").read_text()
try:
    (base / "write-check.txt").write_text("no")
except OSError as error:
    if error.errno not in (errno.EACCES, errno.EPERM, errno.EROFS):
        raise
else:
    raise AssertionError("the source directory is writable")
try:
    (base.parent / "outside-marker.txt").read_text()
except PermissionError:
    pass
except FileNotFoundError:
    # The Linux mount namespace hides the parent marker entirely.
    import sys
    if sys.platform != "linux":
        raise
else:
    raise AssertionError("the parent directory is readable")

async def greet() -> str:
    """Return the test message."""
    return {answer:?} + message

ext.expose(greet, name="greet")
"#
    )
}

#[tokio::test]
#[ignore = "needs the pinned SDK package and OS jail resources"]
async fn pinned_discovery_binds_frozen_sources_and_safe_repository_contributions() {
    let home = path("VIS_UPSYNC_RUNTIME_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let root_dir = scratch.0.join("project");
    let local = root_dir.join(".vis/extensions");
    source(&local, "good.py", fixture("hello", "old-"));
    source(&local, "message.txt", "sibling");
    source(
        &local,
        "bad.py",
        "raise RuntimeError('invalid declaration')",
    );
    source(&local, ".hidden.py", "raise RuntimeError('not discovered')");
    source(&local, "ignored.rb", "not part of this runtime");
    source(local.parent().unwrap(), "outside-marker.txt", "private");
    let runtime = Arc::new(pinned_package(&home));
    let (_, user) = crate::host::runtime::host_roots(&home).unwrap();
    let realm = ConfigSources {
        global: false,
        project: true,
    };
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let host = HostContext {
        store,
        session: "extension-proof".into(),
        attachments: Default::default(),
        gateway: Default::default(),
    };
    let scan = || pick(&home, &user, Some(&root_dir), realm, &runtime, &resources);
    let (rows, failures) = scan().await.unwrap();
    assert_eq!((rows.len(), failures.len()), (1, 1), "{failures:?}");
    let frozen = rows.into_iter().next().unwrap();
    let assert_declaration = |decl: &Declaration| {
        vis_testkit::validate_root_schema("extension", &decl.json).unwrap();
    };
    assert_declaration(&frozen.declaration);
    assert_eq!(
        frozen.declaration.json["implementations"],
        json!({(runtime.descriptor().id.clone()):"good.py"})
    );
    source(&local, "good.py", fixture("hello", "new-"));
    let (worker, bound, decl) = start(
        runtime.clone(),
        &resources,
        user.clone(),
        frozen,
        &host,
        StartOptions {
            specs: vec![],
            sources: realm,
            nested: None,
            automation_input: None,
            activity: None,
            worker_settings: HelloLimits::default(),
        },
    )
    .await
    .unwrap();
    let extensions = Extensions::with_worker(worker, bound, &decl);
    assert!(
        extensions.contains("greet"),
        "{}; {:?}",
        decl.json,
        extensions.names().map(|tool| tool.name).collect::<Vec<_>>()
    );
    assert!(!extensions.contains("hello/greet"));
    async fn invoke(extensions: &Extensions) -> Value {
        extensions
            .call("greet", Arguments::default())
            .await
            .unwrap()
    }
    assert_eq!(invoke(&extensions).await, "old-sibling");
    assert!(!local.join("write-check.txt").exists());
    let marker = local.parent().unwrap().join("outside-marker.txt");
    assert_eq!(fs::read_to_string(marker).unwrap(), "private");
    let (extensions, declarations, failures) = Extensions::load_report(
        home.clone(),
        Some(root_dir.clone()),
        &resources,
        realm,
        runtime.clone(),
        host.clone(),
    )
    .await
    .unwrap();
    assert_eq!(names(&declarations), ["hello"]);
    assert_eq!(failures.len(), 1);
    assert_eq!(invoke(&extensions).await, "new-sibling");

    let project = scratch.0.join("repository");
    let directory = project.join(".vis/extensions");
    source(&project.join("helpers"), "message.txt", "-value");
    let expected = ["first", "second", "third"];
    for name in expected {
        let group = format!(
            r#"from blockether import vis

from pathlib import Path

ext = vis.Extension({name:?}, description="Grouped test tools.", prompt="Use greet.", permissions={{
    "files": [{{"path": "${{root}}/helpers", "mode": "read", "reason": "Read the test message."}}]
}})

class Group:
    """Example tools."""

    @ext.method()
    async def greet(self) -> str:
        """Return the group name."""
        return {name:?} + (Path(__file__).resolve().parents[2] / "helpers/message.txt").read_text()

ext.expose(Group(), name={name:?})
"#
        );
        source(&directory, &format!("{name}.py"), group);
    }
    let (rows, failures) = pick(&home, &user, Some(&project), realm, &runtime, &resources)
        .await
        .unwrap();
    assert_eq!(failures.len(), 0);
    assert_eq!(rows.len(), 3);
    for row in &rows {
        assert_declaration(&row.declaration);
    }
    let (extensions, declarations, failures) =
        Extensions::load_report(home, Some(project), &resources, realm, runtime, host)
            .await
            .unwrap();
    assert!(failures.is_empty(), "{failures:?}");
    assert_eq!(names(&declarations), expected);
    for name in expected {
        let value = extensions
            .call(&format!("{name}.greet"), Arguments::default())
            .await
            .unwrap();
        assert_eq!(value, format!("{name}-value"));
    }
}

/// The contract accepted such a setting, and the gateway left it out without a message.
#[test]
fn a_setting_with_wrong_editor_options_is_refused_with_its_place() {
    let declaration = |slot: Value| {
        json!({"contract_version":2,"name":"fixture","description":"Fixture test.","tools":[],
            "version":"1","category":"tools","implementations":{"toy":"example.toy"},
            "settings":[{"id":"mode","label":"Mode","type":"object","default":{},
                "validate_fn":"check_mode","editor":"presets",
                "editor_options":{"slots":[slot],"builtin":[]}}]})
    };
    let whole = declaration(json!({"id":"finish","label":"Finish"}));
    assert_eq!(broken_part(&whole), None);
    let broken = declaration(json!({"id":"finish"}));
    let place = "Entry 1 of \"settings\"";
    assert_eq!(broken_part(&broken).as_deref(), Some(place));
    let mut unknown = whole;
    unknown["surprise"] = 1.into();
    let place = "The field \"surprise\"";
    assert_eq!(broken_part(&unknown).as_deref(), Some(place));
}

#[test]
fn native_declaration_rules_match_the_shared_contract_fixtures() {
    for name in ["extension-declaration", "extension-v2"] {
        let value = vis_testkit::load_fixture(name);
        assert_eq!(
            broken_part(&value).is_none(),
            vis_testkit::validate_root_schema("extension", &value).is_ok(),
            "{name}"
        );
    }
    for name in ["extension-invalid", "extension-v2-invalid"] {
        let fixture = vis_testkit::load_fixture(name);
        for (case, value) in fixture.as_object().unwrap() {
            assert_eq!(
                broken_part(value).is_none(),
                vis_testkit::validate_root_schema("extension", value).is_ok(),
                "{name}/{case}"
            );
        }
    }
    let mut value = json!({"contract_version":2,"name":"fixture","description":"Fixture test.","tools":[],"version":"1","category":"tools",
        "implementations":{"toy":"example.toy"}});
    assert!(validate("toy", "example.toy", value.clone()).is_ok());
    assert!(validate("other", "example.toy", value.clone()).is_err());
    assert!(validate("toy", "wrong.toy", value.clone()).is_err());
    value["runtime"] = "different-runtime".into();
    assert!(validate("toy", "example.toy", value.clone()).is_err());
    value["runtime"] = "toy".into();
    assert!(validate("toy", "example.toy", value.clone()).is_ok());
    let every = |seconds| {
        json!([{"key":"tick", "name":"Tick", "handler":"tick",
            "triggers":[{"kind":"every", "seconds":seconds}]}])
    };
    value["automations"] = every(3600);
    assert!(validate("toy", "example.toy", value.clone()).is_ok());
    value["automations"] = every(5);
    let error = validate("toy", "example.toy", value.clone()).unwrap_err();
    assert_eq!(
        error.to_string(),
        "Entry 1 of \"automations\" does not follow the extension contract."
    );
    value["automations"] = json!([]);
    value["tools"] =
        json!([{"id":"tool","doc":"Explain.","parameters":[],"result":{"type":"unknown"}}]);
    assert!(validate("toy", "example.toy", value.clone()).is_err());
}

#[tokio::test]
#[ignore = "needs the pinned SDK worker and OS jail"]
async fn pinned_discovery_honors_scope_globs_reload_and_manifest_precedence() {
    use super::super::super::{InstallHost, InstallOptions, symlink};

    let staged = path("VIS_UPSYNC_RUNTIME_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(crate::server::NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let home = scratch.0.join("state");
    let root_dir = scratch.0.join("project");
    let global = home.join("extensions");
    let project = root_dir.join(".vis/extensions");
    let explicit = root_dir.join("glob/pack");
    crate::host::runtime::proof::disable_compiler_workers(
        &home,
        &["vis-lang-javascript", "vis-lang-python"],
    );
    let greet = |prefix| {
        format!(
            "from __future__ import annotations\nfrom blockether import vis\next = vis.Extension('hello', description={prefix:?}, prompt='Use greet.')\nasync def greet() -> str:\n    \"\"\"Return the test message.\"\"\"\n    return {prefix:?}\next.expose(greet, name='greet')\n"
        )
    };
    source(&global, "global.py", greet("global"));
    symlink(staged.join("runtimes"), home.join("runtimes")).unwrap();
    source(&project, "project.py", greet("project"));
    source(&project, "test_skip.py", "raise RuntimeError('excluded')");
    source(&explicit, "extension.py", greet("explicit"));
    source(
        &root_dir,
        "vis.yaml",
        "extensions:\n  packed:\n    source: 'glob/*'\n",
    );
    let runtime = Arc::new(pinned_package(&staged));
    let (_, user) = crate::host::runtime::host_roots(&home).unwrap();
    let realm = ConfigSources::default();
    // The cache belongs to the process: a reload in another test clears it.
    let cached = || {
        let cache = CACHE.lock();
        let own = |row: &&(Identity, Declaration, usize)| row.0.file.starts_with(&scratch.0);
        (cache.epoch, cache.declarations.iter().filter(own).count())
    };
    let scan = async || loop {
        let (epoch, _) = cached();
        let found = pick(&home, &user, Some(&root_dir), realm, &runtime, &resources).await;
        let (after, count) = cached();
        if after == epoch {
            return (found.unwrap(), count);
        }
    };
    let ((rows, failures), count) = scan().await;
    assert!(failures.is_empty(), "{failures:?}");
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].declaration.description, "explicit");
    assert_eq!(rows[0].source_dir.as_ref(), Some(&explicit));
    assert!(rows[0].project);
    assert_eq!(count, 3);
    let ((rows, failures), count) = scan().await;
    assert_eq!(failures.len(), 0);
    assert_eq!(rows[0].declaration.description, "explicit");
    assert_eq!(count, 3);
    clear();
    assert_eq!(cached().1, 0);

    let manifest = scratch.0.join("manifest");
    source(&manifest, "vis-extension.json", serde_json::to_vec(&json!({
        "name":"hello","version":"1.0.0","description":"Reviewed package.","category":"tools","prompt":"Use greet.",
        "contract_version":2,"implementations":{(runtime.descriptor().id.clone()):"greeter.py"},
        "tools":[{"id":"greet","doc":"Return a greeting.","parameters":[],"result":{"type":"string"}}]
    })).unwrap());
    source(
        &manifest,
        "greeter.py",
        "async def greet():\n    return 'manifest'\n",
    );
    let (state, operator, jail, packages, stage) = (
        home.clone(),
        user.clone(),
        resources.clone(),
        project.join(".runtimes").join(&runtime.descriptor().id),
        staged.clone(),
    );
    tokio::task::spawn_blocking(move || {
        InstallHost {
            home: &state,
            user: &operator,
            resources: &jail,
            catalog: &state.join("extension-approvals"),
            runtime: pinned_package(&stage),
            artifact_limit: (256, 8 << 20),
        }
        .install_with(&packages, &manifest, InstallOptions::default())
        .unwrap();
    })
    .await
    .unwrap();
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let (extensions, declarations, failures) = Extensions::load_report(
        home,
        Some(root_dir),
        &resources,
        realm,
        runtime,
        HostContext {
            store,
            session: "manifest-proof".into(),
            attachments: Default::default(),
            gateway: Default::default(),
        },
    )
    .await
    .unwrap();
    assert_eq!(failures.len(), 0);
    assert_eq!(names(&declarations), ["hello"]);
    assert!(!extensions.contains("greet"));
    let value = extensions
        .call("hello/greet", Arguments::default())
        .await
        .unwrap();
    assert_eq!(value, "manifest");
}

#[tokio::test]
#[ignore = "needs both pinned extension worker packages and OS jail resources"]
async fn pinned_workers_call_scoped_metadata_services() {
    prove_metadata().await;
}

async fn prove_metadata() {
    use crate::server::{NativeClock, NativeRandom, NativeSpawner};
    use std::time::Instant;
    use vis_contract::provider::ModelsCatalog;
    use vis_gateway_core::{
        Gateway, Ports,
        ports::Readiness,
        services::{
            ApiFuture, ProviderAnswer, ProviderOp, ProviderRoutes, ProviderTarget, Services,
        },
        testing::catalog_model,
    };

    struct Catalog;
    impl ProviderRoutes for Catalog {
        fn provider(&self, op: ProviderOp, _: ProviderTarget) -> ApiFuture<'_, ProviderAnswer> {
            assert_eq!(op, ProviderOp::Catalog);
            Box::pin(async {
                let models = vec![
                    catalog_model("one", "unavailable", false),
                    catalog_model("one", "wanted", true),
                    catalog_model("two", "other", true),
                ];
                let providers = Vec::new();
                Ok(ModelsCatalog { providers, models }.into())
            })
        }
    }

    let home = path("VIS_UPSYNC_RUNTIME_HOME").canonical().unwrap();
    let resources = path("VIS_GATEWAY_RESOURCES").canonical().unwrap();
    let root = env::temp_dir()
        .canonical()
        .unwrap()
        .join(NativeRandom.uuid().unwrap());
    fs::create_dir(&root).unwrap();
    let scratch = Scratch(root);
    let snapshot_dir = scratch.0.join("source");
    let work_dir = scratch.0.join("work");
    fs::create_dir(&work_dir).unwrap();
    let (_, user) = crate::host::runtime::host_roots(&home).unwrap();
    let (store, opened, _) = NativeStore::start(":memory:".into(), scratch.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let gateway = Arc::new(Gateway::with_services(
        Default::default(),
        Ports {
            clock: Arc::new(NativeClock(Instant::now())),
            random: Arc::new(NativeRandom),
            spawner: Arc::new(NativeSpawner),
        },
        Readiness::Ready,
        Services {
            store: Arc::new(store.clone()),
            providers: Arc::new(Catalog),
            ..Default::default()
        },
    ));
    let host = HostContext {
        store,
        session: "metadata-proof".into(),
        attachments: Default::default(),
        gateway: Arc::downgrade(&gateway),
    };
    let mut runtimes = discover_installed(&home).unwrap();
    let inventory: Value = serde_json::from_str(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../../tests/sdk/extension-services.json"
    )))
    .unwrap();
    let (external, probes) = runtimes
        .iter()
        .find_map(|runtime| {
            let data = fs::read(runtime.root().join("vis-tests.json")).ok()?;
            let probes: Value = serde_json::from_slice(&data).unwrap();
            probes.get("services")?;
            Some((runtime.descriptor().id.clone(), probes))
        })
        .expect("staged runtime with SDK service probes");
    let proof = &probes["services"];
    let file = proof["file"].as_str().unwrap();
    assert_eq!(
        Path::new(file).file_name().and_then(|v| v.to_str()),
        Some(file)
    );
    for (service, file, entry, code, result, want) in [
        (
            "log",
            "proof.py",
            "proof.py",
            r#"from blockether import vis
from blockether.vis._binding import get
ext = vis.Extension()

@ext.tool(name="proof")
async def proof() -> str:
    """Call a logging service."""
    get("sync").backend.log("info", "Metadata service proof", None)
    return "logged"

"#,
            "string",
            json!("logged"),
        ),
        (
            "temp-dir",
            proof["file"].as_str().unwrap(),
            proof["entry"].as_str().unwrap(),
            proof["code"].as_str().unwrap(),
            "array",
            json!([{"session_id":"metadata-proof", "turn":1, "is_child":false}, 1, "wanted"]),
        ),
    ] {
        let id = inventory
            .as_object()
            .unwrap()
            .iter()
            .find_map(|(id, row)| {
                row["emitted"]
                    .as_array()?
                    .iter()
                    .any(|name| name == service)
                    .then_some(id)
            })
            .unwrap();
        let id = if id == "external" { &external } else { id };
        let settings = if *id == external {
            json!({"runtime_settings":{(id.clone()):
                {"interpreter":path("VIS_TEST_EXTERNAL_INTERPRETER")}}})
        } else {
            Value::Null
        };
        let idx = runtimes
            .iter()
            .position(|runtime| runtime.descriptor().id == *id)
            .unwrap();
        let runtime = Arc::new(interpreter::bind(runtimes.swap_remove(idx), &settings).unwrap());
        // The worker before this one took its scratch directory with it.
        fs::create_dir_all(&work_dir).unwrap();
        source(&snapshot_dir, file, code);
        let (worker, bound, declaration) = start(runtime, &resources, user.clone(), Snapshot {
            id: NativeRandom.uuid().unwrap(),
            scratch: Scratch(work_dir.clone()),
            root: snapshot_dir.clone(),
            installed: snapshot_dir.join(file),
            declaration: manifest::declared(json!({"contract_version":2, "implementations":{(id):entry}, "name":"metadata", "description":"Test metadata services.", "permissions":{"env":["PATH"]}, "tools":[{"id":"proof", "doc":"Call a metadata service.", "parameters":[], "result":{"type":result}}]})),
            implementation: entry.into(),
            native_entry: None,
            built_in: None,
            prepared: Object::new(),
            policy: Policy { enabled: true, ..Default::default() },
            session_root: None,
            project: false,
            source_dir: None,
            loose_review: None,
            state_directory: None,
            vis_home: None,
            programs: BTreeMap::new(),
            host_programs: BTreeMap::new(),
        }, &host, StartOptions { specs: vec![], sources: ConfigSources::default(), nested: None, automation_input: None, activity: None, worker_settings: HelloLimits::default() }).await.unwrap();
        let extensions = Extensions::with_worker(worker, bound, &declaration);
        let value = extensions
            .call("metadata/proof", Arguments::default())
            .await
            .unwrap();
        if service == "temp-dir" {
            let mut rows = value.as_array().unwrap().clone();
            let dir = rows.pop().unwrap();
            vis_testkit::assert_schema(
                "extension-host",
                "temp-dir_service",
                &json!({"payload": null, "result": dir}),
            );
            let dir = Path::new(dir.as_str().unwrap());
            assert_eq!(dir.parent(), Some(work_dir.as_path()));
            tokio::time::timeout(std::time::Duration::from_secs(3), async {
                while dir.exists() {
                    tokio::time::sleep(std::time::Duration::from_millis(10)).await;
                }
            })
            .await
            .unwrap();
            assert_eq!(Value::Array(rows), want, "{id}");
            let notices = gateway.events().take_notices("metadata-proof");
            assert_eq!(notices.len(), 1);
            let notice = &notices[0];
            assert_eq!(notice.text, "Worker notice");
            assert_eq!(notice.extension.as_deref(), Some("metadata"));
            assert_eq!(notice.level, NoticeLevel::Success);
            assert_eq!(notice.scope, Reach::Session);
            assert_eq!(notice.notice_id.as_deref(), Some("metadata-test"));
        } else {
            assert_eq!(value, want, "{id}");
        }
        drop(extensions);
        fs::create_dir_all(&work_dir).unwrap();
    }
}
