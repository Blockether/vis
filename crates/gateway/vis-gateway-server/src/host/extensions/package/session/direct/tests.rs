use super::*;
use vis_gateway_core::extensions::{
    capabilities::{Effects, Helper, Limits, Manifest, Provider, Target},
    packages::{Key, Scope},
};

fn permit(
    context: Context,
    exportable: bool,
    helpers: &[Helper],
    sha256: [u8; 32],
    tree: &str,
) -> io::Result<Permit> {
    let package = Key {
        scope: Scope::Global,
        runtime: "native".into(),
        name: "probe".into(),
    };
    let permissions = BTreeSet::new();
    let manifest = Manifest {
        provider: Provider {
            gateway: "gateway",
            owner: "provider",
            package: &package,
        },
        version: "1.0.0",
        sha256,
        requested_host_permissions: &permissions,
    };
    let one = std::num::NonZeroU64::MIN;
    let schema = Object::from_iter([("type".into(), json!("object"))]);
    let reviewed = Descriptor {
        export_id: "sample",
        manifest,
        operation: "echo",
        arguments: &BTreeMap::new(),
        input_schema: &schema,
        output_schema: &schema,
        limits: Limits {
            input_bytes: one,
            output_bytes: one,
            timeout_ms: one,
            calls: one,
            concurrent_calls: one,
        },
        effects: Effects::Pure,
        direct: true,
        deterministic: true,
        idempotent: true,
    };
    Permit::review(
        &reviewed,
        &ToolReview {
            reviewed,
            exportable,
            target: Target::OwnedOperation,
            helpers: Some(helpers),
        },
        &Installation {
            reviewed: manifest,
            approved_host_permissions: &permissions,
        },
        &Delegation {
            reviewed,
            boundary: context.boundary,
            require_jail: false,
        },
        context,
        tree,
    )
}

#[test]
fn no_implicit_export_or_weaker_hop() {
    for boundary in [
        Boundary::Federated,
        Boundary::OtherUserLocal,
        Boundary::SameUserLocal,
    ] {
        let check = |jail_configured, jail_available, exportable, helpers: &[Helper]| {
            permit(
                Context {
                    boundary,
                    jail_configured,
                    jail_available,
                },
                exportable,
                helpers,
                [0; 32],
                "tree",
            )
            .map(|p| p.isolation)
            .ok()
        };
        assert_eq!(
            check(false, true, true, &[]),
            (boundary == Boundary::SameUserLocal).then_some(Isolation::LocalUnjailed)
        );
        assert_eq!(
            check(true, true, true, &[]),
            cfg!(target_os = "macos").then_some(Isolation::Jailed)
        );
        assert_eq!(check(false, true, false, &[]), None);
        assert_eq!(check(true, false, true, &[]), None);
        for helper in [
            Helper::Jailed,
            Helper::LocalUnjailed,
            Helper::ForwardedTool,
            Helper::ArbitraryExecution,
        ] {
            assert_eq!(check(true, true, true, &[helper]), None);
        }
    }
}

#[cfg(target_os = "macos")]
fn snapshot(probe: &Path) -> Snapshot {
    let (id, base) = crate::host::runtime::scratch::create("vis-ext-").unwrap();
    let scratch = Scratch(base);
    fs::write(scratch.0.join("secret"), "canary").unwrap();
    let root = scratch.0.join("snapshot");
    fs::create_dir(&root).unwrap();
    let entry = root.join("worker");
    fs::copy(probe, &entry).unwrap();
    let declaration = json!({"name":"probe","version":"1.0.0","implementations":{"native":{"entry":"worker","protocol":{"min":1,"max":1}}},"tools":[{"id":"echo"}]});
    let installed = root.join("vis-extension.json");
    fs::write(&installed, declaration.to_string()).unwrap();
    Snapshot {
        id,
        scratch,
        root,
        installed,
        declaration,
        implementation: "worker".into(),
        native_entry: Some(entry),
        prepared: Object::new(),
        policy: Policy::default(),
        session_root: None,
        project: false,
        source_dir: None,
        loose_review: None,
        state_directory: None,
        vis_home: None,
        programs: BTreeMap::new(),
        host_programs: BTreeMap::new(),
    }
}

#[cfg(target_os = "macos")]
#[tokio::test]
#[ignore = "requires pinned VIS_JAIL_TEST_RESOURCES and macOS cc"]
async fn real_leaf_rechecks_before_spawn_and_call_and_rejects_all_callbacks() {
    use std::sync::atomic::{AtomicUsize, Ordering};
    let resources = PathBuf::from(env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap());
    let build = Scratch(crate::host::runtime::scratch::create("vis-ext-").unwrap().1);
    let source = build.0.join("probe.c");
    let probe = build.0.join("probe");
    fs::write(&source, include_str!("probe.c")).unwrap();
    assert!(
        Command::new("/usr/bin/cc")
            .arg(source)
            .arg("-o")
            .arg(&probe)
            .status()
            .unwrap()
            .success()
    );
    let mut sibling = Command::new(&probe)
        .arg("wait")
        .env_clear()
        .env("PROBE_TOKEN", "synthetic")
        .stdin(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    assert!(
        Command::new(&probe)
            .arg("control")
            .arg(sibling.id().to_string())
            .env_clear()
            .status()
            .unwrap()
            .success()
    );
    for (case, revoke) in [
        ("admit", 0),
        ("spawn", 1),
        ("dispatch", 4),
        ("scope", usize::MAX),
        ("limits", usize::MAX),
        ("tamper", usize::MAX),
        ("missing", usize::MAX),
        ("success", usize::MAX),
    ] {
        let snapshot = snapshot(&probe);
        let tree = tree_digest(&snapshot.root).unwrap();
        if case == "tamper" {
            fs::write(snapshot.root.join("extra"), "not approved").unwrap();
        }
        let hash = vis_codec::etag::sha256(&fs::read(&snapshot.installed).unwrap());
        let count = AtomicUsize::new(0);
        let review = Arc::new(move || {
            let step = count.fetch_add(1, Ordering::SeqCst);
            let mut current = permit(
                Context {
                    boundary: Boundary::Federated,
                    jail_configured: true,
                    jail_available: true,
                },
                step != revoke,
                &[],
                hash,
                &tree,
            )?;
            if step > 0 {
                match case {
                    "scope" => current.package.scope = Scope::Project("other".into()),
                    "limits" => current.limits.calls = 2.try_into().unwrap(),
                    _ => {}
                }
            }
            Ok(current)
        });
        let result = invoke(
            &snapshot,
            if case == "missing" {
                &build.0
            } else {
                &resources
            },
            review,
            CallId("probe".into()),
            Object::from_iter([("pid".into(), json!(sibling.id()))]),
        )
        .await;
        let run = snapshot.scratch.0.join("direct");
        for name in [
            "started",
            "confined",
            "called",
            "private",
            "child",
            "shell",
            "../outside",
        ] {
            let expected = match name {
                "started" | "confined" => matches!(case, "dispatch" | "success"),
                "called" | "private" => case == "success",
                _ => false,
            };
            assert_eq!(
                run.join(name).exists(),
                expected,
                "{name} case={case}: {result:?}"
            );
        }
        if case == "success" {
            assert_eq!(result.unwrap(), json!("done"));
        } else {
            assert!(result.is_err());
        }
    }
    assert!(sibling.wait().unwrap().success());
}
