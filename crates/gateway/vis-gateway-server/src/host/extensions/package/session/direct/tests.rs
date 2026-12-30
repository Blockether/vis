use super::approval::{Authority, Cache, Current, Epoch, Grant, Layer, Resource, Review};
use super::*;
use vis_gateway_core::membership::Actor;
pub(super) mod approval;
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
mod dispatch_tests;
use vis_gateway_core::extensions::{
    capabilities::{Effects, Execution, Helper, Limits, Manifest, Provider, Target},
    packages::{Key, Scope},
};

use vis_gateway_core::extensions::capabilities::arguments::Argument;

fn permit(
    context: Context,
    exportable: bool,
    helpers: &[Helper],
    sha256: [u8; 32],
    tree: &str,
) -> io::Result<Permit> {
    permit_for(
        context,
        exportable,
        helpers,
        sha256,
        tree,
        "provider",
        Argument::CallerScalar,
    )
}

fn permit_for(
    context: Context,
    exportable: bool,
    helpers: &[Helper],
    sha256: [u8; 32],
    tree: &str,
    owner: &str,
    argument: Argument,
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
            owner,
            package: &package,
        },
        version: "1.0.0",
        sha256,
        requested_host_permissions: &permissions,
    };
    let one = std::num::NonZeroU64::MIN;
    let schema = json!({"type":"object","properties":{"pid":{"type":"integer"}},"required":["pid"],"additionalProperties":false});
    let output = json!({"type":"string","enum":["done"]});
    let reviewed = Descriptor {
        export_id: "sample",
        manifest,
        operation: "echo",
        arguments: &BTreeMap::from([("pid".into(), argument)]),
        input_schema: schema.as_object().unwrap(),
        output_schema: output.as_object().unwrap(),
        limits: Limits {
            input_bytes: 64.try_into().unwrap(),
            output_bytes: 6.try_into().unwrap(),
            timeout_ms: 10_000.try_into().unwrap(),
            calls: one,
            concurrent_calls: one,
        },
        effects: Effects::Pure,
        execution: Execution::Direct,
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
            (cfg!(any(target_arch = "aarch64", target_arch = "x86_64"))
                && (cfg!(target_os = "macos")
                    || (cfg!(target_os = "linux") && vis_tools::jail::userns::proxy_available())))
            .then_some(Isolation::Jailed)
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

#[cfg(all(
    target_os = "linux",
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
#[test]
#[ignore = "requires pinned VIS_JAIL_TEST_RESOURCES on a Landlock-only host"]
fn unavailable_namespaces_refuse_leaf_before_authorization() {
    assert!(!vis_tools::jail::userns::proxy_available());
    let resources = PathBuf::from(env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap());
    let snapshot = snapshot(Path::new("/bin/true"));
    let run = snapshot.scratch.0.join("denied");
    fs::create_dir(&run).unwrap();
    let jail = Jail::load(&resources, &run).unwrap();
    let entry = snapshot.native_entry.as_ref().unwrap();
    let result = jail.spawn_leaf(entry, &run, || -> io::Result<()> {
        panic!("unsupported leaf reached launch authorization")
    });
    assert_eq!(result.unwrap_err().kind(), io::ErrorKind::Unsupported);
    assert!(run.read_dir().unwrap().next().is_none());
}

#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
fn snapshot(probe: &Path) -> Snapshot {
    let (id, base) = crate::host::runtime::scratch::create("vis-ext-").unwrap();
    let scratch = Scratch(base);
    fs::write(scratch.0.join("secret"), "canary").unwrap();
    let root = scratch.0.join("snapshot");
    fs::create_dir(&root).unwrap();
    let entry = root.join("worker");
    fs::copy(probe, &entry).unwrap();
    let declaration = manifest::filled(
        json!({"name":"probe","version":"1.0.0","implementations":{"native":{"entry":"worker","protocol":{"min":1,"max":1}}},"tools":[{"id":"echo"}]}),
    );
    let installed = root.join("vis-extension.json");
    fs::write(&installed, declaration.to_string()).unwrap();
    Snapshot {
        id,
        scratch,
        root,
        installed,
        declaration: manifest::declared(declaration),
        implementation: "worker".into(),
        native_entry: Some(entry),
        built_in: None,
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

#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
fn stalled_reader(resources: &Path, probe: &Path) {
    use std::io::Write;
    let snapshot = snapshot(probe);
    let run = snapshot.scratch.0.join("stall");
    fs::create_dir(&run).unwrap();
    let jail = Jail::load(resources, &run).unwrap();
    let mut worker = jail
        .spawn_leaf(snapshot.native_entry.as_ref().unwrap(), &run, || Ok(()))
        .unwrap();
    let mut cache = Cache::default();
    let review = approval::valid(10);
    cache.approve(review().unwrap(), 50, &review).unwrap();
    let mut input = Input {
        pipe: worker.take_control().unwrap().write,
        queued: Arc::new(cache.queue(review).unwrap()),
    };
    input.write_all(b"hello stall\n").unwrap();
    let err = input.write_all(&vec![0; 2 * 1024 * 1024]).unwrap_err();
    assert_eq!(err.kind(), io::ErrorKind::WouldBlock);
    cache.revoke();
    assert_eq!(
        input.write(b"late").unwrap_err().kind(),
        io::ErrorKind::PermissionDenied
    );
}

#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
#[tokio::test]
#[ignore = "requires pinned VIS_JAIL_TEST_RESOURCES and cc (Linux requires user namespaces)"]
async fn real_leaf_rechecks_before_spawn_and_call_and_rejects_all_callbacks() {
    use std::sync::atomic::{AtomicUsize, Ordering};
    let resources = PathBuf::from(env::var_os("VIS_JAIL_TEST_RESOURCES").unwrap());
    let build = Scratch(crate::host::runtime::scratch::create("vis-ext-").unwrap().1);
    let source = build.0.join("probe.c");
    let probe = build.0.join("probe");
    fs::write(&source, include_str!("probe.c")).unwrap();
    assert!(
        Command::new("/usr/bin/cc")
            .arg("-pthread")
            .arg(source)
            .arg("-o")
            .arg(&probe)
            .status()
            .unwrap()
            .success()
    );
    stalled_reader(&resources, &probe);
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
    dispatch_tests::exercise(&resources, &probe, sibling.id()).await;
    for (case, revoke) in [
        ("admit", 3),
        ("spawn", 4),
        ("dispatch", usize::MAX),
        ("queued", usize::MAX),
        ("delivery", usize::MAX),
        ("scope", usize::MAX),
        ("limits", usize::MAX),
        ("tamper", usize::MAX),
        ("missing", usize::MAX),
        ("malformed", usize::MAX),
        ("oversized", usize::MAX),
        ("unapproved", usize::MAX),
        ("private_id", usize::MAX),
        ("success", usize::MAX),
    ] {
        let snapshot = snapshot(&probe);
        let tree = tree_digest(&snapshot.root).unwrap();
        if case == "tamper" {
            fs::write(snapshot.root.join("extra"), "not approved").unwrap();
        }
        let hash = vis_codec::etag::sha256(&fs::read(&snapshot.installed).unwrap());
        // Periodic checks while the worker is silent must not advance the trace.
        let binding = snapshot.scratch.0.join("direct/binding");
        let completed = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let ready = completed.clone();
        let count = AtomicUsize::new(0);
        let review: Review = Arc::new(move || {
            let step = count.fetch_add(1, Ordering::SeqCst);
            let mut current = permit(
                Context {
                    boundary: Boundary::Federated,
                    jail_configured: true,
                    jail_available: true,
                },
                step != revoke && !(case == "dispatch" && binding.exists()),
                &[],
                hash,
                &tree,
            )?;
            if case == "oversized" {
                current.limits.output_bytes = 5.try_into().unwrap();
            }
            if case == "private_id" {
                current.output = json!({"type":"integer","enum":[1,2]})
                    .as_object()
                    .unwrap()
                    .clone();
            }
            if case == "unapproved" {
                current.output.insert("enum".into(), json!(["other"]));
            }
            if step > 3 {
                match case {
                    "scope" => current.package.scope = Scope::Project("other".into()),
                    "limits" => current.limits.calls = 2.try_into().unwrap(),
                    _ => {}
                }
            }
            let mut authority = approval::authority(&current, "remote", "provider");
            if case == "queued" && step >= 3 {
                authority.grants.get_mut(&Layer::Export).unwrap().revision = 2.try_into().unwrap();
            }
            if case == "delivery" && ready.load(Ordering::SeqCst) {
                authority.grants.remove(&Layer::Policy);
            }
            Current::new(current, authority, 10)
        });
        let mut cache = Cache::isolated();
        cache.approve(review().unwrap(), 50, &review).unwrap();
        let queued = cache.queue(review).unwrap();
        let result = async {
            let pending = dispatch::Pending::prepare(
                audit::Attempt::begin(&dispatch::Target {
                    caller: queued.caller(),
                    gateway: "gateway",
                    owner: "provider",
                    export: "sample",
                })?,
                queued,
                &snapshot,
                if case == "missing" {
                    &build.0
                } else {
                    &resources
                },
                &serde_json::to_vec(&if case == "malformed" {
                    json!({"pid":"1"})
                } else {
                    json!({"pid":sibling.id()})
                })
                .unwrap(),
            )?;
            let done = pending
                .run(CallId(
                    if case == "private_id" { case } else { "probe" }.into(),
                ))
                .await?;
            completed.store(true, Ordering::SeqCst);
            done.finish()
        }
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
                "started" | "confined" => matches!(
                    case,
                    "dispatch" | "delivery" | "success" | "oversized" | "unapproved" | "private_id"
                ),
                "called" | "private" => {
                    matches!(
                        case,
                        "delivery" | "success" | "oversized" | "unapproved" | "private_id"
                    )
                }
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
