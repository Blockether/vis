//! Private browser rehearsal. The supervisor pins the fixture before launching
//! the gateway. The browser never supplies a worker, a tool or its arguments.
use super::approval::{Authority, Cache, Current, Epoch, Grant, Layer, Resource, Review};
use super::*;
use std::num::NonZeroU64;
use vis_gateway_core::extensions::{
    capabilities::{Execution, Manifest, Provider, Target, arguments::Argument},
    packages::Scope,
};
use vis_gateway_core::membership::Actor;

pub(crate) struct Check<'a> {
    pub home: &'a Path,
    pub gateway: String,
    pub subject: String,
    pub owner: String,
    pub space: String,
    pub expires_at: u64,
    pub member: tokio::sync::watch::Receiver<()>,
}

const OP: &str = "verify_total";
const NAME: &str = "report";
const FIELDS: [&str; 3] = ["total", "previous", "increase"];

pub(crate) fn build(home: &Path) -> io::Result<String> {
    let source = home.join("report.c");
    let worker = home.join("report-worker");
    fs::write(&source, include_str!("report.c"))?;
    if !Command::new("/usr/bin/cc")
        .arg(source)
        .arg("-o")
        .arg(&worker)
        .status()?
        .success()
    {
        return Err(denied());
    }
    Ok(vis_codec::etag::sha256_hex(&fs::read(worker)?))
}

fn snapshot(home: &Path) -> io::Result<Snapshot> {
    let (id, base) = crate::host::runtime::scratch::create("vis-ext-")?;
    let scratch = Scratch(base);
    let root = scratch.0.join("snapshot");
    fs::create_dir(&root)?;
    let entry = root.join("worker");
    fs::copy(home.join("report-worker"), &entry)?;
    if vis_codec::etag::sha256_hex(&fs::read(&entry)?)
        != env::var("VIS_REPORT_DIGEST").map_err(|_| denied())?
    {
        return Err(denied());
    }
    let declaration = json!({"name":NAME,"version":"1.0.0","implementations":{"native":{"entry":"worker","protocol":{"min":1,"max":1}}},"tools":[{"id":OP}]});
    let installed = root.join("vis-extension.json");
    fs::write(&installed, declaration.to_string())?;
    Ok(Snapshot {
        id,
        scratch,
        root,
        installed,
        declaration,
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
    })
}

fn permit(gateway: &str, owner: &str, sha256: [u8; 32], tree: &str) -> io::Result<Permit> {
    let package = Key {
        scope: Scope::Global,
        runtime: "native".into(),
        name: NAME.into(),
    };
    let permissions = BTreeSet::new();
    let manifest = Manifest {
        provider: Provider {
            gateway,
            owner,
            package: &package,
        },
        version: "1.0.0",
        sha256,
        requested_host_permissions: &permissions,
    };
    let fields = FIELDS
        .map(|name| (name.to_owned(), Argument::CallerScalar))
        .into_iter()
        .collect();
    let properties =
        Object::from_iter(FIELDS.map(|name| (name.to_owned(), json!({"type":"integer"}))));
    let input = json!({"type":"object","properties":properties,"required":FIELDS,"additionalProperties":false});
    let output = json!({"type":"string","enum":["verified","mismatch"]});
    let reviewed = Descriptor {
        export_id: NAME,
        manifest,
        operation: OP,
        arguments: &fields,
        input_schema: input.as_object().unwrap(),
        output_schema: output.as_object().unwrap(),
        limits: Limits {
            input_bytes: 128.try_into().unwrap(),
            output_bytes: 16.try_into().unwrap(),
            timeout_ms: 10_000.try_into().unwrap(),
            calls: NonZeroU64::MIN,
            concurrent_calls: NonZeroU64::MIN,
        },
        effects: Effects::Pure,
        execution: Execution::Direct,
        deterministic: true,
        idempotent: true,
    };
    let boundary = Boundary::OtherUserLocal;
    Permit::review(
        &reviewed,
        &ToolReview {
            reviewed,
            exportable: true,
            target: Target::OwnedOperation,
            helpers: Some(&[]),
        },
        &Installation {
            reviewed: manifest,
            approved_host_permissions: &permissions,
        },
        &Delegation {
            reviewed,
            boundary,
            require_jail: true,
        },
        Context {
            boundary,
            jail_configured: true,
            jail_available: true,
        },
        tree,
    )
}

fn parse(bytes: &[u8]) -> io::Result<[u64; 3]> {
    let (total, terms) = std::str::from_utf8(bytes)
        .ok()
        .and_then(|s| s.strip_prefix("Account activations: "))
        .and_then(|s| s.strip_suffix(')'))
        .and_then(|s| s.split_once(" ("))
        .ok_or_else(denied)?;
    let (previous, increase) = terms.split_once(" + ").ok_or_else(denied)?;
    let number = |s: &str| {
        s.parse::<u64>()
            .ok()
            .filter(|n| *n <= 1_000_000 && n.to_string() == s)
            .ok_or_else(denied)
    };
    Ok([number(total)?, number(previous)?, number(increase)?])
}

pub(crate) async fn run(check: Check<'_>, bytes: &[u8]) -> io::Result<u64> {
    let [total, previous, increase] = parse(bytes)?;
    let Check {
        home,
        gateway,
        subject,
        owner,
        space,
        expires_at,
        mut member,
    } = check;
    let snapshot = snapshot(home)?;
    let resources = PathBuf::from(env::var_os("VIS_JAIL_TEST_RESOURCES").ok_or_else(denied)?);
    let hash = vis_codec::etag::sha256(&fs::read(&snapshot.installed)?);
    let tree = tree_digest(&snapshot.root)?;
    let provider = owner.clone();
    let caller = Actor::User {
        audience: &gateway,
        subject: &subject,
    };
    let target = dispatch::Target {
        caller,
        gateway: &gateway,
        owner: &owner,
        export: NAME,
    };
    let epoch = Epoch::new();
    let live = member.clone();
    let origin = gateway.clone();
    let reader = subject.clone();
    let resource = Resource::Space(space);
    // Synthetic grants are scoped to this one private rehearsal and delivery.
    let review: Review = Arc::new(move || {
        if !matches!(live.has_changed(), Ok(false)) {
            return Err(denied());
        }
        let permit = permit(&origin, &provider, hash, &tree)?;
        let grants = Layer::ALL
            .into_iter()
            .map(|layer| {
                (
                    layer,
                    Grant {
                        origin: origin.clone(),
                        subject: reader.clone(),
                        resource: resource.clone(),
                        provider: permit.provider.clone(),
                        export: permit.export.clone(),
                        package: permit.package.clone(),
                        manifest: permit.manifest,
                        operation: permit.operation.clone(),
                        require_jail: true,
                        revision: NonZeroU64::MIN,
                        expires_at,
                    },
                )
            })
            .collect();
        Current::new(
            permit,
            Authority {
                epoch: epoch.clone(),
                actor: Actor::User {
                    audience: &origin,
                    subject: &reader,
                },
                origin: &origin,
                target: &origin,
                resource: resource.clone(),
                grants,
                handle: None,
                expires_at,
            },
            crate::server::wall_ms(),
        )
    });
    let mut cache = Cache::default();
    cache.approve(review()?, expires_at, &review)?;
    let raw = serde_json::to_vec(&json!({"total":total,"previous":previous,"increase":increase}))?;
    let pending = dispatch::queue(target, &cache, review, &snapshot, &resources, &raw)?;
    let id = pending.invocation_id().to_owned();
    let completion = tokio::select! {
        biased;
        _=member.changed()=>return Err(denied()),
        result=pending.dispatch()=>result?,
    };
    if completion.finish()? != "verified" {
        return Err(denied());
    }
    let receipts = serde_json::to_value(audit::records()?)?;
    assert!(receipts.as_array().unwrap().iter().any(|receipt| {
        receipt["invocation_id"] == id
            && receipt["decision"] == "Admitted"
            && receipt["outcome"] == "Delivered"
    }));
    Ok(total)
}

#[test]
fn report_accepts_only_the_expected_numeric_fields() {
    assert_eq!(
        parse(b"Account activations: 42 (35 + 7)").unwrap(),
        [42, 35, 7]
    );
    for bad in [
        "Account activations: 42 (35 + 7)\n",
        "Account activations: 42 (35 + -7)",
        "Account activations: 42 (35 + 7000000)",
        "Account activations: 42 (35 + 7) extra",
    ] {
        assert!(parse(bad.as_bytes()).is_err());
    }
}
