//! Ask an installed package to format display source without session grants.

use super::*;
use vis_guest::HostResult;
use vis_guest::native::{CallbackCancel, HostCalls, HostFailure, HostRequest};
use vis_guest::runtime::{Capabilities, Hello, Runtime, RuntimeWorker};

struct NoCalls;
impl HostCalls for NoCalls {
    fn call(&self, _: HostRequest, _: CallbackCancel) -> Result<HostResult, HostFailure> {
        Err(HostFailure)
    }
}

async fn start(
    home: &Path,
    resources: &Path,
    package: Arc<Package>,
) -> Option<(Box<dyn RuntimeWorker>, Capabilities)> {
    if !session_peer::available(package.descriptor()) {
        return None;
    }
    let package = interpreter::bind_scope(package, home).await.ok()?;
    let (jail, scope, authority, scratch) = prepare(
        home,
        None,
        "format-source".into(),
        resources,
        &json!({}),
        &json!({}),
    )
    .ok()?;
    let launcher = Arc::new(launcher(
        jail,
        scope.clone(),
        Arc::new(authority),
        scratch.clone(),
        package.boot_paths(),
    ));
    let descriptor = package.descriptor().clone();
    let peer = PackageRuntime::new(
        package,
        scope.root,
        scratch,
        launcher,
        Arc::new(NoCalls),
        scope.namespace,
    )
    .start(descriptor, Role::Session)
    .await
    .ok()?;
    let capabilities = peer
        .hello(Hello {
            protocol_version: runtime::PROTOCOL_VERSION,
            role: Role::Session,
            limits: Object::new(),
        })
        .await
        .ok()?;
    Some((peer, capabilities))
}

pub(super) async fn package_display(
    home: &Path,
    resources: &Path,
    package: Arc<Package>,
    source: String,
) -> Option<String> {
    // A thin session package has no formatter door. Keep the display source unchanged.
    if identity_display(package.descriptor()) {
        return None;
    }
    let (peer, caps) = start(home, resources, package).await?;
    let formatted = display(peer.as_ref(), &caps, source).await;
    let _ = peer.stop().await;
    formatted
}

fn identity_display(descriptor: &Descriptor) -> bool {
    descriptor.protocol_for(Role::Session) == Some(2)
}

async fn display(peer: &dyn RuntimeWorker, caps: &Capabilities, source: String) -> Option<String> {
    if !caps.supports(runtime::FORMAT_SOURCE) {
        return None;
    }
    let reply = peer
        .request(Operation::FormatSource {
            source: source.clone(),
        })
        .await
        .ok()?;
    format_display_code(&source, reply)
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Formatter;
    impl RuntimeWorker for Formatter {
        fn abort(&self) {}
        fn request(&self, op: Operation) -> runtime::RuntimeFuture<'_, Value> {
            let Operation::FormatSource { source } = op else {
                panic!("Use the formatter operation only.");
            };
            assert_eq!(source, "value=60241");
            Box::pin(async { Ok(json!({"source":"value = 60241"})) })
        }
    }

    #[tokio::test]
    async fn negotiated_formatter_returns_changed_display_source() {
        let mut caps = Capabilities {
            protocol_version: 1,
            capabilities: vec![],
        };
        assert_eq!(display(&Formatter, &caps, "unchanged".into()).await, None);
        caps.capabilities.push(runtime::FORMAT_SOURCE.into());
        assert_eq!(
            display(&Formatter, &caps, "value=60241".into()).await,
            Some("value = 60241".into())
        );
    }

    #[tokio::test]
    #[ignore = "Needs an installed session package and staged jail resources"]
    async fn released_format_source_capability() {
        let path = |name| PathBuf::from(env::var_os(name).expect("Set the session proof paths"));
        let package =
            Package::read_at(&path("VIS_TEST_SESSION_PACKAGE"), Target::host().unwrap()).unwrap();
        let id = package.descriptor().id.clone();
        let version = package.descriptor().version.clone();
        let (peer, caps) = start(
            &path("VIS_HOME"),
            &path("VIS_GATEWAY_RESOURCES"),
            Arc::new(package),
        )
        .await
        .expect("The released package completed hello");
        println!("{id}@{version} hello: {:?}", caps.capabilities);
        let result = display(peer.as_ref(), &caps, "value=60241\nprint( value )".into()).await;
        peer.stop().await.unwrap();
        if caps.supports(runtime::FORMAT_SOURCE) {
            assert_eq!(result.as_deref(), Some("value = 60241\nprint(value)"));
            println!("FormatSource changed only the display text.");
        } else {
            assert_eq!(result, None);
            println!("FormatSource is not advertised; display source stays unchanged.");
        }
    }
}
