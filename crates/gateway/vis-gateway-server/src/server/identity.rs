//! HTTP entry of an activated gateway. An ordinary installation never installs
//! a portal, so these paths stay unknown there.
use super::{Body, HttpRequest, HttpResponse, WireBody};
use crate::client_proof::portal::{Bearer, Portal, Reply};
use crate::{
    client_proof::site::{council::Places, projects::Projects},
    store::{NativeStore, project_admin::Prepared},
};
use http_body_util::{BodyExt, Limited};
use std::{
    io,
    path::{Path, PathBuf},
};
use vis_codec::lock::Lock;

const PREFIX: &str = "/v1/identity/";
/// Public code that signs with the keys in the browser. It holds no secret.
#[cfg(vis_identity_signer)]
const SIGNER: Option<&[u8]> = Some(include_bytes!(env!("VIS_IDENTITY_SIGNER_FILE")));
#[cfg(not(vis_identity_signer))]
const SIGNER: Option<&[u8]> = None;
/// Two genesis records of at most 64 KiB and their JSON escapes.
const LIMIT: usize = 384 * 1024;

// A process runs one gateway. No holder waits while it has the lock.
static PORTAL: Lock<Option<Box<dyn Portal>>> = Lock::new(None);

pub(crate) fn install(portal: Box<dyn Portal>) {
    PORTAL.set(Some(portal));
}

/// What an activated gateway holds between its start and the open store.
pub(super) struct Opening {
    prepared: Prepared,
    places: Places,
}

/// Lock the Council directory before the store opens. `main` is the directory
/// of the main store. A gateway without a portal prepares nothing.
pub(super) fn prepare(home: &Path, main: Option<PathBuf>) -> io::Result<Option<Opening>> {
    use std::os::unix::fs::DirBuilderExt;
    if PORTAL.lock().is_none() {
        return Ok(None);
    }
    let main = main.ok_or_else(|| io::Error::other("Identity needs a store on disk"))?;
    let council = home.join("council");
    match std::fs::DirBuilder::new().mode(0o700).create(&council) {
        Err(error) if error.kind() != io::ErrorKind::AlreadyExists => return Err(error),
        _ => (),
    }
    #[cfg(not(test))]
    let prepared = Prepared::installed(home);
    #[cfg(test)]
    let prepared = match *tests::GATEWAY.lock() {
        Some(gateway) => Prepared::fixture(home, gateway),
        None => Prepared::installed(home),
    };
    let prepared =
        prepared.map_err(|_| io::Error::other("Cannot lock the private Council directory"))?;
    Ok(Some(Opening {
        prepared,
        places: Places { main, council },
    }))
}

/// Give the portal the open store.
pub(super) async fn attach(
    opening: Opening,
    store: &NativeStore,
    addresses: Vec<String>,
) -> io::Result<()> {
    let Opening { prepared, places } = opening;
    let (projects, admin) = prepared
        .finish(store.clone())
        .await
        .map_err(|_| io::Error::other("Cannot open project sharing"))?;
    let projects = Projects::start(projects, admin)
        .await
        .map_err(|_| io::Error::other("Cannot read the projects for sharing"))?;
    if let Some(portal) = PORTAL.lock().as_mut() {
        portal
            .attach(projects, places)
            .map_err(|_| io::Error::other("Cannot delete the saved shares of archived projects"))?;
        portal.reach(addresses);
    }
    Ok(())
}

pub(crate) fn accepts(path: &str) -> bool {
    path.starts_with(PREFIX) && PORTAL.lock().is_some()
}

fn denied() -> HttpResponse<WireBody> {
    let mut response = HttpResponse::new(WireBody(Body::Empty));
    *response.status_mut() = hyper::StatusCode::FORBIDDEN;
    response.headers_mut().insert(
        "cache-control",
        hyper::header::HeaderValue::from_static("no-store"),
    );
    response
}

fn signer() -> HttpResponse<WireBody> {
    let Some(code) = SIGNER else {
        return denied();
    };
    HttpResponse::builder()
        .header("cache-control", "no-store")
        .header("content-type", "application/wasm")
        .header("x-content-type-options", "nosniff")
        .body(WireBody(Body::Bytes(code.to_vec())))
        .unwrap_or_else(|_| denied())
}

/// Browsers send Origin with every POST. A foreign page never gets an answer.
fn same_origin(headers: &hyper::HeaderMap) -> bool {
    let one = |name: &str| {
        let mut values = headers.get_all(name).iter();
        let first = values.next().map(|value| value.to_str().ok());
        (first, values.next().is_none())
    };
    let (Some(Some(host)), true) = one("host") else {
        return false;
    };
    match one("origin") {
        (None, _) => true,
        (Some(Some(origin)), true) => ["https://", "http://"]
            .iter()
            .any(|scheme| origin.strip_prefix(scheme) == Some(host)),
        _ => false,
    }
}

pub(super) async fn answer<B: hyper::body::Body>(request: HttpRequest<B>) -> HttpResponse<WireBody>
where
    B::Error: Into<Box<dyn std::error::Error + Send + Sync>>,
{
    let (parts, body) = request.into_parts();
    if parts.method == hyper::Method::GET
        && parts.uri.query().is_none()
        && parts.uri.path().strip_prefix(PREFIX) == Some("signer")
    {
        return signer();
    }
    let json = parts
        .headers
        .get("content-type")
        .is_some_and(|value| value == "application/json");
    if parts.method != hyper::Method::POST
        || parts.uri.query().is_some()
        || !json
        || !same_origin(&parts.headers)
    {
        return denied();
    }
    let bearer = match parts.headers.get("authorization") {
        None => None,
        Some(value) => match value.to_str().ok().and_then(Bearer::parse) {
            Some(bearer) => Some(bearer),
            None => return denied(),
        },
    };
    let Ok(body) = Limited::new(body, LIMIT).collect().await else {
        return denied();
    };
    let body = body.to_bytes();
    let operation = parts.uri.path().strip_prefix(PREFIX).unwrap_or_default();
    let result = PORTAL
        .lock()
        .as_mut()
        .map(|portal| portal.call(operation, bearer, &body));
    // The portal is released here. Later work never holds it.
    let value = match result {
        Some(Ok(Reply::Ready(value))) => Ok(value),
        // A closed connection must not stop a change halfway.
        Some(Ok(Reply::Later(work))) => {
            let (done, finished) = tokio::sync::oneshot::channel();
            super::spawn(Box::pin(async move {
                let _ = done.send(work.await);
            }));
            finished.await.unwrap_or(Err(vis_crypto::jws::Invalid))
        }
        _ => return denied(),
    };
    let Ok(value) = value else {
        return denied();
    };
    HttpResponse::builder()
        .header("cache-control", "no-store")
        .header("content-type", "application/json")
        .body(WireBody(Body::Bytes(value.to_string().into_bytes())))
        .unwrap_or_else(|_| denied())
}

/// Release the installation and its store handles. The store worker stops only
/// after this.
pub(crate) fn close() {
    PORTAL.set(None);
}

/// The portal belongs to the process. One test at a time may install one, and starts without one.
#[cfg(test)]
pub(crate) async fn alone() -> tokio::sync::MutexGuard<'static, ()> {
    static TURN: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());
    let turn = TURN.lock().await;
    close();
    turn
}

/// Send one request through the real entry: status, headers and body.
#[cfg(test)]
pub(crate) async fn probe(
    request: HttpRequest<http_body_util::Full<hyper::body::Bytes>>,
) -> (u16, hyper::HeaderMap, Vec<u8>) {
    let (parts, body) = answer(request).await.into_parts();
    let Ok(body) = body.collect().await;
    (
        parts.status.as_u16(),
        parts.headers,
        body.to_bytes().to_vec(),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    };
    use vis_crypto::jws::Invalid;

    struct Slow(Arc<AtomicBool>);
    impl Portal for Slow {
        fn call(&mut self, _: &str, _: Option<Bearer>, _: &[u8]) -> Result<Reply, Invalid> {
            let finished = self.0.clone();
            Ok(Reply::Later(Box::pin(async move {
                tokio::task::yield_now().await;
                finished.store(true, Ordering::SeqCst);
                Ok(serde_json::json!({}))
            })))
        }

        fn attach(&mut self, _: Projects, _: Places) -> Result<(), Invalid> {
            Ok(())
        }

        fn reach(&mut self, _: Vec<String>) {}
    }

    #[tokio::test(flavor = "current_thread")]
    async fn a_dropped_request_still_finishes_its_work() {
        let _turn = alone().await;
        let finished = Arc::new(AtomicBool::new(false));
        async {
            install(Box::new(Slow(finished.clone())));
            let request = HttpRequest::post("/v1/identity/council/invite")
                .header("host", "gateway")
                .header("content-type", "application/json")
                .body(http_body_util::Full::new(hyper::body::Bytes::from("{}")))
                .unwrap();
            {
                let mut pending = std::pin::pin!(answer(request));
                let mut context = std::task::Context::from_waker(std::task::Waker::noop());
                assert!(pending.as_mut().poll(&mut context).is_pending());
            }
            for _ in 0..5 {
                tokio::task::yield_now().await;
            }
            assert!(finished.load(Ordering::SeqCst));
            close();
        }
        .await;
    }

    /// The gateway of a test process that has no installation.
    pub(super) static GATEWAY: Lock<Option<vis_crypto::IdentityId>> = Lock::new(None);
    const ENTRY: &str = "VIS_TEST_IDENTITY_ENTRY";

    /// Kills the test gateway and removes its folder.
    struct Child(std::process::Child, PathBuf);
    impl Drop for Child {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
            let _ = std::fs::remove_dir_all(&self.1);
        }
    }

    /// The status of an owner route. Waits until the store is open.
    fn owner_status(port: u16, token: Option<&str>) -> u16 {
        use std::io::{Read, Write};
        let login = token.map_or_else(String::new, |t| format!("authorization: Bearer {t}\r\n"));
        for _ in 0..200 {
            let mut stream = std::net::TcpStream::connect(("127.0.0.1", port)).unwrap();
            let wait = Some(std::time::Duration::from_secs(20));
            stream.set_read_timeout(wait).unwrap();
            write!(
                stream,
                "GET /v1/settings HTTP/1.1\r\nhost: 127.0.0.1:{port}\r\nx-vis-protocol: 26\r\n{login}connection: close\r\n\r\n"
            )
            .unwrap();
            let mut answer = Vec::new();
            stream.read_to_end(&mut answer).unwrap();
            let answer = String::from_utf8_lossy(&answer);
            let status = answer.split(' ').nth(1).unwrap().parse().unwrap();
            if status != 503 {
                return status;
            }
            std::thread::sleep(std::time::Duration::from_millis(50));
        }
        503
    }

    #[test]
    fn a_gateway_with_identity_gives_nobody_the_rights_of_the_owner_without_a_login() {
        use std::io::BufRead;
        use std::process::{Command, Stdio};
        if let Ok(entry) = std::env::var(ENTRY) {
            if entry == "identity" {
                *GATEWAY.lock() = Some(vis_crypto::IdentityId::from_genesis(b"{}").unwrap());
                install(Box::new(Slow(Arc::default())));
            }
            let mut options =
                crate::Options::new(&Default::default(), &Default::default()).unwrap();
            assert!(!options.force_token);
            options.port = 0;
            options.host = "127.0.0.1".into();
            let runtime = crate::gateway_runtime().unwrap();
            runtime.block_on(crate::server::serve(options)).unwrap();
            return;
        }
        let mut statuses = Vec::new();
        for entry in ["identity", "ordinary"] {
            let (_, dir) = crate::host::runtime::scratch::create("vis-entry-").unwrap();
            let dir = dir.canonicalize().unwrap();
            let name = "server::identity::tests::a_gateway_with_identity_gives_nobody_the_rights_of_the_owner_without_a_login";
            let child = Command::new(std::env::current_exe().unwrap())
                .args(["--exact", name, "--nocapture"])
                .env_clear()
                .current_dir(&dir)
                .env("HOME", &dir)
                .env("VIS_HOME", &dir)
                .env("TMPDIR", &dir)
                .env(ENTRY, entry)
                .stdin(Stdio::null())
                .stdout(Stdio::piped())
                .spawn()
                .unwrap();
            let mut child = Child(child, dir);
            let mut lines = io::BufReader::new(child.0.stdout.take().unwrap()).lines();
            let port = lines
                .find_map(|line| {
                    let line = line.unwrap();
                    let (_, port) = line.split_once("listening on http://127.0.0.1:")?;
                    port.trim().parse::<u16>().ok()
                })
                .unwrap();
            // Keep reading, so that a full pipe never stops the gateway.
            let reader = std::thread::spawn(move || lines.for_each(drop));
            let token = std::fs::read_to_string(child.1.join("gateway.token")).unwrap();
            statuses.push((
                owner_status(port, None),
                owner_status(port, Some(token.trim())),
            ));
            drop(child);
            reader.join().unwrap();
        }
        assert_eq!(statuses, [(401, 200), (200, 200)]);
    }
}
