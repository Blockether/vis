//! HTTP entry of an activated gateway. An ordinary installation never installs
//! a portal, so these paths stay unknown there.
pub(crate) mod local;
use super::{Body, HttpRequest, HttpResponse, WireBody};
use crate::client_proof::authority::{RegistryAccess, busy_refusals};
use crate::client_proof::portal::{Bearer, ChatResponse, Entrant, Portal, Reply};
use crate::store::project_admin::note_share::desk::chat::sharing::QueueRefusal;
use crate::{
    client_proof::site::{council::Places, projects::Projects},
    store::{NativeStore, project_admin::Prepared},
};
use http_body_util::{BodyExt, Limited};
use std::{
    io,
    path::{Path, PathBuf},
    task::{Context, Poll},
};
use vis_codec::lock::Lock;
use vis_gateway_core::Header;

const PREFIX: &str = "/v1/identity/";
/// Public code that signs with the keys in the browser. It holds no secret.
#[cfg(vis_identity_signer)]
const SIGNER: Option<&[u8]> = Some(include_bytes!(env!("VIS_IDENTITY_SIGNER_FILE")));
#[cfg(not(vis_identity_signer))]
const SIGNER: Option<&[u8]> = None;
/// Two genesis records of at most 64 KiB and their JSON escapes.
const LIMIT: usize = 384 * 1024;
/// Four MiB of upload bytes in base64, plus the chat envelope.
const CHAT_WRITE_LIMIT: usize = 6 * 1024 * 1024;

// A process runs one gateway. No holder waits while it has the lock.
static PORTAL: Lock<Option<Box<dyn Portal + Send>>> = Lock::new(None);

// One serving gateway per process. Keep this fence through shutdown.
static PROTECTED: Lock<Vec<PathBuf>> = Lock::new(Vec::new());

#[cfg(test)]
pub(crate) fn test_protect(root: PathBuf) {
    PROTECTED.set(vec![root]);
}

pub(crate) fn project_allowed(path: &Path) -> bool {
    let roots = PROTECTED.lock().clone();
    roots.is_empty()
        || crate::client_proof::authority::picker::Access::separate(path, &roots).is_ok()
}

pub(super) fn active() -> bool {
    PORTAL.lock().is_some()
}

pub(crate) fn install(portal: Box<dyn Portal + Send>) {
    PORTAL.set(Some(portal));
}

/// Run before reading configuration or starting the login shell. Closing
/// the portal later must not let outstanding work start host processes.
pub(super) fn restrict_helpers() {
    if PORTAL.lock().is_some() {
        vis_gateway_core::host_helpers::disable();
    }
}

/// Release the unlocked portal even when startup fails before the runtime exists.
pub(crate) struct PortalGuard;

impl Drop for PortalGuard {
    fn drop(&mut self) {
        close();
    }
}

/// What an activated gateway holds between its start and the open store.
pub(super) struct Opening {
    prepared: Prepared,
    places: Places,
}

/// Lock the Council directory before the store opens. `main` is the directory
/// of the main store. A gateway without a portal prepares nothing.
pub(super) fn prepare(
    home: &Path,
    main: Option<PathBuf>,
    token: &Path,
) -> io::Result<Option<Opening>> {
    use std::os::unix::fs::DirBuilderExt;
    if PORTAL.lock().is_none() {
        return Ok(None);
    }
    let main = main.ok_or_else(|| io::Error::other("Identity needs a store on disk"))?;
    let mut places = vec![home.canonicalize()?, main.clone()];
    if let Some(parent) = token.parent() {
        places.push(parent.canonicalize()?);
    }
    use crate::client_proof::site::council::MainStore;
    let main = {
        let guard = PORTAL.lock();
        let portal = guard
            .as_ref()
            .ok_or_else(|| io::Error::other("Missing portal"))?;
        let mut private = Vec::new();
        if let Some(root) = portal.identity_root() {
            private.push(root.canonicalize()?);
        }
        let binding = portal.local_binding();
        if let Some((pin, _)) = &binding {
            private.push(pin.human.canonicalize()?);
        }
        places.extend(private.iter().cloned());
        #[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
        crate::host::runtime::member::protect_installation(private);
        if let Some((pin, _)) = binding {
            if pin.database != main {
                return Err(io::Error::other("Wrong LOCAL store"));
            }
            MainStore::Local(std::sync::Arc::new(pin.clone()))
        } else {
            MainStore::Remote(main)
        }
    };
    if let Some(temp) = crate::runtime_dir::prepare()? {
        let runtime = temp
            .parent()
            .ok_or_else(|| io::Error::other("Missing private runtime directory"))?;
        places.push(runtime.to_owned());
    }
    places.sort();
    places.dedup();
    PROTECTED.set(places);
    let council = home.join("council");
    match std::fs::DirBuilder::new().mode(0o700).create(&council) {
        Err(error) if error.kind() != io::ErrorKind::AlreadyExists => return Err(error),
        _ => (),
    }
    let installed = || {
        let portal = PORTAL.lock();
        let portal = portal
            .as_deref()
            .ok_or_else(|| io::Error::other("Missing portal"))?;
        Prepared::installed(home, portal)
            .map_err(|_| io::Error::other("Cannot lock the private Council directory"))
    };
    #[cfg(not(test))]
    let prepared = installed()?;
    #[cfg(test)]
    let prepared = match *tests::GATEWAY.lock() {
        Some(gateway) => Prepared::fixture(home, gateway)
            .map_err(|_| io::Error::other("Cannot lock the private Council directory"))?,
        None => installed()?,
    };
    Ok(Some(Opening {
        prepared,
        places: Places { main, council },
    }))
}

/// The wait before the host tries again to stop the work of a removed person.
const STOP_AGAIN: std::time::Duration =
    std::time::Duration::from_millis(if cfg!(test) { 10 } else { 2000 });

/// Stop the work of a removed person. Nobody can remove the person again, so after a
/// failure the host tries until it works.
async fn stop_work(
    gateway: std::sync::Weak<vis_gateway_core::Gateway>,
    owner: String,
    stopped: crate::client_proof::site::seats::Stopped,
) -> Result<(), vis_crypto::jws::Invalid> {
    // Without a gateway nothing works any more.
    let Some(running) = gateway.upgrade() else {
        stopped();
        return Ok(());
    };
    let turns = running.services().turns.clone();
    drop(running);
    if turns.end_member(owner.clone()).await.is_ok() {
        stopped();
        return Ok(());
    }
    drop(turns);
    crate::server::spawn(Box::pin(async move {
        loop {
            tokio::time::sleep(STOP_AGAIN).await;
            let Some(running) = gateway.upgrade() else {
                return;
            };
            let turns = running.services().turns.clone();
            drop(running);
            if turns.end_member(owner.clone()).await.is_ok() {
                stopped();
                return;
            }
        }
    }));
    Err(vis_crypto::jws::Invalid)
}

/// Give the portal the open store.
pub(super) async fn attach(
    opening: Opening,
    store: &NativeStore,
    addresses: Vec<String>,
    gateway: &std::sync::Arc<vis_gateway_core::Gateway>,
) -> io::Result<()> {
    let Opening {
        prepared,
        mut places,
    } = opening;
    if let crate::client_proof::site::council::MainStore::Remote(path) = &mut places.main {
        let main = path.canonicalize()?;
        let mut roots = PROTECTED.lock().clone();
        roots.retain(|p| p != path);
        roots.push(main.clone());
        PROTECTED.set(roots);
        *path = main;
    }
    let (projects, admin) = prepared
        .finish(store.clone())
        .await
        .map_err(|_| io::Error::other("Cannot open project sharing"))?;
    let mut projects = Projects::start(projects, admin)
        .await
        .map_err(|_| io::Error::other("Cannot read the projects for sharing"))?;
    let gateway = Arc::downgrade(gateway);
    projects.gateway = gateway.clone();
    if let Some(portal) = PORTAL.lock().as_mut() {
        portal
            .attach(projects, places)
            .map_err(|_| io::Error::other("Cannot delete the saved shares of archived projects"))?;
        portal.reach(addresses);
        portal.on_removal(Arc::new(move |owner, stopped| {
            Box::pin(stop_work(gateway.clone(), owner, stopped))
        }));
    }
    Ok(())
}

pub(crate) fn accepts(path: &str) -> bool {
    path.starts_with(PREFIX) && PORTAL.lock().is_some()
}

pub(super) fn denied() -> HttpResponse<WireBody> {
    let mut response = HttpResponse::new(WireBody::from(Body::Empty));
    *response.status_mut() = hyper::StatusCode::FORBIDDEN;
    response.headers_mut().insert(
        Header::CacheControl.name(),
        hyper::header::HeaderValue::from_static("no-store"),
    );
    response
}

fn signer() -> HttpResponse<WireBody> {
    let Some(code) = SIGNER else {
        return denied();
    };
    HttpResponse::builder()
        .header(Header::CacheControl.name(), "no-store")
        .header(Header::ContentType.name(), "application/wasm")
        .header(Header::ContentTypeOptions.name(), "nosniff")
        .body(WireBody::from(Body::Bytes(code.to_vec())))
        .unwrap_or_else(|_| denied())
}

/// Browsers send Origin with every POST. A foreign page never gets an answer.
fn same_origin(headers: &hyper::HeaderMap) -> bool {
    let one = |header: Header| {
        let mut values = headers.get_all(header.name()).iter();
        let first = values.next().map(|value| value.to_str().ok());
        (first, values.next().is_none())
    };
    let (Some(Some(host)), true) = one(Header::Host) else {
        return false;
    };
    match one(Header::Origin) {
        (None, _) => true,
        (Some(Some(origin)), true) => ["https://", "http://"]
            .iter()
            .any(|scheme| origin.strip_prefix(scheme) == Some(host)),
        _ => false,
    }
}

/// Who sent an ordinary request with an identity login. Nobody when the login
/// does not count now or when a foreign page sent it.
#[derive(Clone)]
pub(crate) struct Login(std::sync::Arc<Bearer>);

impl From<Bearer> for Login {
    fn from(value: Bearer) -> Self {
        Self(std::sync::Arc::new(value))
    }
}

pub(super) struct LocalChannel;
impl crate::client_proof::native::Pinned for LocalChannel {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, vis_crypto::jws::Invalid> {
        use vis_crypto::jws::Invalid;
        let operation = path.strip_prefix(PREFIX).ok_or(Invalid)?;
        let bearer = authorization
            .map(|h| Bearer::parse(h).ok_or(Invalid))
            .transpose()?;
        let mut guard = PORTAL.lock();
        let portal = guard.as_mut().ok_or(Invalid)?;
        portal.local_binding().ok_or(Invalid)?;
        let Reply::Ready(answer) = portal.call(operation, bearer, body)? else {
            return Err(Invalid);
        };
        vis_codec::json::to_vec(&answer).map_err(|_| Invalid)
    }
}

/// How long an open answer can outlive its login.
const CHECK: std::time::Duration = std::time::Duration::from_secs(if cfg!(test) { 1 } else { 5 });

/// How long one check of a login may take.
const ANSWER: std::time::Duration = std::time::Duration::from_secs(5);
/// The pause before a read asks a busy login lock again.
const AGAIN: std::time::Duration = std::time::Duration::from_millis(2);

use crate::client_proof::authority::picker::Access;
use std::sync::Arc;

struct Receipt {
    login: Login,
    grant: Access,
    root: String,
    directory: vis_gateway_core::DirectoryId,
}

tokio::task_local! {
    static RECEIPTS: Lock<Vec<Arc<Receipt>>>;
}

pub(crate) async fn with_folders<T>(run: impl std::future::Future<Output = T>) -> T {
    RECEIPTS.scope(Lock::new(Vec::new()), run).await
}

type Permit = (
    vis_codec::lock::Guard<'static, Option<Box<dyn Portal + Send>>>,
    Vec<std::fs::File>,
);

/// Move the approvals to the worker. Checking only at submission misses a queued revoke.
pub(crate) fn writer()
-> impl FnOnce() -> Result<Option<Permit>, vis_gateway_core::store::StoreError> {
    let receipts = RECEIPTS
        .try_with(|list| list.lock().clone())
        .unwrap_or_default();
    move || {
        if receipts.is_empty() {
            return Ok(None);
        }
        let portal = PORTAL.lock();
        let mut locks = Vec::new();
        for receipt in receipts {
            let (access, lock) = receipt
                .login
                .access_from(portal.as_deref())
                .ok_or(vis_gateway_core::store::StoreError::Failed)?;
            locks.push(lock);
            if access != receipt.grant
                || receipt.grant.attach(&receipt.root).ok() != Some(receipt.directory)
            {
                return Err(vis_gateway_core::store::StoreError::Failed);
            }
        }
        Ok(Some((portal, locks)))
    }
}

impl Login {
    pub(crate) fn restrict(self, request: vis_gateway_core::Request) -> vis_gateway_core::Request {
        use std::sync::Arc;
        let owner = self.clone();
        request
            .with_host_check(Arc::new(move |root| {
                let login = owner.clone();
                Box::pin(async move {
                    let sender = login.clone();
                    let receipt = login
                        .folder(move |grant| {
                            let root = root.ok_or(vis_crypto::jws::Invalid)?;
                            let directory = grant.attach(&root)?;
                            Ok(Arc::new(Receipt {
                                login: sender,
                                grant: grant.clone(),
                                root,
                                directory,
                            }))
                        })
                        .await?;
                    let _ = RECEIPTS.try_with(|list| list.lock().push(receipt));
                    Ok(())
                })
            }))
            .with_host_picker(Arc::new(move |call| {
                let login = self.clone();
                let check = login.clone();
                Box::pin(async move {
                    login
                        .folder(move |grant| {
                            grant.pick(call, || {
                                let portal = PORTAL.lock();
                                let (access, lock) = check
                                    .access_from(portal.as_deref())
                                    .ok_or(vis_crypto::jws::Invalid)?;
                                (&access == grant)
                                    .then_some((portal, lock))
                                    .ok_or(vis_crypto::jws::Invalid)
                            })
                        })
                        .await
                })
            }))
    }

    #[cfg(test)]
    pub(crate) fn test_access(&self) -> Option<Access> {
        self.access()
    }

    fn access(&self) -> Option<crate::client_proof::authority::picker::Access> {
        self.access_from(PORTAL.lock().as_deref())
            .map(|(grant, _)| grant)
    }
    fn access_from(&self, portal: Option<&(dyn Portal + Send)>) -> Option<(Access, std::fs::File)> {
        let (mut grant, lock) = portal?.folders(&self.0).ok()?;
        grant.protected.extend(PROTECTED.lock().iter().cloned());
        grant.protected.sort();
        grant.protected.dedup();
        Some((grant, lock))
    }

    async fn folder<T: Send + 'static>(
        &self,
        work: impl FnOnce(
            &crate::client_proof::authority::picker::Access,
        ) -> Result<T, vis_crypto::jws::Invalid>
        + Send
        + 'static,
    ) -> Result<T, vis_gateway_core::ApiError> {
        let login = self.clone();
        crate::host::spawn_blocking(move || {
            let access = login.access()?;
            let result = work(&access).ok()?;
            (login.access() == Some(access)).then_some(result)
        })
        .await
        .ok()
        .flatten()
        .ok_or_else(|| {
            vis_gateway_core::ApiError::new(
                403,
                "host/folders-closed",
                "Host folders are not available.",
            )
        })
    }
    /// The only login of a request from the same origin. It is not checked yet.
    pub(crate) fn read(headers: &hyper::HeaderMap) -> Option<Self> {
        let mut logins = headers.get_all(Header::Authorization.name()).iter();
        let (Some(login), None) = (logins.next(), logins.next()) else {
            return None;
        };
        let bearer = Bearer::parse(login.to_str().ok()?)?;
        if !same_origin(headers) {
            return None;
        }
        Some(Self(std::sync::Arc::new(bearer)))
    }

    /// Who signed in. The check reads files, so it leaves the server thread.
    pub(crate) async fn entrant(&self) -> Option<Entrant> {
        read_again(|| {
            let bearer = self.0.clone();
            async move {
                crate::host::spawn_blocking(move || PORTAL.lock().as_ref()?.enter(&bearer).ok())
                    .await
                    .ok()?
            }
        })
        .await
    }

    /// No answer in time counts as a login that ended.
    pub(crate) async fn checked(&self) -> Option<Entrant> {
        tokio::time::timeout(ANSWER, self.entrant()).await.ok()?
    }

    /// Whether the login still belongs to the same admission.
    pub(crate) async fn matches_admission(self, entrant: Entrant) -> bool {
        self.checked().await == Some(entrant)
    }

    /// Recheck both the live login and the owner's admission grant after discovery.
    pub(crate) async fn model_choice(self, entrant: Entrant, row: String) -> bool {
        let Entrant::Member(admission) = entrant else {
            return false;
        };
        if row.is_empty() || row == "local" || !self.matches_admission(entrant).await {
            return false;
        }
        crate::host::spawn_blocking(move || {
            let root = PORTAL
                .lock()
                .as_ref()
                .and_then(|p| p.identity_root().map(Path::to_owned));
            root.is_some_and(|root| {
                crate::identity_files::protection::host::model_choice(&root, &admission, None)
                    .unwrap_or(false)
            })
        })
        .await
        .unwrap_or(false)
    }

    /// The row of a member in the main store.
    pub(crate) async fn seat(&self) -> Option<String> {
        let check = || {
            let bearer = self.0.clone();
            async move {
                crate::host::spawn_blocking(move || PORTAL.lock().as_ref()?.seat(&bearer).ok())
                    .await
                    .ok()?
            }
        };
        // Only the login check starts again. The first seat of a member writes
        // its row, and that work runs once.
        let work = async { read_again(check).await?.await.ok() };
        tokio::time::timeout(ANSWER, work).await.ok()?
    }

    /// A media ticket delegates to this exact device and login, not to the next
    /// login of the device. Use the same freshness bound as other open answers.
    pub(super) async fn is_media_owner(&self) -> bool {
        self.checked().await == Some(Entrant::Owner)
    }

    pub(super) async fn owner_media_ended(&self) {
        while self.is_media_owner().await {
            tokio::time::sleep(CHECK).await;
        }
    }

    /// End an open answer when the login ends.
    /// `since` is the start of its last good check.
    pub(crate) fn guard(self, entrant: Entrant, body: Body, since: std::time::Instant) -> Body {
        let Body::Stream(mut stream) = body else {
            return body;
        };
        let check = move || self.clone().matches_admission(entrant);
        let next = move |cx: &mut Context<'_>| stream.as_mut().poll_next(cx);
        watched(next, since, CHECK, CHECK + ANSWER, check)
    }
}

/// Try a read again when the login lock was busy during a refusal. Each attempt
/// starts at the first check, so it never reuses an older approval. The wait
/// holds no lock and no thread. A chat read may drop links that are stale, and
/// a second pass finds nothing left to drop. No attempt starts after `ANSWER`.
async fn read_again<T, F: Future<Output = Option<T>>>(attempt: impl Fn() -> F) -> Option<T> {
    retry_login(attempt).await.ok()
}

async fn retry_login<T, F: Future<Output = Option<T>>>(
    attempt: impl Fn() -> F,
) -> Result<T, RegistryAccess> {
    let end = tokio::time::Instant::now() + ANSWER;
    loop {
        let seen = busy_refusals();
        if let Some(value) = attempt().await {
            return Ok(value);
        }
        if busy_refusals() == seen {
            return Err(RegistryAccess::Refused);
        }
        tokio::time::sleep(AGAIN).await;
        if tokio::time::Instant::now() >= end {
            return Err(RegistryAccess::Busy);
        }
    }
}

/// Give the bytes away only at a poll whose own check passes. A busy login lock
/// delays that poll. A paused reader reserves nothing. It may return after any
/// time. The handoff can take the pending bytes under its own fences.
fn released(
    bytes: Vec<u8>,
    handoff: impl Fn(&mut Option<Vec<u8>>) -> Option<Vec<u8>> + Send + Unpin + 'static,
) -> Body {
    // Starts at the first busy check, so a slow reader keeps its full time.
    let mut end = None;
    let mut pending = Some(bytes);
    let mut wait = None::<std::pin::Pin<Box<tokio::time::Sleep>>>;
    Body::from_poll(move |cx| {
        while pending.is_some() {
            if let Some(timer) = &mut wait {
                std::task::ready!(timer.as_mut().poll(cx));
            }
            let seen = busy_refusals();
            if let Some(bytes) = handoff(&mut pending) {
                return Poll::Ready(Some(bytes));
            }
            let now = tokio::time::Instant::now();
            if busy_refusals() == seen || now + AGAIN >= *end.get_or_insert(now + ANSWER) {
                pending = None;
            }
            wait = Some(Box::pin(tokio::time::sleep(AGAIN)));
        }
        Poll::Ready(None)
    })
}

/// Ask `check` again after each `every`. Nothing leaves when the last good
/// check started more than `limit` ago.
fn watched<F>(
    mut next: impl FnMut(&mut Context<'_>) -> Poll<Option<Vec<u8>>> + Send + Unpin + 'static,
    mut confirmed: std::time::Instant,
    every: std::time::Duration,
    limit: std::time::Duration,
    check: impl Fn() -> F + Send + Unpin + 'static,
) -> Body
where
    F: Future<Output = bool> + Send + 'static,
{
    use std::time::Instant;
    let after = move |last: Instant| {
        // It starts only when the wait is over.
        let answer = check();
        Box::pin(async move {
            tokio::time::sleep(every.saturating_sub(last.elapsed())).await;
            let started = Instant::now();
            answer.await.then_some(started)
        })
    };
    let mut next_check = after(confirmed);
    let mut has_ended = false;
    Body::from_poll(move |cx| {
        while !has_ended {
            match next_check.as_mut().poll(cx) {
                Poll::Ready(Some(started)) => {
                    confirmed = started;
                    next_check = after(started);
                }
                Poll::Ready(None) => has_ended = true,
                // A slow reader pauses the checks too.
                Poll::Pending if confirmed.elapsed() > limit => return Poll::Pending,
                Poll::Pending => {
                    let chunk = std::task::ready!(next(cx));
                    has_ended = chunk.is_none();
                    return Poll::Ready(chunk);
                }
            }
        }
        Poll::Ready(None)
    })
}

pub(super) async fn answer<B: hyper::body::Body>(request: HttpRequest<B>) -> HttpResponse<WireBody>
where
    B::Error: Into<Box<dyn std::error::Error + Send + Sync>>,
{
    route(
        request,
        |operation, bearer, body| PORTAL.lock().as_mut()?.call(operation, bearer, body).ok(),
        |bearer| PORTAL.lock().as_ref()?.enter(bearer).ok(),
    )
    .await
}

// Both launchers use the same origin, framing, credential and response rules.
async fn route<B: hyper::body::Body>(
    request: HttpRequest<B>,
    dispatch: impl Fn(&str, Option<Bearer>, &[u8]) -> Option<Reply>,
    chat_login: impl Fn(&Bearer) -> Option<Entrant>,
) -> HttpResponse<WireBody>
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
        .get(Header::ContentType.name())
        .is_some_and(|value| value == "application/json");
    if parts.method != hyper::Method::POST
        || parts.uri.query().is_some()
        || !json
        || !same_origin(&parts.headers)
    {
        return denied();
    }
    let given = parts.headers.get(Header::Authorization.name());
    let login = || given.and_then(|value| Bearer::parse(value.to_str().ok()?));
    if given.is_some() && login().is_none() {
        return denied();
    }
    let operation = parts.uri.path().strip_prefix(PREFIX).unwrap_or_default();
    let limit = if operation == "chat/write" {
        let Some(bearer) = login() else {
            return denied();
        };
        let started = std::time::Instant::now();
        // Do not poll the larger body before authenticating the ticket. The chat action
        // checks it again after reading the body, under its normal admission fences.
        let verify = || chat_login(&bearer);
        match retry_login(|| std::future::ready(verify())).await {
            Ok(_) => CHAT_WRITE_LIMIT,
            Err(RegistryAccess::Refused) => return denied(),
            Err(RegistryAccess::Busy) => {
                return timed_response(
                    hyper::StatusCode::SERVICE_UNAVAILABLE,
                    Body::Empty,
                    started,
                );
            }
        }
    } else {
        LIMIT
    };
    let Ok(body) = Limited::new(body, limit).collect().await else {
        return denied();
    };
    let body = body.to_bytes();
    let started = std::time::Instant::now();
    // These only read, so they may start again. A change runs at most once.
    let reads = matches!(
        operation,
        "session"
            | "people"
            | "personal"
            | "personal/history"
            | "projects"
            | "projects/sessions"
            | "projects/history"
            | "projects/files/search"
            | "projects/files/suggest"
            | "projects/files/preview"
            | "projects/files/download"
            | "council"
            | "chat/list"
            | "chat/history"
            | "chat/access"
            | "chat/sessions"
            | "chat/session-status"
            | "chat/session-history"
    );
    let text = |value: serde_json::Value| value.to_string().into_bytes();
    let prepare = || dispatch(operation, login(), &body);
    let attempt = || {
        async {
            // Chat writes start only when the returned future is polled. Recheck a busy
            // login before that boundary, never retry a write or hold the portal while waiting.
            let reply = if matches!(
                operation,
                "chat/write" | "chat/session-turn" | "chat/session-interrupt"
            ) {
                match retry_login(|| std::future::ready(prepare())).await {
                    Ok(reply) => reply,
                    Err(RegistryAccess::Refused) => return None,
                    Err(RegistryAccess::Busy) => {
                        return Some((hyper::StatusCode::SERVICE_UNAVAILABLE, Body::Empty));
                    }
                }
            } else if operation == "logout" {
                let waiting = tokio::time::Instant::now();
                loop {
                    match prepare()? {
                        Reply::LogoutBusy if waiting.elapsed() < ANSWER => {
                            tokio::time::sleep(AGAIN).await
                        }
                        reply => break reply,
                    }
                }
            } else {
                prepare()?
            };
            let body = match reply {
                Reply::LogoutBusy => return None,
                Reply::Ready(value) => Body::Bytes(text(value)),
                Reply::Chat(work) => match work.await.ok()? {
                    ChatResponse::Delivered(bytes, approval) => released(bytes, move |pending| {
                        approval.deliver(|| pending.take()).flatten()
                    }),
                    ChatResponse::AdmissionBusy => {
                        return Some((hyper::StatusCode::SERVICE_UNAVAILABLE, Body::Empty));
                    }
                    ChatResponse::QueueRefused(refusal, approval) => {
                        // Do not reveal queue state if the Direct grant stopped
                        // being current during submission.
                        read_again(|| async { approval.deliver(|| ()) }).await?;
                        let status = match refusal {
                            QueueRefusal::Full => hyper::StatusCode::TOO_MANY_REQUESTS,
                            QueueRefusal::Unavailable => hyper::StatusCode::SERVICE_UNAVAILABLE,
                        };
                        return Some((status, Body::Empty));
                    }
                },
                Reply::File(work) => {
                    let (value, approval) = work.await.ok()?;
                    released(text(value), move |pending| {
                        approval.deliver(()).and_then(|()| pending.take())
                    })
                }
                // A closed connection must not stop a change halfway.
                Reply::Later(work) => {
                    let (done, finished) = tokio::sync::oneshot::channel();
                    super::spawn(Box::pin(async move {
                        let _ = done.send(work.await);
                    }));
                    Body::Bytes(text(finished.await.ok()?.ok()?))
                }
            };
            Some((hyper::StatusCode::OK, body))
        }
    };
    let answer = if reads {
        read_again(attempt).await
    } else {
        attempt().await
    };
    let Some((status, body)) = answer else {
        return denied();
    };
    timed_response(status, body, started)
}

fn timed_response(
    status: hyper::StatusCode,
    body: Body,
    started: std::time::Instant,
) -> HttpResponse<WireBody> {
    let work_ms = started.elapsed().as_millis();
    HttpResponse::builder()
        .status(status)
        .header(Header::CacheControl.name(), "no-store")
        .header(Header::ContentType.name(), "application/json")
        .header(Header::WorkMs.name(), work_ms.to_string())
        .header(Header::TimeMs.name(), super::wall_ms())
        .body(WireBody::from(body))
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

#[cfg(test)]
pub(crate) async fn prepared_body(
    request: HttpRequest<http_body_util::Full<hyper::body::Bytes>>,
) -> impl std::future::Future<Output = Vec<u8>> {
    let answer = answer(request).await;
    assert_eq!(answer.status(), 200);
    async move {
        let Ok(body) = answer.into_body().collect().await;
        body.to_bytes().to_vec()
    }
}

#[cfg(test)]
pub(crate) fn delayed_save(login: &str) -> crate::client_proof::portal::Later {
    let mut portal = PORTAL.lock();
    let reply = portal
        .as_mut()
        .unwrap()
        .call("council/save", Bearer::parse(login), br#"{"text":"late"}"#)
        .unwrap();
    let Reply::Later(work) = reply else {
        panic!("expected a pending save")
    };
    work
}

#[cfg(test)]
pub(crate) async fn probe_local(
    site: &std::cell::RefCell<
        &mut crate::client_proof::site::Site<crate::identity_files::bootstrap::LocalOwner<'_>>,
    >,
    request: HttpRequest<http_body_util::Full<hyper::body::Bytes>>,
) -> (u16, hyper::HeaderMap, Vec<u8>) {
    let ingress =
        super::ingress::Policy::new("127.0.0.1:80".parse().unwrap(), Some("127.0.0.1")).unwrap();
    let peer = super::Peer {
        loopback: true,
        jailed: false,
    };
    let response = if ingress.entry(&request, peer) != super::ingress::Entry::Identity {
        denied()
    } else {
        route(
            request,
            |op, bearer, body| local::call(&mut site.borrow_mut(), op, bearer, body).ok(),
            |bearer| site.borrow().enter(bearer).ok(),
        )
        .await
    };
    collected(response).await
}

/// Send one request through the real entry: status, headers and body.
#[cfg(test)]
pub(crate) async fn probe(
    request: HttpRequest<http_body_util::Full<hyper::body::Bytes>>,
) -> (u16, hyper::HeaderMap, Vec<u8>) {
    collected(answer(request).await).await
}
#[cfg(test)]
async fn collected(response: HttpResponse<WireBody>) -> (u16, hyper::HeaderMap, Vec<u8>) {
    let (parts, body) = response.into_parts();
    let Ok(body) = body.collect().await;
    (
        parts.status.as_u16(),
        parts.headers,
        body.to_bytes().to_vec(),
    )
}

/// Serve a fixture socket through the ordinary HTTP connection handler.
#[cfg(test)]
pub(crate) async fn serve_test_connection(
    socket: tokio::net::TcpStream,
    peer: std::net::SocketAddr,
    gateway: Arc<vis_gateway_core::Gateway>,
) {
    let (requested, stop) = tokio::sync::watch::channel(false);
    let policy = super::identity_policy(socket.local_addr().unwrap()).unwrap();
    super::connection(
        socket,
        peer,
        gateway,
        None,
        stop,
        requested,
        Default::default(),
        Some(Arc::new(super::IdentityConnection::open(policy))),
    )
    .await;
}

/// Send a picker request through the regular HTTP listener, not the identity probe.
#[cfg(test)]
pub(crate) async fn probe_picker(
    gateway: std::sync::Arc<vis_gateway_core::Gateway>,
    request: HttpRequest<http_body_util::Full<hyper::body::Bytes>>,
) -> (u16, Vec<u8>) {
    use hyper_util::rt::TokioIo;
    use tokio::net::{TcpListener, TcpStream};

    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let client = TcpStream::connect(listener.local_addr().unwrap())
        .await
        .unwrap();
    let (socket, peer) = listener.accept().await.unwrap();
    let server = tokio::spawn(serve_test_connection(socket, peer, gateway));
    let (mut client, connection) = hyper::client::conn::http1::handshake(TokioIo::new(client))
        .await
        .unwrap();
    let driver = tokio::spawn(connection);
    let mut request = request;
    request.headers_mut().insert(
        Header::Host.name(),
        listener.local_addr().unwrap().to_string().parse().unwrap(),
    );
    let response = client.send_request(request).await.unwrap();
    let status = response.status().as_u16();
    let bytes = response
        .into_body()
        .collect()
        .await
        .unwrap()
        .to_bytes()
        .to_vec();
    drop(client);
    driver.await.unwrap().unwrap();
    server.await.unwrap();
    (status, bytes)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::client_proof::site::seats::Taking;
    use std::sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    };
    use vis_crypto::jws::Invalid;

    #[tokio::test]
    async fn a_failed_stop_of_a_removed_person_is_tried_again() {
        use std::sync::atomic::AtomicUsize;
        use vis_gateway_core::{ApiError, Config, Gateway, Ports, ports::Readiness, services};

        /// The store fails twice and then works.
        struct Flaky(AtomicUsize);
        impl vis_gateway_core::turns::Turns for Flaky {
            fn end_member(&self, owner: String) -> services::ApiFuture<'_, ()> {
                Box::pin(async move {
                    assert_eq!(owner, "bob");
                    if self.0.fetch_add(1, Ordering::SeqCst) < 2 {
                        return Err(ApiError::new(500, "store", "The store failed."));
                    }
                    Ok(())
                })
            }
        }
        let turns = Arc::new(Flaky(AtomicUsize::new(0)));
        let gateway = Arc::new(Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(vis_gateway_core::testing::ManualClock::default()),
                random: Arc::new(crate::server::NativeRandom),
                spawner: Arc::new(crate::server::NativeSpawner),
            },
            Readiness::Ready,
            services::Services {
                turns: turns.clone(),
                ..Default::default()
            },
        ));
        let finished = Arc::new(AtomicBool::new(false));
        let notice = finished.clone();
        // The owner hears of the failure, and the host goes on alone.
        assert!(
            stop_work(
                Arc::downgrade(&gateway),
                "bob".into(),
                Box::new(move || notice.store(true, Ordering::SeqCst))
            )
            .await
            .is_err()
        );
        for _ in 0..500 {
            if turns.0.load(Ordering::SeqCst) == 3 {
                break;
            }
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
        tokio::time::sleep(STOP_AGAIN * 5).await;
        assert!(finished.load(Ordering::SeqCst));
        assert_eq!(
            turns.0.load(Ordering::SeqCst),
            3,
            "it stops after a success"
        );
    }

    #[test]
    fn identity_blocks_helpers_through_shutdown() {
        if !crate::login_env::tests::is_own_process(std::thread::current().name().unwrap()) {
            return;
        }
        restrict_helpers();
        vis_gateway_core::host_helpers::require().unwrap();
        install(Box::new(Slow(Arc::default())));
        restrict_helpers();
        crate::login_env::begin();
        assert!(!vis_contract::env::login::is_read());
        close();
        let denied = std::thread::spawn(vis_gateway_core::host_helpers::require)
            .join()
            .unwrap()
            .unwrap_err();
        assert_eq!(denied.kind(), io::ErrorKind::PermissionDenied);
    }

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

        fn on_removal(&mut self, _: crate::client_proof::site::seats::EndWork) {}

        fn enter(&self, _: &Bearer) -> Result<Entrant, Invalid> {
            // The test process ends its login with this file.
            if Path::new("ended").exists() {
                return Err(Invalid);
            }
            (*ENTRANT.lock()).ok_or(Invalid)
        }

        fn seat(&self, _: &Bearer) -> Result<Taking, Invalid> {
            let row = "00000000-0000-4000-8000-000000000066";
            Ok(Box::pin(std::future::ready(Ok(row.into()))))
        }
    }

    #[tokio::test]
    async fn chat_upload_body_is_only_read_with_a_live_login() {
        struct Unread;
        impl hyper::body::Body for Unread {
            type Data = hyper::body::Bytes;
            type Error = std::convert::Infallible;

            fn poll_frame(
                self: std::pin::Pin<&mut Self>,
                _: &mut Context<'_>,
            ) -> Poll<Option<Result<hyper::body::Frame<Self::Data>, Self::Error>>> {
                panic!("a refused ticket must not poll the upload body");
            }
        }
        let _turn = alone().await;
        install(Box::new(Slow(Arc::default())));
        ENTRANT.set(None);
        let login = format!("Vis-Identity {}.{}", "01".repeat(32), "02".repeat(64));
        let request = |path| {
            HttpRequest::post(path)
                .header(Header::Host.name(), "gateway")
                .header(Header::ContentType.name(), "application/json")
                .header(Header::Authorization.name(), &login)
        };
        let rejected = answer(request("/v1/identity/chat/write").body(Unread).unwrap()).await;
        assert_eq!(rejected.status(), hyper::StatusCode::FORBIDDEN);

        ENTRANT.set(Some(Entrant::Owner));
        let body = || http_body_util::Full::new(hyper::body::Bytes::from(vec![b' '; LIMIT + 1]));
        let accepted = answer(request("/v1/identity/chat/write").body(body()).unwrap()).await;
        let unchanged = answer(request("/v1/identity/chat/history").body(body()).unwrap()).await;
        ENTRANT.set(None);
        close();
        assert_eq!(accepted.status(), hyper::StatusCode::OK);
        assert_eq!(unchanged.status(), hyper::StatusCode::FORBIDDEN);
    }

    #[tokio::test]
    async fn identity_replies_sample_gateway_time_after_work() {
        let _turn = alone().await;
        install(Box::new(Slow(Arc::new(AtomicBool::new(false)))));
        let request = HttpRequest::post("/v1/identity/status")
            .header("host", "gateway")
            .header(Header::ContentType.name(), "application/json")
            .body(http_body_util::Full::new(hyper::body::Bytes::from("{}")))
            .unwrap();
        let before = super::super::wall_ms();
        let response = answer(request).await;
        close();
        assert_eq!(response.status(), hyper::StatusCode::OK);
        assert!(
            response.headers()[Header::WorkMs.name()]
                .to_str()
                .unwrap()
                .parse::<u64>()
                .is_ok()
        );
        let time = response.headers()[Header::TimeMs.name()]
            .to_str()
            .unwrap()
            .parse::<u64>()
            .unwrap();
        assert!((before..=super::super::wall_ms()).contains(&time));
    }

    #[tokio::test(flavor = "current_thread")]
    async fn a_dropped_request_still_finishes_its_work() {
        let _turn = alone().await;
        let finished = Arc::new(AtomicBool::new(false));
        async {
            install(Box::new(Slow(finished.clone())));
            let request = HttpRequest::post("/v1/identity/council/invite")
                .header("host", "gateway")
                .header(Header::ContentType.name(), "application/json")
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
    /// Who every login belongs to in a test process. Nobody by default.
    static ENTRANT: Lock<Option<Entrant>> = Lock::new(None);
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

    /// A reader that paused past the end of the login gets nothing more.
    #[test]
    fn a_paused_reader_gets_nothing_after_the_login_ended() {
        use std::{future::poll_fn, time::Duration};
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        runtime.block_on(async {
            let source = |_: &mut Context<'_>| Poll::Ready(Some(vec![1]));
            let (every, limit) = (Duration::from_millis(100), Duration::from_millis(200));
            let Body::Stream(mut answer) =
                watched(source, std::time::Instant::now(), every, limit, || async {
                    tokio::time::sleep(Duration::from_millis(50)).await;
                    false
                })
            else {
                panic!("no stream");
            };
            assert!(poll_fn(|cx| answer.as_mut().poll_next(cx)).await.is_some());
            std::thread::sleep(Duration::from_millis(300));
            assert_eq!(poll_fn(|cx| answer.as_mut().poll_next(cx)).await, None);

            // The same when the answer took long to start.
            let since = std::time::Instant::now();
            std::thread::sleep(Duration::from_millis(300));
            let Body::Stream(mut answer) = watched(source, since, every, limit, || async {
                tokio::time::sleep(Duration::from_millis(50)).await;
                false
            }) else {
                panic!("no stream");
            };
            assert_eq!(poll_fn(|cx| answer.as_mut().poll_next(cx)).await, None);
        });
    }

    /// End the login while an event stream is open and a body is half sent. Gives the
    /// status of the stream, whether it ended, and the status of the other request.
    fn after_the_login(port: u16, login: &str, ended: &Path) -> (u16, bool, u16) {
        use std::io::{Read, Write};
        use std::time::{Duration, Instant};
        let open = |request: &str| {
            let mut socket = std::net::TcpStream::connect(("127.0.0.1", port)).unwrap();
            socket
                .set_read_timeout(Some(Duration::from_millis(200)))
                .unwrap();
            let head = format!(
                "{request} HTTP/1.1\r\nhost: 127.0.0.1:{port}\r\nx-vis-protocol: 26\r\nauthorization: {login}\r\n"
            );
            socket.write_all(head.as_bytes()).unwrap();
            socket
        };
        // Read until the end of the answer, `enough` or the deadline.
        let read = |socket: &mut std::net::TcpStream, enough: &str| {
            let deadline = Instant::now() + Duration::from_secs(8);
            let (mut text, mut chunk) = (String::new(), [0; 4096]);
            while Instant::now() < deadline {
                match socket.read(&mut chunk) {
                    Ok(0) => return (text, true),
                    Ok(size) => text.push_str(&String::from_utf8_lossy(&chunk[..size])),
                    Err(error)
                        if matches!(
                            error.kind(),
                            io::ErrorKind::WouldBlock | io::ErrorKind::TimedOut
                        ) => {}
                    Err(_) => return (text, true),
                }
                if !enough.is_empty() && text.contains(enough) {
                    break;
                }
            }
            (text, false)
        };
        let status = |text: &str| -> u16 {
            text.split(' ')
                .nth(1)
                .and_then(|code| code.parse().ok())
                .unwrap_or_default()
        };
        let id = std::fs::read_to_string(ended.with_file_name("session")).unwrap();
        let mut events = open(&format!("GET /v1/events?sids={id}:0"));
        events
            .write_all(b"accept: text/event-stream\r\nconnection: close\r\n\r\n")
            .unwrap();
        let (head, _) = read(&mut events, "\r\n\r\n");
        let body = r#"{"root":"/no-such-folder"}"#;
        let (first, rest) = body.split_at(5);
        let mut post = open("POST /v1/sessions/actions/archive");
        let length = body.len();
        write!(
            post,
            "content-type: application/json\r\ncontent-length: {length}\r\nconnection: close\r\n\r\n{first}"
        )
        .unwrap();
        // The gateway checks the login of the head before it ends.
        std::thread::sleep(Duration::from_millis(500));
        std::fs::write(ended, "").unwrap();
        post.write_all(rest.as_bytes()).unwrap();
        let (answer, _) = read(&mut post, "");
        let (_, is_over) = read(&mut events, "");
        (status(&head), is_over, status(&answer))
    }

    /// The status of an owner route. Waits until the store is open.
    fn owner_status(port: u16, login: Option<&str>) -> u16 {
        get_status(port, login, "/v1/settings")
    }

    fn get_status(port: u16, login: Option<&str>, path: &str) -> u16 {
        use std::io::{Read, Write};
        let login = login.map_or_else(String::new, |l| format!("authorization: {l}\r\n"));
        for _ in 0..200 {
            let mut stream = std::net::TcpStream::connect(("127.0.0.1", port)).unwrap();
            let wait = Some(std::time::Duration::from_secs(20));
            stream.set_read_timeout(wait).unwrap();
            write!(
                stream,
                "GET {path} HTTP/1.1\r\nhost: 127.0.0.1:{port}\r\nx-vis-protocol: 26\r\n{login}connection: close\r\n\r\n"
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

    mod streams;

    fn fixture(entry: &str) -> (Child, impl Iterator<Item = io::Result<String>>) {
        use std::{
            io::BufRead,
            process::{Command, Stdio},
        };
        let (_, dir) = crate::host::runtime::scratch::create("vis-entry-").unwrap();
        let dir = dir.canonicalize().unwrap();
        std::fs::create_dir(dir.join("state")).unwrap();
        let name = "server::identity::tests::a_gateway_with_identity_gives_nobody_the_rights_of_the_owner_without_a_login";
        let child = Command::new(std::env::current_exe().unwrap())
            .args(["--exact", name, "--nocapture"])
            .env_clear()
            .current_dir(&dir)
            .env("HOME", &dir)
            .env("VIS_HOME", dir.join("state"))
            .env("TMPDIR", &dir)
            .env(ENTRY, entry)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut child = Child(child, dir);
        let lines = io::BufReader::new(child.0.stdout.take().unwrap()).lines();
        (child, lines)
    }

    #[test]
    fn a_gateway_with_identity_gives_nobody_the_rights_of_the_owner_without_a_login() {
        if let Ok(entry) = std::env::var(ENTRY) {
            if entry != "ordinary" {
                *ENTRANT.lock() = match entry.as_str() {
                    "owner" | "proxy" => Some(Entrant::Owner),
                    "member" => Some(Entrant::Member([1; 32])),
                    _ => None,
                };
                *GATEWAY.lock() = Some(vis_crypto::IdentityId::from_genesis(b"{}").unwrap());
                install(Box::new(Slow(Arc::default())));
            }
            let mut options =
                crate::Options::new(&Default::default(), &Default::default()).unwrap();
            assert!(!options.force_token);
            options.db = "state/vis.mdb".into();
            options.db_default = false;
            options.port = 0;
            if entry == "proxy" {
                let socket = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
                options.port = socket.local_addr().unwrap().port();
                std::fs::write("backend", options.port.to_string()).unwrap();
                options.advertise = Some("https://localhost".to_owned());
            }
            options.host = "127.0.0.1".into();
            {
                use vis_store::SessionStore as _;
                let home = std::env::current_dir().unwrap();
                let db = vis_store_sqlite::SqliteStore::open(home.join("state/vis.mdb")).unwrap();
                let project = home.join("work");
                std::fs::create_dir(&project).unwrap();
                let alias = home.join("alias");
                std::os::unix::fs::symlink(home.join("state"), &alias).unwrap();
                for (name, root) in [
                    ("parent", home.clone()),
                    ("private", home.join("state")),
                    ("alias-id", alias),
                ] {
                    let old = db
                        .session_create(&vis_store::NewSession {
                            root: root.to_string_lossy().into_owned(),
                            claimed: Some(true),
                            ..Default::default()
                        })
                        .unwrap();
                    std::fs::write(name, old).unwrap();
                }
                let id = db
                    .session_create(&vis_store::NewSession {
                        root: project.to_string_lossy().into_owned(),
                        claimed: Some(true),
                        ..Default::default()
                    })
                    .unwrap();
                std::fs::write("session", id).unwrap();
            }
            let runtime = crate::gateway_runtime().unwrap();
            runtime.block_on(crate::server::serve(options)).unwrap();
            return;
        }
        let mut statuses = Vec::new();
        let login = format!("Vis-Identity {}.{}", "1".repeat(64), "2".repeat(128));
        for entry in ["identity", "owner", "member", "ordinary"] {
            let (child, mut lines) = fixture(entry);
            let port = lines
                .find_map(|line| {
                    let line = line.unwrap();
                    let (_, port) = line.split_once("listening on http://127.0.0.1:")?;
                    port.trim().parse::<u16>().ok()
                })
                .unwrap();
            // Keep reading, so that a full pipe never stops the gateway.
            let reader = std::thread::spawn(move || lines.for_each(drop));
            let path = child.1.join("state/gateway.token");
            let token = if entry == "ordinary" {
                std::fs::read_to_string(path).unwrap()
            } else {
                assert!(!path.exists());
                assert!(!child.1.join("state/gateway/registry").exists());
                "legacy".to_owned()
            };
            statuses.push((
                owner_status(port, None),
                owner_status(port, Some(&format!("Bearer {}", token.trim()))),
                owner_status(port, Some(&login)),
            ));
            let proof = format!("Bearer {}", token.trim());
            let expected = if entry == "ordinary" { 200 } else { 401 };
            assert_eq!(
                get_status(port, Some(&proof), "/v1/fs"),
                expected,
                "{entry}"
            );
            for name in ["session", "parent", "private", "alias-id"] {
                let sid = std::fs::read_to_string(child.1.join(name)).unwrap();
                let status = get_status(port, Some(&proof), &format!("/v1/sessions/{sid}"));
                if entry == "ordinary" {
                    assert_eq!(status, 200);
                } else {
                    assert_eq!(status, 401, "{entry} {name}");
                    if entry == "owner" {
                        let authenticated =
                            get_status(port, Some(&login), &format!("/v1/sessions/{sid}"));
                        assert_eq!(
                            authenticated == 200,
                            name == "session",
                            "{entry} {name} {authenticated}"
                        );
                    }
                }
            }
            if entry == "owner" {
                let after = after_the_login(port, &login, &Path::new(&child.1).join("ended"));
                assert_eq!(after, (200, true, 401));
            }
            drop(child);
            reader.join().unwrap();
        }
        // Without a login, with the token, with an identity login.
        let expected = [
            (401, 401, 401),
            (401, 401, 200),
            // The host knows the member, and no route is open for members.
            (401, 401, 403),
            (200, 200, 401),
        ];
        assert_eq!(statuses, expected);
    }
}
