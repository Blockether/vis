//! The sockets, timers and tasks of the gateway. Tokio runs a task on any free thread.

use crate::{
    Options, build_id,
    discovery::{self, Registry},
    events::NativeEvents,
    release_version,
    store::NativeStore,
};
use http_body_util::BodyExt;
use hyper::{
    Request as HttpRequest, Response as HttpResponse,
    body::{Body as HttpBody, Bytes, Frame, Incoming, SizeHint},
    service::service_fn,
};
use hyper_util::rt::TokioIo;
use std::{
    borrow::Cow,
    collections::HashMap,
    convert::Infallible,
    future::pending,
    io::{self, Write},
    net::SocketAddr,
    pin::Pin,
    sync::{Arc, LazyLock, atomic::Ordering},
    task::{Context, Poll},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use tokio::{
    net::{TcpListener, TcpStream},
    runtime,
    sync::watch,
    task::JoinSet,
};
use vis_codec::lock::Lock;
use vis_contract::{foreign, runtime::RuntimeDescriptor};
use vis_gateway_core::{
    Body, BuildKind, Config, DEFAULT_HOST, Gateway, Header, Peer, Ports, Request, Response,
    ports::{BoxFuture, Clock, Random, Readiness, Spawner},
    services::{ApiFuture, ExtensionCounts, Services, SessionHost},
};

// The build stops when the state of the gateway cannot be shared between threads.
const _: () = {
    const fn shared<T: Send + Sync>() {}
    shared::<Gateway>();
    shared::<NativeEvents>();
    shared::<NativeStore>();
    shared::<crate::turns::NativeTurns>();
    shared::<vis_llm::ModelDriver>();
};

/// Milliseconds since the Unix epoch. A clock before 1970 gives 0.
pub(crate) fn wall_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis()
        .try_into()
        .unwrap_or(u64::MAX)
}

pub(crate) struct NativeClock(pub(crate) Instant);
impl Clock for NativeClock {
    fn wall_ms(&self) -> u64 {
        wall_ms()
    }
    fn monotonic_ms(&self) -> u64 {
        self.0.elapsed().as_millis() as u64
    }
    fn sleep(&self, ms: u64) -> BoxFuture<'_, ()> {
        Box::pin(tokio::time::sleep(Duration::from_millis(ms)))
    }
}

pub(crate) struct NativeRandom;
impl Random for NativeRandom {
    fn fill(&self, bytes: &mut [u8]) -> bool {
        getrandom::fill(bytes).is_ok()
    }
}

pub(crate) struct NativeSpawner;
impl Spawner for NativeSpawner {
    fn spawn(&self, work: BoxFuture<'static, ()>) {
        spawn(work);
    }
}

/// The detached host tasks of each runtime, or `None` when the gateway of the runtime
/// stopped. No task keeps the store open after that.
static DETACHED: LazyLock<Lock<HashMap<runtime::Id, Option<JoinSet<()>>>>> =
    LazyLock::new(Lock::default);

/// How often the gateway deletes expired secrets and checks the age of their key.
const SECRET_MAINTENANCE_MS: u64 = 3_600_000;

/// Run a host task that no caller waits for. A stopped gateway drops it instead.
// Keep one task allocation and scheduling path for these host services.
#[inline(never)]
pub(crate) fn spawn(work: BoxFuture<'static, ()>) {
    let mut detached = DETACHED.lock();
    let tasks = detached
        .entry(runtime::Handle::current().id())
        .or_insert_with(|| Some(JoinSet::new()));
    if let Some(tasks) = tasks {
        while tasks.try_join_next().is_some() {}
        tasks.spawn(work);
    }
}

/// How often the gateway checks that it still has a free thread.
const STALL_CHECK: Duration = Duration::from_millis(100);
/// A longer delay goes to the log: each session waited for a thread.
const STALL_LIMIT: Duration = Duration::from_millis(250);

/// Log each time that no thread was free to run a timer for too long.
async fn watch_stalls() {
    loop {
        let (start, cpu) = (Instant::now(), process_cpu());
        tokio::time::sleep(STALL_CHECK).await;
        let used = process_cpu()
            .zip(cpu)
            .map(|(now, then)| now.saturating_sub(then));
        if let Some(text) = stall(start.elapsed(), used) {
            glog!("{text}");
        }
    }
}

/// The log line of a check that ended late. `used` is the CPU time of all threads of the
/// gateway: high when Vis itself was busy, low when its threads waited or got no processor.
fn stall(elapsed: Duration, used: Option<Duration>) -> Option<String> {
    let late = elapsed.saturating_sub(STALL_CHECK);
    (late >= STALL_LIMIT).then(|| {
        let cpu = used.map_or_else(String::new, |used| {
            format!(" Vis used {} ms of CPU time.", used.as_millis())
        });
        format!(
            "No gateway thread was free for {} ms.{cpu}",
            late.as_millis()
        )
    })
}

/// The CPU time of all threads of this process.
#[cfg(unix)]
fn process_cpu() -> Option<Duration> {
    let mut time = libc::timespec {
        tv_sec: 0,
        tv_nsec: 0,
    };
    // SAFETY: `time` is a valid timespec for this call.
    let code = unsafe { libc::clock_gettime(libc::CLOCK_PROCESS_CPUTIME_ID, &raw mut time) };
    let (secs, nanos) = (time.tv_sec.try_into().ok()?, time.tv_nsec.try_into().ok()?);
    (code == 0).then(|| Duration::new(secs, nanos))
}

#[cfg(not(unix))]
fn process_cpu() -> Option<Duration> {
    None
}

#[cfg(test)]
#[test]
fn a_stall_says_how_long_no_thread_was_free() {
    let ms = Duration::from_millis;
    assert_eq!(stall(ms(349), Some(ms(300))), None);
    let text = |used| stall(ms(500), used).unwrap();
    assert_eq!(
        text(Some(ms(7))),
        "No gateway thread was free for 400 ms. Vis used 7 ms of CPU time."
    );
    assert_eq!(text(None), "No gateway thread was free for 400 ms.");
}

/// Stop each detached host task of this runtime and wait until it is dropped. A task that
/// still runs can start no other one.
pub(crate) async fn stop_detached() {
    let id = runtime::Handle::current().id();
    let tasks = DETACHED.lock().insert(id, None).flatten();
    if let Some(mut tasks) = tasks {
        tasks.shutdown().await;
    }
}

#[cfg(debug_assertions)]
mod browser_proxy;
pub(crate) mod voice;
mod working_tree;
pub(crate) use working_tree::vc_files;

#[derive(Default)]
pub(crate) struct NativeSessionHost {
    pub(crate) turns: Option<crate::turns::NativeTurns>,
    /// The log tree, `<home>/logs`, for the logs that `read_session` lists.
    pub(crate) logs: Option<std::path::PathBuf>,
    pub(crate) previews: crate::sound_settings::PreviewPlayer,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    pub(crate) runtime: Option<Arc<crate::host::runtime::Installed>>,
}
impl NativeSessionHost {
    /// Run `read` on the log tree in a blocking thread; no log tree reads as `empty`.
    fn on_logs<T: Send + 'static>(
        &self,
        empty: T,
        read: impl FnOnce(&std::path::Path) -> T + Send + 'static,
    ) -> ApiFuture<'_, T> {
        let root = self.logs.clone();
        Box::pin(async move {
            let Some(root) = root else { return Ok(empty) };
            tokio::task::spawn_blocking(move || read(&root))
                .await
                .map_err(|_| {
                    vis_gateway_core::ApiError::new(
                        500,
                        "internal-error",
                        "Cannot read the log files.",
                    )
                })
        })
    }
}

impl SessionHost for NativeSessionHost {
    fn history_logs(
        &self,
        id: String,
        turns: Vec<String>,
    ) -> ApiFuture<'_, Vec<vis_gateway_core::services::HistoryLog>> {
        self.on_logs(Vec::new(), move |root| {
            crate::session_logs::history(root, &id, &turns)
        })
    }

    fn history_log_text(&self, id: String, name: String) -> ApiFuture<'_, Option<String>> {
        self.on_logs(None, move |root| {
            crate::session_logs::history_text(root, &id, &name)
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn prompt(
        &self,
        facts: vis_gateway_core::store::SessionFacts,
        opts: vis_gateway_core::services::PromptOptions,
    ) -> ApiFuture<'_, Option<vis_gateway_core::services::PromptReply>> {
        Box::pin(async move {
            let started = Instant::now();
            let host = self.runtime.as_ref().ok_or_else(|| {
                vis_gateway_core::ApiError::new(
                    503,
                    "runtime-unavailable",
                    "Select an available session runtime.",
                )
            })?;
            let json = host.inspect_prompt(facts, opts).await?;
            let micros = u64::try_from(started.elapsed().as_micros()).unwrap_or(u64::MAX);
            Ok(json.map(|json| vis_gateway_core::services::PromptReply { json, micros }))
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn warm_prompt(&self, session: &vis_gateway_core::store::SessionFacts) {
        if let Some(runtime) = &self.runtime {
            runtime.warm_prompt(session.clone());
        }
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn extension_counts(&self) -> ExtensionCounts {
        self.runtime
            .as_ref()
            .map(|runtime| runtime.extension_counts())
            .unwrap_or_default()
    }

    fn release_session(&self, id: String) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            if let Some(turns) = &self.turns {
                turns.release_session(&id).await;
            }
            #[cfg(any(
                all(
                    any(target_os = "macos", target_os = "linux"),
                    any(target_arch = "aarch64", target_arch = "x86_64")
                ),
                all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
            ))]
            if let Some(runtime) = &self.runtime {
                runtime.release_session(&id).await;
                runtime.release_extension_session(&id).await;
            }
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn release_leases(&self, ids: Vec<String>) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            if let Some(runtime) = &self.runtime {
                runtime.shells.release(|(lease, _)| ids.contains(lease));
            }
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn runtimes(&self) -> ApiFuture<'_, Vec<RuntimeDescriptor>> {
        Box::pin(async {
            Ok(match &self.runtime {
                Some(host) => host.runtimes().await,
                None => Vec::new(),
            })
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn prepare(
        &self,
        input: vis_gateway_core::store::NewSession,
    ) -> ApiFuture<'_, vis_gateway_core::store::NewSession> {
        Box::pin(async move {
            let Some(host) = &self.runtime else {
                return Ok(input);
            };
            let is_member = input.is_member();
            let prepared = host.prepare_session(input).await;
            if let (true, Err(error)) = (is_member, &prepared) {
                // The member gets no cause. The text can hold settings, so only its kind is here.
                glog!(
                    "Cannot prepare the session of a member: {} {}",
                    error.status,
                    error.kind()
                );
            }
            prepared
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn run_tool(
        &self,
        session: vis_gateway_core::store::SessionFacts,
        activation: String,
        call: vis_contract::extensions::SessionToolRequest,
    ) -> ApiFuture<'_, serde_json::Value> {
        Box::pin(async move {
            let runtime = self.runtime.as_ref().ok_or_else(|| {
                vis_gateway_core::ApiError::new(
                    503,
                    "runtime-unavailable",
                    "Select an available session runtime.",
                )
            })?;
            Box::pin(runtime.run_tool(session, activation, call)).await
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn run_block(
        &self,
        session: vis_gateway_core::store::SessionFacts,
        activation: String,
        code: String,
    ) -> ApiFuture<'_, (String, bool)> {
        Box::pin(async move {
            if let Some(host) = &self.runtime {
                Box::pin(host.run_block(session, activation, code)).await
            } else {
                Err(vis_gateway_core::ApiError::new(
                    503,
                    "runtime-unavailable",
                    "Select an available session runtime.",
                ))
            }
        })
    }

    fn resolve_root(&self, current: Option<String>, path: String) -> ApiFuture<'_, String> {
        Box::pin(async move {
            let resolved = root_path(&path);
            let dir = if resolved.is_absolute() {
                resolved
            } else {
                let root = current.ok_or_else(|| {
                    vis_gateway_core::ApiError::new(
                        409,
                        "root-unavailable",
                        "Session root is unavailable.",
                    )
                })?;
                std::path::Path::new(&root).join(resolved)
            };
            canonical(&dir)
                .ok()
                .filter(|dir| dir.is_dir())
                .map(|dir| dir.to_string_lossy().into_owned())
                .ok_or_else(|| {
                    vis_gateway_core::ApiError::new(
                        400,
                        "invalid-request",
                        format!("Not a directory: {path}"),
                    )
                })
        })
    }

    fn transcript_template(&self) -> ApiFuture<'_, Option<String>> {
        Box::pin(async {
            let read = tokio::task::spawn_blocking(|| {
                let Some(root) = crate::site::web_root() else {
                    return Ok(None);
                };
                let file = root.join("transcript-export.html").canonicalize()?;
                file.starts_with(&root)
                    .then(|| std::fs::read_to_string(file))
                    .transpose()
            })
            .await
            .map_err(|_| {
                vis_gateway_core::ApiError::new(
                    500,
                    "internal-error",
                    "Cannot read the HTML export page.",
                )
            })?;
            match read {
                Ok(template) => Ok(template),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
                Err(_) => Err(vis_gateway_core::ApiError::new(
                    500,
                    "internal-error",
                    "Cannot read the HTML export page.",
                )),
            }
        })
    }

    fn canonical_root(&self, root: String) -> ApiFuture<'_, String> {
        Box::pin(async move {
            let path = root_path(&root);
            canonical(&path)
                .or_else(|_| std::path::absolute(&path))
                .map(|p| p.to_string_lossy().into_owned())
                .map_err(|_| {
                    vis_gateway_core::ApiError::new(400, "invalid-request", "Invalid session root")
                })
        })
    }

    fn preview_setting(&self, id: String, slot: String, value: String) -> ApiFuture<'_, bool> {
        self.previews.preview(id, slot, value)
    }

    fn session_root(&self, root: String) -> ApiFuture<'_, String> {
        Box::pin(async move {
            let path = root_path(&root);
            if !root.trim().is_empty()
                && let Ok(path) = canonical(&path)
                && path.is_dir()
            {
                return Ok(path.to_string_lossy().into_owned());
            }
            Err(vis_gateway_core::ApiError::new(
                400,
                "not-a-directory",
                "root must be an existing directory",
            )
            .public("root must be an existing directory"))
        })
    }
}

/// Resolve a session root. On Windows it is a plain drive path, not a
/// verbatim `\\?\` path, so that the native jail and each client see one form.
pub(crate) fn canonical(path: &std::path::Path) -> std::io::Result<std::path::PathBuf> {
    #[cfg(windows)]
    return crate::compat::fs::canonicalize(path);
    #[cfg(not(windows))]
    path.canonicalize()
}

/// [`canonical`] as a path method.
pub(crate) trait Canonical {
    fn canonical(&self) -> std::io::Result<std::path::PathBuf>;
}

impl Canonical for std::path::Path {
    fn canonical(&self) -> std::io::Result<std::path::PathBuf> {
        canonical(self)
    }
}

fn root_path(root: &str) -> std::path::PathBuf {
    let root = root.trim();
    if let Some(home) = vis_contract::env::home() {
        if root == "~" {
            return home;
        }
        if let Some(rest) = root.strip_prefix("~/").or_else(|| root.strip_prefix("~\\")) {
            return home.join(rest.trim_start_matches('/'));
        }
    }
    root.into()
}

pub(crate) fn host_name(host: &str) -> &str {
    host.strip_prefix('[')
        .and_then(|h| h.strip_suffix(']'))
        .unwrap_or(host)
}

fn wildcard(host: &str) -> bool {
    matches!(host, "" | "0.0.0.0" | "::" | "[::]")
}

pub(crate) fn url(host: &str, port: u16) -> String {
    if host.contains(':') {
        format!("http://[{}]:{port}", host_name(host))
    } else {
        format!("http://{host}:{port}")
    }
}

fn tailscale(ip: std::net::Ipv4Addr) -> bool {
    let [a, b, _, _] = ip.octets();
    a == 100 && (64..=127).contains(&b)
}

/// Hosts worth a pairing link, in preference order: a concrete bind host only,
/// else the interface addresses with Tailscale first, then the LAN, then the rest.
pub(crate) fn candidate_hosts(host: &str) -> Vec<String> {
    if !wildcard(host) && !matches!(host, "127.0.0.1" | "localhost") {
        return vec![host.to_owned()];
    }
    let mut ips = interface_ipv4();
    ips.sort_by_key(|ip| {
        if tailscale(*ip) {
            0
        } else if ip.is_private() {
            1
        } else {
            2
        }
    });
    ips.into_iter().map(|ip| ip.to_string()).collect()
}

/// The Tailscale (100.64/10) addresses of the live interfaces.
pub(crate) fn tailscale_hosts() -> Vec<String> {
    interface_ipv4()
        .into_iter()
        .filter(|ip| tailscale(*ip))
        .map(|ip| ip.to_string())
        .collect()
}

pub(crate) fn reachable_addresses(host: &str, port: u16) -> Vec<String> {
    let mut addresses: Vec<_> = candidate_hosts(host).iter().map(|h| url(h, port)).collect();
    if wildcard(host) {
        addresses.push(url(DEFAULT_HOST, port));
    }
    addresses
}

#[cfg(unix)]
fn interface_ipv4() -> Vec<std::net::Ipv4Addr> {
    let mut ips = Vec::new();
    let mut list = std::ptr::null_mut();
    // SAFETY: getifaddrs writes one pointer. Each non-null link and its address
    // remain valid until freeifaddrs; the family check selects the IPv4 layout.
    unsafe {
        if libc::getifaddrs(&mut list) != 0 {
            return ips;
        }
        let mut entry = list;
        while let Some(iface) = entry.as_ref() {
            entry = iface.ifa_next;
            if iface.ifa_flags & (libc::IFF_LOOPBACK as u32 | libc::IFF_UP as u32)
                != libc::IFF_UP as u32
            {
                continue;
            }
            let Some(addr) = iface.ifa_addr.as_ref() else {
                continue;
            };
            if i32::from(addr.sa_family) != libc::AF_INET {
                continue;
            }
            let addr = &*iface.ifa_addr.cast::<libc::sockaddr_in>();
            let ip = std::net::Ipv4Addr::from(addr.sin_addr.s_addr.to_ne_bytes());
            if !ip.is_loopback() && !ips.contains(&ip) {
                ips.push(ip);
            }
        }
        if !list.is_null() {
            libc::freeifaddrs(list);
        }
    }
    ips
}

#[cfg(not(unix))]
fn interface_ipv4() -> Vec<std::net::Ipv4Addr> {
    Vec::new()
}

#[cfg(all(
    test,
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
#[test]
fn local_policy_rejects_an_ephemeral_port_before_bind() {
    assert!(IdentityBind::plan("127.0.0.1", 0, Some("127.0.0.1:7890"), None).is_err());
}

struct IdentityBind {
    address: SocketAddr,
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    policy: Option<ingress::Policy>,
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
impl IdentityBind {
    fn plan(
        host: &str,
        port: u16,
        local: Option<&str>,
        advertised: Option<&str>,
    ) -> io::Result<Self> {
        let address = SocketAddr::new(ingress::bind_host(host)?, port);
        // Only unpinned test portals may request a system-assigned port.
        let policy = if cfg!(test) && port == 0 && local.is_none() && advertised.is_none() {
            None
        } else {
            Some(ingress::Policy::new(address, local)?.advertised(advertised)?)
        };
        Ok(Self { address, policy })
    }

    fn bound(self, actual: SocketAddr) -> io::Result<ingress::Policy> {
        match self.policy {
            Some(policy) if actual == self.address => Ok(policy),
            Some(_) => Err(io::Error::other("Identity listener address changed.")),
            None => identity_policy(actual),
        }
    }
}

async fn open(
    host: &str,
    port: u16,
    identity: Option<&IdentityBind>,
) -> io::Result<(TcpListener, Option<TcpListener>)> {
    let bind = if host.is_empty() {
        "0.0.0.0"
    } else {
        host_name(host)
    };
    let mirror = host != DEFAULT_HOST && !wildcard(host);
    let deadline = Instant::now() + Duration::from_secs(6);
    loop {
        let result = async {
            if let Some(binding) = identity {
                let listener = TcpListener::bind(binding.address).await?;
                return Ok((listener, None));
            }
            let primary = TcpListener::bind((bind, port)).await?;
            let actual_port = primary.local_addr()?.port();
            // A specific hostname can resolve to the mirror address itself.
            let mirror = if mirror && primary.local_addr()?.ip() != std::net::Ipv4Addr::LOCALHOST {
                Some(TcpListener::bind((DEFAULT_HOST, actual_port)).await?)
            } else {
                None
            };
            Ok((primary, mirror))
        }
        .await;
        match result {
            Err(ref err)
                if matches!(
                    io::Error::kind(err),
                    io::ErrorKind::AddrInUse
                        | io::ErrorKind::AddrNotAvailable
                        | io::ErrorKind::PermissionDenied
                ) && Instant::now() < deadline =>
            {
                tokio::time::sleep_until(tokio::time::Instant::from_std(
                    deadline.min(Instant::now() + Duration::from_millis(150)),
                ))
                .await
            }
            _ => return result,
        }
    }
}

#[derive(Default)]
struct PidCache(Lock<HashMap<i64, (u64, bool)>>);
impl PidCache {
    fn alive(&self, pid: i64, now: u64) -> bool {
        let mut cache = self.0.lock();
        let (at, live) = cache
            .entry(pid)
            .or_insert_with(|| (now, discovery::pid_alive(pid)));
        if now.saturating_sub(*at) >= 5000 {
            (*at, *live) = (now, discovery::pid_alive(pid));
        }
        *live
    }

    fn trim(&self, now: u64) {
        self.0
            .lock()
            .retain(|_, (at, _)| now.saturating_sub(*at) <= 5000);
    }
}

/// Refresh the local model settings from `config.yml` and `state.yml`.
async fn model_settings(
    port: std::sync::Weak<vis_inference::NativeInference>,
    files: Arc<dyn vis_config::ConfigFiles>,
    paths: vis_config::ConfigPaths,
) {
    use vis_config::{BuiltIn, settings::global_value};
    let mut preload_enabled = false;
    loop {
        let Some(live) = port.upgrade() else {
            return;
        };
        let read = vis_config::Config::read(files.clone(), paths.clone(), Default::default()).await;
        if let Ok(config) = read {
            let text = |setting| foreign::view::<Option<String>>(global_value(&config, setting));
            let idle = vis_inference::ModelIdle::from_settings(
                BuiltIn::ALL
                    .iter()
                    .filter(|setting| setting.wire().starts_with("engine_idle_"))
                    .filter_map(|&setting| Some((setting.wire(), text(setting)?))),
            );
            let limits = vis_inference::SpeechLimits::from_settings(
                text(BuiltIn::SpeechModelMemory).as_deref(),
            );
            let preload = global_value(&config, BuiltIn::SpeechPreloadModel) == true;
            // Preload once on start or enable. Polling must not keep an idle model alive.
            live.set_model_limits(idle, limits, preload && !preload_enabled);
            preload_enabled = preload;
        }
        drop(live);
        tokio::time::sleep(Duration::from_secs(30)).await;
    }
}

pub(crate) async fn build_gateway(
    config: Config,
    options: &Options,
    store: NativeStore,
    clock: Arc<NativeClock>,
    owned_stdio: bool,
    voice: Option<Arc<voice::Registry>>,
) -> io::Result<(Arc<Gateway>, Arc<NativeEvents>, Arc<NativeStore>)> {
    let home = &options.home;
    let store = Arc::new(store);
    let events = Arc::new(NativeEvents::new(store.clone(), clock.clone()));
    let (services, turns, speech) = crate::host::join(
        home.clone(),
        store.clone(),
        events.clone(),
        clock.clone(),
        owned_stdio,
    )
    .await?;
    #[cfg(feature = "turn-fixture")]
    let (services, turns) = if let Some(fixture) = crate::turns::fixture::from_env(&config.host)? {
        let mut services = services;
        services.routing = Arc::new(crate::turns::fixture::FixtureRouting);
        let turns = crate::turns::NativeTurns::with_factories(
            store.clone(),
            events.clone(),
            clock.clone(),
            fixture,
        );
        services.turns = Arc::new(turns.clone());
        (services, turns)
    } else {
        (services, turns)
    };
    let inference = Arc::new(vis_inference::NativeInference::open(home));
    if config.kind == BuildKind::Dev {
        inference.record_to(home.join("dictation-debug"));
    }
    inference.bind_spoken_languages((*store).clone());
    inference.bind_remote(speech);
    spawn(Box::pin(model_settings(
        Arc::downgrade(&inference),
        services.configuration.files.clone(),
        services.configuration.paths.clone(),
    )));
    let voice_media = voice.map(|voice| -> Arc<dyn vis_gateway_core::services::VoiceMedia> {
        voice.bind_store(store.clone());
        voice.bind(inference.clone());
        voice
    });
    let gateway = Arc::new(Gateway::with_services(
        config,
        Ports {
            clock,
            random: Arc::new(NativeRandom),
            spawner: Arc::new(NativeSpawner),
        },
        Readiness::Starting,
        Services {
            voice_media,
            inference: Some(inference),
            site: Some(Arc::new(crate::site::NativeSite::new(home))),
            snapshots: Some(store.clone()),
            ..services
        },
    ));
    if let Ok(settings) =
        crate::config::read_config(&options.home, None, vis_config::ConfigSources::default()).await
    {
        gateway.set_secrets_redact(vis_gateway_core::secrets::redact_setting(
            &settings.global_raw(),
        ));
        turns
            .configure_injection(&options.home, &settings.global_raw())
            .await;
    }
    events.attach_push(&gateway);
    turns.attach(&gateway);
    turns.start_retention();
    drop(turns);
    Ok((gateway, events, store))
}

// Recovery can leave large empty regions in the macOS allocator.
#[cfg(target_os = "macos")]
fn release_recovery_memory() {
    unsafe extern "C" {
        fn malloc_zone_pressure_relief(zone: *mut libc::c_void, goal: usize) -> usize;
    }
    // SAFETY: libmalloc accepts null for all zones and zero for all free pages.
    unsafe { malloc_zone_pressure_relief(std::ptr::null_mut(), 0) };
}

pub(crate) async fn serve(options: Options) -> io::Result<()> {
    serve_with_agent(
        options,
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        ))]
        None,
    )
    .await
}

pub(crate) async fn serve_with_agent(
    mut options: Options,
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    mut native: Option<(crate::local_agent::Listener, crate::local_agent::Device)>,
) -> io::Result<()> {
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    identity::restrict_helpers();
    #[cfg(unix)]
    crate::login_env::begin();
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    ))]
    let verified = identity::local::verified(&options)?;
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    ))]
    let ordinary_store = verified.is_none();
    #[cfg(not(all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    )))]
    let ordinary_store = true;
    if ordinary_store {
        crate::store::backend::require_ordinary(&options.home)?;
        crate::store::backend::reserve_home(&options.home)?;
    }
    let settings =
        crate::config::read_config(&options.home, None, vis_config::ConfigSources::default()).await;
    let notices = match &settings {
        Ok(config) => crate::config::host_notices(config),
        Err(error @ vis_config::ConfigError::Invalid { .. }) => {
            return Err(io::Error::other(error.to_string()));
        }
        Err(_) => Vec::new(),
    };
    let spec = match &settings {
        Ok(config) => crate::config::StartPart::Store.read(config).await,
        Err(_) => None,
    };
    let backend = if ordinary_store {
        let backend = crate::store::backend::Backend::configured(
            spec.as_ref(),
            &options.db,
            options.db_default,
        )?;
        backend.reserve()?;
        backend
    } else {
        crate::store::backend::Backend::Sqlite(options.db.clone())
    };
    options.db = backend.path().to_owned();
    let store_file = backend.store_file();
    let mut store_watch = StoreWatch::default();
    if !notices.is_empty() {
        let report = vis_config::report(&notices);
        let _ = io::stderr().write_all(report.as_bytes());
    }
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let binding = identity::active()
        .then(|| {
            IdentityBind::plan(
                &options.host,
                options.port,
                identity::local::authority_for_listener().as_deref(),
                options.advertise.as_deref(),
            )
        })
        .transpose()?;
    #[cfg(not(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    )))]
    let binding: Option<IdentityBind> = None;
    let has_identity = binding.is_some();
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let mut opening = {
        let main = match &backend {
            crate::store::backend::Backend::Sqlite(dir) => Some(dir.into()),
            crate::store::backend::Backend::SqliteMemory => None,
        };
        identity::prepare(&options.home, main, &options.token_file)?
    };
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    if has_identity != opening.is_some() {
        return Err(io::Error::other(
            "Identity startup changed during preparation.",
        ));
    }
    let listeners = open(&options.host, options.port, binding.as_ref()).await?;
    let address = listeners.0.local_addr()?;
    let port = address.port();
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let identity_ingress = binding.map(|plan| plan.bound(address)).transpose()?;
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let ingress_for_connection = || {
        identity_ingress
            .clone()
            .map(IdentityConnection::open)
            .map(Arc::new)
    };
    #[cfg(not(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    )))]
    let ingress_for_connection = || None;
    let token = if has_identity {
        let mut bytes = [0; 32];
        if !NativeRandom.fill(&mut bytes) {
            return Err(io::Error::other(
                "Cannot generate internal gateway credentials.",
            ));
        }
        vis_contract::base64::base64_encode(&bytes)
    } else {
        discovery::token(&options.token_file)?
    };
    if !has_identity {
        crate::runtime_dir::log_service_start(port)?;
    }
    let clock = Arc::new(NativeClock(Instant::now()));
    let (registry, addresses, pairing) = if has_identity {
        (None, Vec::new(), None)
    } else {
        let registry = Registry::new(
            &options.home,
            &options.db,
            &options.host,
            port,
            &token,
            clock.wall_ms(),
        )?
        .map(Arc::new);
        let addresses = reachable_addresses(&options.host, port);
        let pairing = if options.pair && !options.managed {
            Some(crate::client::launch::pairing(
                &options.host,
                port,
                None,
                options.advertise.as_deref(),
                Some(&token),
            )?)
        } else {
            None
        };
        (registry, addresses, pairing)
    };
    let ordinary = || NativeStore::open(backend, options.home.clone());
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    ))]
    let opened = match verified {
        Some(local) => NativeStore::open_local(local, options.home.clone()),
        None => ordinary(),
    };
    #[cfg(not(all(
        feature = "identity-bootstrap",
        any(target_os = "linux", target_os = "macos")
    )))]
    let opened = ordinary();
    let (store, mut store_ready, worker) = opened?;
    let store = store.with_identity(has_identity);
    let mut store_starting = true;
    let config = Config {
        host: options.host.clone(),
        port,
        db: Some(options.db.clone()),
        token,
        force_token: options.force_token || has_identity,
        managed: options.managed && !has_identity,
        pid: Some(std::process::id()),
        version: Some(release_version().into()),
        build: build_id(),
        kind: if crate::release_tag().is_some() {
            BuildKind::Release
        } else {
            BuildKind::Dev
        },
        machine_name: None,
        addresses,
    };
    let voice = Arc::new(voice::Registry::default());
    if config.kind == BuildKind::Dev {
        voice.record_to(options.home.join("voice-debug"));
    }
    let (gateway, events, startup_store) =
        build_gateway(config, &options, store, clock, false, Some(voice.clone())).await?;
    #[cfg(unix)]
    let mut term = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate())?;
    #[cfg(unix)]
    let mut interrupt = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::interrupt())?;
    #[cfg(unix)]
    let _hangup = options
        .detached
        .then(|| tokio::signal::unix::signal(tokio::signal::unix::SignalKind::hangup()))
        .transpose()?;
    let stopped = async {
        #[cfg(unix)]
        tokio::select! { _ = term.recv() => (), _ = interrupt.recv(), if !options.detached => () }
        #[cfg(not(unix))]
        let _ = tokio::signal::ctrl_c().await;
    };
    tokio::pin!(stopped);
    if !has_identity {
        // A launcher can close this pipe after the first line. The gateway already listens, so a
        // refused banner write must not stop it.
        let mut banner = format!(
            "vis-agent gateway listening on {}\n",
            url(&options.host, port)
        );
        if gateway.requires_token() {
            banner.push_str(&format!("bearer token: {}\n", options.token_file.display()));
        } else {
            banner.push_str("auth: disabled (loopback default; pass --require-token to enable)\n");
        }
        if let Some(pairing) = pairing {
            banner.push_str(&pairing);
        }
        let mut out = io::stdout().lock();
        let _ = out.write_all(banner.as_bytes()).and_then(|()| out.flush());
    }
    // Report hosts that cannot run either Linux jail before the first tool call.
    if cfg!(target_os = "linux")
        && let Some(found) = vis_tools::jail::userns::diagnose(
            &vis_tools::jail::userns::probe(),
            vis_tools::jail::userns::landlock_available(),
        )
    {
        glog!("vis-agent: warning: {}\n{}", found.problem, found.fix);
    }
    let mut tasks = JoinSet::new();
    let (stop, _) = watch::channel(false);
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let mut agent_tasks = JoinSet::new();
    let mut event_tasks = JoinSet::new();
    event_tasks.spawn(watch_stalls());
    #[cfg(debug_assertions)]
    if !has_identity && options.port == browser_proxy::DEV_GATEWAY {
        event_tasks.spawn(browser_proxy::run());
    }
    let (requested, mut shutdown) = watch::channel(false);
    let mut reaper = tokio::time::interval(Duration::from_secs(1));
    reaper.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
    let pids = PidCache::default();
    let automation_busy = Arc::new(std::sync::atomic::AtomicBool::new(false));
    loop {
        tokio::select! {
            biased;
            () = &mut stopped => break,
            _ = shutdown.wait_for(|&stop| stop) => break,
            ready = &mut store_ready, if store_starting => {
                store_starting = false;
                match ready {
                    Ok(Ok(())) => {
                        #[cfg(all(
                            feature = "identity-bootstrap",
                            any(target_os = "macos", target_os = "linux")
                        ))]
                        if let (Some(opening), Some(ingress)) = (opening.take(), &identity_ingress) {
                            identity::attach(opening, &startup_store, vec![ingress.origin()], &gateway).await?;
                        }
                        let abandoned = startup_store.recover_turns(false).await.map_err(|error| io::Error::other(format!("Cannot reconcile abandoned turns: {error:?}")))?;
                        // An updated gateway can start while the old one still exits.
                        event_tasks.spawn(settle_old_owners(startup_store.clone(), events.clone(), abandoned.owners));
                        gateway.services().turns.restore().await.map_err(|error| io::Error::other(format!("Cannot restore pending turns: {error:?}")))?;
                        let at = gateway.ports().clock.wall_ms();
                        let runs = startup_store.recover_automations(at).await.map_err(|error| io::Error::other(format!("Cannot reconcile abandoned automations: {error:?}")))?;
                        let deliveries = gateway.clone();
                        event_tasks.spawn(async move {
                            for (automation, run) in runs {
                                let _ = vis_gateway_core::automation::deliver_terminal(&deliveries, &automation, &run).await;
                            }
                        });
                        events.end_dead_turns(abandoned.closed).await;
                        #[cfg(target_os = "macos")]
                        release_recovery_memory();
                        // Log maintenance: delete old logs by age and total size.
                        let logs = crate::runtime_dir::logs(&options.home);
                        let outputs = options.home.join(crate::log_retention::OUTPUT_DIR);
                        event_tasks.spawn(async move {
                            let policy = crate::log_retention::Policy::from_env();
                            loop {
                                let root = logs.clone();
                                let outputs = outputs.clone();
                                let _ = tokio::task::spawn_blocking(move || {
                                    let now = crate::log_retention::now_ms();
                                    crate::log_retention::sweep(&root, policy, now, false);
                                    crate::log_retention::sweep_output(&outputs, now);
                                }).await;
                                tokio::time::sleep(Duration::from_millis(crate::log_retention::PERIOD_MS)).await;
                            }
                        });
                        // Secrets: delete expired ones and rotate the key, now and each hour.
                        let keeper = gateway.clone();
                        event_tasks.spawn(async move {
                            loop {
                                // A failed pass leaves the rows; the next pass tries again.
                                keeper.secrets_maintain().await.ok();
                                keeper.ports().clock.sleep(SECRET_MAINTENANCE_MS).await;
                            }
                        });
                        gateway.set_readiness(Readiness::Ready);
                        #[cfg(all(
                            feature = "identity-bootstrap",
                            any(target_os = "macos", target_os = "linux")
                        ))]
                        if let Some(ingress) = &identity_ingress {
                            if let Some((listener, device)) = native.take() {
                                agent_tasks.spawn(agent::serve(listener, device, address, gateway.clone(), requested.clone(), voice.clone()));
                            }
                            let _ = writeln!(io::stdout().lock(), "vis-agent gateway (VIS-FED development) listening on {}", ingress.origin());
                        }
                        if gateway.services().automation_io.is_some() {
                            let callbacks=gateway.clone();
                            event_tasks.spawn(async move {
                                loop {
                                    let _=vis_gateway_core::automation::deliver_due(&callbacks).await;
                                    callbacks.ports().clock.sleep(1000).await;
                                }
                            });
                        }
                        let automation_running = Arc::new(std::sync::atomic::AtomicBool::new(false));
                        event_tasks.spawn(crate::awake::monitor(gateway.clone(), automation_running.clone()));
                        let automation_busy=automation_busy.clone();
                        let gateway = gateway.clone();
                        event_tasks.spawn(async move {
                            if gateway.services().extensions.automation_runner().is_some() {
                                let _ = gateway.services().extensions.reload(vis_gateway_core::extensions::ReloadTarget::Startup).await;
                            }
                            let mut scheduler = vis_gateway_core::automation::Scheduler::default();
                            loop {
                                let pass = scheduler.pass(&gateway).await;
                                automation_running.store(pass.as_ref().is_ok_and(|pass| pass.running), Ordering::SeqCst);
                                let wait = pass.map_or(1000, |pass| {
                                    automation_busy.store(pass.keep_awake, Ordering::SeqCst);
                                    pass.sleep_ms
                                });
                                gateway.ports().clock.sleep(wait).await;
                            }
                        });
                    },
                    Ok(Err(message)) => return Err(io::Error::other(message)),
                    Err(_) => return Err(io::Error::other("The store worker stopped.")),
                }
            }
            _ = reaper.tick() => {
                if !has_identity && let Some(owner) = options.owner
                    && !discovery::has_live_owner(owner) {
                    glog!("Gateway owner {} exited. Shutting down.", owner.owner_pid.unwrap_or_default());
                    break;
                }
                // SQLite keeps an open handle after unlink. Count only confirmed missing files.
                if !store_starting && let Some(file) = &store_file {
                    let is_missing = matches!(file.try_exists(), Ok(false));
                    store_watch.look(is_missing);
                    if store_watch.is_lost() {
                        glog!("Gateway store {} is missing. Shutting down.", file.display());
                        break;
                    }
                    if is_missing {
                        continue;
                    }
                }
                let now = gateway.ports().clock.monotonic_ms();
                pids.trim(now);
                let removed = gateway.reap_leases(&|pid| pids.alive(pid, now));
                gateway.release_lease_resources(removed).await;
                if let Some(registry) = &registry { let _ = registry.repair(); }
                if !automation_busy.load(Ordering::SeqCst) && gateway.managed_idle() {
                    tokio::time::sleep(Duration::from_millis(25)).await;
                    if !automation_busy.load(Ordering::SeqCst) && gateway.managed_idle() { break; }
                }
            }
            _ = tasks.join_next(), if !tasks.is_empty() => (),
            accepted = accept(&listeners), if !has_identity || !store_starting => match accepted {
            Ok((socket, peer)) => { tasks.spawn(connection(socket, peer, gateway.clone(), registry.clone(), stop.subscribe(), requested.clone(),
                voice.clone(), ingress_for_connection(),
            )); }
                Err(error) if matches!(error.kind(), io::ErrorKind::Interrupted | io::ErrorKind::ConnectionAborted | io::ErrorKind::ConnectionReset) => (),
                Err(error) => return Err(error),
            }
        }
    }
    drop(listeners);
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    agent_tasks.shutdown().await;
    // A request that waits for the login shell must not hold the exit until its limit. The
    // turns close first: none may start without the values of the shell.
    gateway.services().turns.close();
    vis_contract::env::login::give_up();
    stop.send_replace(true);
    let _ = tokio::time::timeout(Duration::from_secs(2), async {
        while tasks.join_next().await.is_some() {}
    })
    .await;
    tasks.shutdown().await;
    {
        voice.stop().await;
        // The voice host holds a store sender through its turn handle.
        drop(voice);
    }
    event_tasks.shutdown().await;
    let shutdown = gateway.services().turns.shutdown().await;
    // Sessions can outlive this function in worker threads: end their background programs now.
    crate::host::extensions::end_host_programs();
    // A detached task, such as an early worker start, can hold the store. The store worker
    // stops only after the last holder drops it.
    stop_detached().await;
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    identity::close();
    drop(startup_store);
    drop(events);
    drop(registry);
    drop(gateway);
    worker
        .join()
        .map_err(|_| io::Error::other("The store worker stopped."))?;
    vis_tools::native::index::flush_frecency();
    // Shutdown still cancels work and closes the workers. Its last step
    // writes turn state, which cannot succeed after the store is gone.
    match shutdown {
        Err(error) if store_watch.is_lost() && error.kind() == "store-unavailable" => Ok(()),
        result => {
            result.map_err(|error| io::Error::other(format!("Cannot end active turns: {error:?}")))
        }
    }
}

/// Looks at the store file once a second. A file that is away for a moment is not lost.
#[derive(Default)]
struct StoreWatch(u8);

impl StoreWatch {
    fn look(&mut self, is_missing: bool) {
        self.0 = if is_missing {
            self.0.saturating_add(1)
        } else {
            0
        };
    }

    fn is_lost(&self) -> bool {
        self.0 >= 4
    }
}

/// Interrupt the running turns of an old gateway once it exits, for at most 24 seconds.
async fn settle_old_owners(
    store: Arc<NativeStore>,
    events: Arc<NativeEvents>,
    mut owners: Vec<vis_store::PendingOwner>,
) {
    let limit = Duration::from_secs(24);
    let end = tokio::time::sleep(limit);
    tokio::pin!(end);
    while !owners.is_empty() {
        tokio::select! {
            () = discovery::owners_end(owners.clone()) => {}
            () = &mut end => {
                let left: Vec<_> = owners.iter().filter_map(|owner| owner.owner_pid).collect();
                glog!("Turns of gateway processes {left:?} stay running: they did not exit within {} seconds.", limit.as_secs());
                return;
            }
        }
        let abandoned = match store.recover_turns(false).await {
            Ok(abandoned) => abandoned,
            Err(error) => {
                glog!("Cannot reconcile abandoned turns: {error:?}");
                return;
            }
        };
        events.end_dead_turns(abandoned.closed).await;
        owners = abandoned.owners;
    }
}

async fn accept(
    listeners: &(TcpListener, Option<TcpListener>),
) -> io::Result<(TcpStream, SocketAddr)> {
    let (socket, peer) = tokio::select! {
        a = listeners.0.accept() => a,
        a = async { match &listeners.1 { Some(listener) => listener.accept().await, None => pending().await } } => a,
    }?;
    // Live text goes out in small writes. Without this, each one waits for the far side to
    // confirm the one before it. A socket that is already closed ends in its own connection.
    socket.set_nodelay(true).ok();
    Ok((socket, peer))
}

#[cfg(test)]
#[tokio::test]
async fn small_writes_do_not_wait_for_the_far_side() {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap();
    let _client = TcpStream::connect(address).await.unwrap();
    let (socket, _) = accept(&(listener, None)).await.unwrap();
    assert!(socket.nodelay().unwrap());
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
fn identity_policy(address: SocketAddr) -> io::Result<ingress::Policy> {
    ingress::Policy::new(
        address,
        identity::local::authority_for_listener().as_deref(),
    )
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
struct IdentityConnection {
    policy: ingress::Policy,
    native: Option<identity::Login>,
    finish: std::sync::atomic::AtomicBool,
}

#[cfg(not(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
)))]
enum IdentityConnection {}

impl IdentityConnection {
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    fn open(policy: ingress::Policy) -> Self {
        Self {
            policy,
            native: None,
            finish: std::sync::atomic::AtomicBool::new(false),
        }
    }
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    async fn flushed(&self) {
        // Hyper flushed and closed the pairing response before the prompt.
        if self.finish.load(Ordering::Relaxed) {
            let _ = crate::host::spawn_blocking(identity::local::finished).await;
        }
    }
}
#[allow(clippy::too_many_arguments)]
async fn connection(
    socket: TcpStream,
    peer: SocketAddr,
    gateway: Arc<Gateway>,
    registry: Option<Arc<Registry>>,
    mut stop: watch::Receiver<bool>,
    requested: watch::Sender<bool>,
    voice: Arc<voice::Registry>,
    ingress: Option<Arc<IdentityConnection>>,
) {
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let completion = ingress.clone();
    // stand-in: native jail lookup supplies jailed and denies a jailed socket before HTTP.
    let peer = Peer {
        loopback: peer.ip().is_loopback(),
        jailed: false,
    };
    let stopping = stop.clone();
    let server = hyper::server::conn::http1::Builder::new().serve_connection(
        TokioIo::new(socket),
        service_fn(move |request| {
            let gateway = gateway.clone();
            let registry = registry.clone();
            let requested = requested.clone();
            let voice = voice.clone();
            let stop = stopping.clone();
            let ingress = ingress.clone();
            async move {
                let response = answer(
                    request,
                    peer,
                    gateway,
                    registry,
                    requested,
                    voice,
                    ingress.as_deref(),
                )
                .await?;
                Ok::<_, hyper::Error>(end_with(response, stop))
            }
        }),
    );
    let server = server.with_upgrades();
    tokio::pin!(server);
    tokio::select! {
        result = &mut server => {
            #[cfg(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            ))]
            if result.is_ok() && let Some(http) = completion { http.flushed().await; }
            #[cfg(not(all(
                feature = "identity-bootstrap",
                any(target_os = "macos", target_os = "linux")
            )))]
            drop(result);
        }
        () = async { drop(stop.wait_for(|&stop| stop).await) } => { server.as_mut().graceful_shutdown(); drop(server.await); },
    }
}

// Check before copying to the single-value core header map.
fn ambiguous_credentials(headers: &hyper::HeaderMap) -> bool {
    [
        Header::Authorization,
        Header::GatewaySecret,
        Header::ClientId,
    ]
    .into_iter()
    .any(|header| {
        let values = headers.get_all(header.name());
        let mut values = values.iter();
        values.next().is_some_and(|v| v.to_str().is_err()) || values.next().is_some()
    })
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
mod agent;
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
pub(crate) mod identity;
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
pub(crate) mod ingress;

/// Copy the text headers. Several `accept-encoding` lines become one.
fn copy_headers(from: &hyper::HeaderMap, request: &mut Request) {
    for (name, value) in from {
        let Ok(value) = value.to_str() else {
            continue;
        };
        if name.as_str() == Header::AcceptEncoding.name() {
            request.headers.append_named(name.as_str(), value);
        } else {
            request
                .headers
                .insert_named(name.as_str(), value.to_owned());
        }
    }
}

type LoginCheck = Pin<Box<dyn Future<Output = bool> + Send>>;

/// The end of a request body, or a refusal when the login ended while the body arrived.
fn end_of_body(
    recheck: &mut Option<LoginCheck>,
    cx: &mut Context<'_>,
) -> Poll<Option<Result<Vec<u8>, vis_gateway_core::ApiError>>> {
    let Some(check) = recheck else {
        return Poll::Ready(None);
    };
    let is_live = std::task::ready!(check.as_mut().poll(cx));
    *recheck = None;
    if is_live {
        return Poll::Ready(None);
    }
    Poll::Ready(Some(Err(vis_gateway_core::ApiError::new(
        401,
        "unauthorized",
        "The login has ended.",
    )
    .closing())))
}

fn incoming_body(request: Request, mut body: Incoming, mut recheck: Option<LoginCheck>) -> Request {
    request.with_body_chunks(move |cx| {
        loop {
            match std::task::ready!(Pin::new(&mut body.frame()).poll(cx)) {
                Some(Ok(frame)) => {
                    if let Ok(bytes) = frame.into_data() {
                        return Poll::Ready(Some(Ok(bytes.into())));
                    }
                }
                Some(Err(_)) => {
                    return Poll::Ready(Some(Err(vis_gateway_core::ApiError::new(
                        400,
                        "invalid-request",
                        "The request body is not complete.",
                    )
                    .closing())));
                }
                None => return end_of_body(&mut recheck, cx),
            }
        }
    })
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
struct Admission {
    raw: HttpRequest<Incoming>,
    login: Option<(identity::Login, crate::client_proof::portal::Entrant)>,
    since: Instant,
}
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
async fn admit(
    http: &IdentityConnection,
    raw: HttpRequest<Incoming>,
    peer: Peer,
) -> Result<Admission, HttpResponse<WireBody>> {
    let since = Instant::now();
    let login = match http.policy.entry(&raw, peer) {
        ingress::Entry::Denied => return Err(identity::denied()),
        ingress::Entry::Identity => {
            if !identity::accepts(raw.uri().path()) {
                return Err(identity::denied());
            }
            let finish = http.policy.local
                && raw.method() == hyper::Method::POST
                && raw.uri().path() == "/v1/identity/device/finish";
            let mut response = identity::answer(raw).await;
            if finish && response.status().is_success() {
                response.headers_mut().insert(
                    Header::Connection.name(),
                    hyper::header::HeaderValue::from_static("close"),
                );
                http.finish.store(true, Ordering::Relaxed);
            }
            return Err(response);
        }
        ingress::Entry::Asset => {
            return Err(crate::site::web_asset_from(
                raw.method(),
                raw.uri().path(),
                raw.headers(),
                crate::site::local_web_root,
            )
            .await
            .map_or_else(identity_login_required, into_http));
        }
        ingress::Entry::Unauthorized if http.native.is_none() => {
            if !voice::Upgrade::identity_candidate(&raw) {
                return Err(identity_login_required());
            }
            None
        }
        ingress::Entry::Health => None,
        ingress::Entry::Data | ingress::Entry::Unauthorized => {
            let Some(sent) = http
                .native
                .clone()
                .or_else(|| identity::Login::read(raw.headers()))
            else {
                return Err(identity_login_required());
            };
            let Some(entrant) = sent.checked().await else {
                return Err(identity_login_required());
            };
            Some((sent, entrant))
        }
    };
    Ok(Admission { raw, login, since })
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
struct AccessContext {
    legacy: bool,
    media: bool,
    login: Option<(identity::Login, crate::client_proof::portal::Entrant)>,
    since: Instant,
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
impl AccessContext {
    fn voice_access(&self) -> voice::Access {
        use crate::client_proof::portal::Entrant;
        match (&self.login, self.legacy, self.media) {
            (_, true, _) => voice::Access::Legacy,
            (None, false, true) => voice::Access::Ticket,
            (Some((login, Entrant::Owner)), false, _) => voice::Access::Owner(login.clone()),
            _ => voice::Access::Denied,
        }
    }
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
async fn apply_login(
    mut request: Request,
    login: &Option<(identity::Login, crate::client_proof::portal::Entrant)>,
) -> Request {
    if let Some((sent, entrant)) = login {
        use crate::client_proof::portal::Entrant;
        match *entrant {
            Entrant::Owner => request = sent.clone().restrict(request.with_owner_login()),
            Entrant::Member(_) => {
                // Without a row the core refuses each route, also the open ones.
                let row = sent.seat().await.unwrap_or_default();
                let login = sent.clone();
                let entrant = *entrant;
                request = request
                    .with_member(&row)
                    .with_model_access(move |owner| login.clone().model_choice(entrant, owner));
            }
        }
    }
    if !request.is_remote_host() {
        request = request.with_host_check(Arc::new(|_| {
            Box::pin(async {
                Err(vis_gateway_core::ApiError::new(
                    403,
                    "host/folders-closed",
                    "Host folders are not available.",
                ))
            })
        }));
    }
    request
}
async fn legacy_response(raw: &HttpRequest<Incoming>) -> Option<HttpResponse<WireBody>> {
    if matches!(*raw.method(), hyper::Method::GET | hyper::Method::HEAD)
        && let Some(response) =
            crate::site::web_asset(raw.method(), raw.uri().path(), raw.headers()).await
    {
        return Some(into_http(response));
    }
    if raw.method() != hyper::Method::OPTIONS && ambiguous_credentials(raw.headers()) {
        return Some(into_http(
            vis_gateway_core::ApiError::new(400, "invalid-request", "Invalid credential headers")
                .closing()
                .response(),
        ));
    }
    None
}
struct Handled {
    response: Response,
    heal: bool,
    stopping: bool,
}
fn request_head(parts: &hyper::http::request::Parts, peer: Peer) -> Request {
    let mut request = Request::new(
        parts.method.as_str(),
        parts
            .uri
            .path_and_query()
            .map_or("/", |target| target.as_str()),
    );
    request.peer = peer;
    copy_headers(&parts.headers, &mut request);
    request
}

async fn handle_data(
    raw: HttpRequest<Incoming>,
    peer: Peer,
    gateway: &Gateway,
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    access: AccessContext,
) -> Handled {
    let (parts, body) = raw.into_parts();
    let request = request_head(&parts, peer);
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let (request, login, since, recheck, voice_access) = {
        let mut request = request;
        let voice_access = access.voice_access();
        let AccessContext {
            legacy,
            login,
            since,
            ..
        } = access;
        if !legacy {
            request = apply_login(request, &login).await;
        }
        // The login can end while the body arrives.
        let recheck = login
            .clone()
            .map(|(login, entrant)| Box::pin(login.matches_admission(entrant)) as LoginCheck);
        (request, login, since, recheck, voice_access)
    };
    #[cfg(not(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    )))]
    let recheck = None;
    let heal = parts.method == hyper::Method::GET
        && matches!(request.path.as_str(), "/healthz" | "/readyz")
        && request.headers.get(Header::SuppressRecovery) != Some("true");
    let stopping = parts.method == hyper::Method::POST && request.path == "/v1/admin/stop";
    let request = incoming_body(request, body, recheck);
    let response = gateway.handle(request);
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let response = identity::with_folders(voice::with_access(voice_access, response));
    let response = response.await;
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let response = match login {
        Some((login, entrant)) => vis_gateway_core::Response {
            body: login.guard(entrant, response.body, since),
            ..response
        },
        None => response,
    };
    Handled {
        response,
        heal,
        stopping,
    }
}

async fn answer(
    raw: HttpRequest<Incoming>,
    peer: Peer,
    gateway: Arc<Gateway>,
    registry: Option<Arc<Registry>>,
    requested: watch::Sender<bool>,
    voice: Arc<voice::Registry>,
    ingress: Option<&IdentityConnection>,
) -> Result<HttpResponse<WireBody>, hyper::Error> {
    #[cfg(all(
        feature = "identity-bootstrap",
        any(target_os = "macos", target_os = "linux")
    ))]
    let Admission { raw, login, since } = if let Some(http) = ingress {
        match admit(http, raw, peer).await {
            Ok(entry) => entry,
            Err(response) => return Ok(response),
        }
    } else {
        Admission {
            raw,
            login: None,
            since: Instant::now(),
        }
    };
    let legacy = ingress.is_none();
    if legacy && let Some(response) = legacy_response(&raw).await {
        return Ok(response);
    }
    let (raw, upgrade) = {
        let mut raw = raw;
        let upgrade = if gateway.services().voice_media.is_some() {
            match voice::Upgrade::prepare(&mut raw) {
                Ok(upgrade) => upgrade,
                Err(error) => return Ok(into_http(error.response())),
            }
        } else {
            None
        };
        (raw, upgrade)
    };
    let Handled {
        response,
        heal,
        stopping,
    } = handle_data(
        raw,
        peer,
        &gateway,
        #[cfg(all(
            feature = "identity-bootstrap",
            any(target_os = "macos", target_os = "linux")
        ))]
        AccessContext {
            legacy,
            media: upgrade.is_some(),
            login,
            since,
        },
    )
    .await;
    if stopping && response.status == 200 {
        tokio::spawn(async move {
            tokio::time::sleep(Duration::from_millis(25)).await;
            requested.send_replace(true);
        });
    }
    if heal
        && matches!(response.status, 200 | 503)
        && let Some(registry) = registry
    {
        let _ = registry.repair();
    }
    if response.status == 101
        && let Some(upgrade) = upgrade
    {
        let mut response = response;
        response.headers.insert(Header::Connection, "upgrade");
        response.headers.insert(Header::Upgrade, "websocket");
        response
            .headers
            .insert(Header::WebSocketAccept, upgrade.accept.clone());
        voice.attach(upgrade, gateway);
        return Ok(into_http(response));
    }
    Ok(into_http(response))
}

#[cfg(all(
    feature = "identity-bootstrap",
    any(target_os = "macos", target_os = "linux")
))]
fn identity_login_required() -> HttpResponse<WireBody> {
    let mut response =
        vis_gateway_core::ApiError::new(401, "unauthorized", "An identity login is required.")
            .closing()
            .response();
    response.headers.insert(Header::CacheControl, "no-store");
    into_http(response)
}

fn into_http(response: Response) -> HttpResponse<WireBody> {
    let mut out = HttpResponse::new(WireBody::from(response.body));
    *out.status_mut() = hyper::StatusCode::from_u16(response.status)
        .unwrap_or(hyper::StatusCode::INTERNAL_SERVER_ERROR);
    for (name, value) in response.headers {
        if name.text() == Header::Vary.name() {
            // Jetty sends each selector as a separate field.
            for field in value.split(',').map(str::trim) {
                if let Ok(value) = hyper::header::HeaderValue::try_from(field) {
                    out.headers_mut().append(hyper::header::VARY, value);
                }
            }
            continue;
        }
        // The value moves into the answer: no copy of static or owned text.
        let value = match value {
            Cow::Borrowed(value) => Bytes::from_static(value.as_bytes()),
            Cow::Owned(value) => Bytes::from(value),
        };
        if let (Ok(name), Ok(value)) = (
            hyper::header::HeaderName::try_from(name.text()),
            hyper::header::HeaderValue::from_maybe_shared(value),
        ) {
            out.headers_mut().insert(name, value);
        }
    }
    out
}

/// End an event stream when the gateway stops. It has no end of its own, so the
/// exit would wait for each open client.
fn end_with(
    mut response: HttpResponse<WireBody>,
    mut stop: watch::Receiver<bool>,
) -> HttpResponse<WireBody> {
    let is_events = response
        .headers()
        .get(hyper::header::CONTENT_TYPE)
        .is_some_and(|media| media == "text/event-stream");
    if is_events {
        response.body_mut().end = Some(Box::pin(async move {
            drop(stop.wait_for(|&stop| stop).await);
        }));
    }
    response
}

struct WireBody {
    body: Body,
    /// Ready when the body must end early.
    end: Option<Pin<Box<dyn Future<Output = ()> + Send>>>,
}

impl From<Body> for WireBody {
    fn from(body: Body) -> Self {
        Self { body, end: None }
    }
}

impl HttpBody for WireBody {
    type Data = Bytes;
    type Error = Infallible;

    fn poll_frame(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<Result<Frame<Bytes>, Infallible>>> {
        if let Some(end) = &mut self.end
            && end.as_mut().poll(cx).is_ready()
        {
            self.body = Body::Empty;
            self.end = None;
        }
        match &mut self.body {
            Body::Empty => Poll::Ready(None),
            Body::Bytes(bytes) => {
                let bytes = std::mem::take(bytes);
                self.body = Body::Empty;
                Poll::Ready(Some(Ok(Frame::data(bytes.into()))))
            }
            Body::Stream(stream) => stream
                .as_mut()
                .poll_next(cx)
                .map(|item| item.map(|chunk| Ok(Frame::data(chunk.into())))),
        }
    }

    fn is_end_stream(&self) -> bool {
        matches!(self.body, Body::Empty)
    }
    fn size_hint(&self) -> SizeHint {
        match &self.body {
            Body::Empty => SizeHint::with_exact(0),
            Body::Bytes(bytes) => SizeHint::with_exact(bytes.len() as u64),
            Body::Stream(_) => SizeHint::default(),
        }
    }
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod detached_tests {
    use super::*;

    #[test]
    fn shutdown_drops_a_detached_task_that_holds_a_value() {
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        runtime.block_on(async {
            let held = Arc::new(());
            let task = held.clone();
            spawn(Box::pin(async move {
                pending::<()>().await;
                drop(task);
            }));
            tokio::task::yield_now().await;
            assert_eq!(Arc::strong_count(&held), 2);
            tokio::time::timeout(Duration::from_secs(1), stop_detached())
                .await
                .expect("the detached task stops within 1 s");
            assert_eq!(Arc::strong_count(&held), 1);
            let late = held.clone();
            spawn(Box::pin(async move { drop(late) }));
            assert_eq!(
                Arc::strong_count(&held),
                1,
                "a stopped gateway starts no task"
            );
        });
    }
}
