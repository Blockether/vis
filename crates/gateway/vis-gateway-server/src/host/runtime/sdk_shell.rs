//! Keep a confined process registry for each named lease and session.

use super::Installed;
use std::{
    sync::{Arc, Weak},
    time::{Duration, Instant},
};
use tokio::sync::Notify;
use vis_contract::{env::Var, task::Task};
use vis_gateway_core::{
    ApiError, Gateway, Header, Request,
    services::{ApiFuture, ExtensionShell, ShellCall, ShellHost, ShellReply, WorkAnswer, WorkCall},
    tasks,
};
use vis_tools::native::{ShellContext, ShellWatcher, TaskChange};

/// How long a shell runs before a client hears about it. A client also shows it only then, so
/// a quick command costs no event.
pub(super) const SETTLE: Duration = Duration::from_secs(3);

/// What the processes of all sessions tell the gateway.
#[derive(Default)]
pub(super) struct News {
    ended: Arc<Notify>,
    tasks: Notify,
}

impl ShellWatcher for News {
    fn process_ended(&self) {
        self.ended.notify_waiters();
    }

    fn tasks_changed(&self) {
        self.tasks.notify_one();
    }
}

impl News {
    /// The registry of a gateway, and the news from it.
    pub(super) fn open(settle: Duration) -> (ShellContext, Arc<Self>) {
        let news = Arc::<Self>::default();
        (ShellContext::watched(news.clone(), settle), news)
    }

    /// Send the task changes of `shells` in their order. News or one timer wakes this.
    pub(super) async fn send_tasks(self: Arc<Self>, shells: ShellContext, gateway: Weak<Gateway>) {
        loop {
            let (changes, next) = shells.task_changes();
            for TaskChange { event, task } in changes {
                let Some(gateway) = gateway.upgrade() else {
                    return;
                };
                let session = task.session_id.clone();
                if let Err(error) = tasks::announce(&gateway, event, task).await {
                    glog!(session = session.as_str(); "Cannot publish the change of a shell: {error:?}");
                }
            }
            let news = self.tasks.notified();
            if let Some(at) = next {
                tokio::select! {
                    () = news => {},
                    () = tokio::time::sleep_until(at.into()) => {},
                }
            } else {
                news.await;
            }
        }
    }
}

fn denied(message: &'static str) -> ApiError {
    ApiError::new(403, "permission-denied", message).public(message)
}

/// A Shell write path that no grant of the extension covers. The error names it.
fn outside_grants(path: &std::path::Path) -> ApiError {
    let message = format!(
        "The extension has no read_write grant for {}. Declare it with the mode read_write.",
        path.display()
    );
    ApiError::new(403, "permission-denied", message.clone()).public(message)
}

fn unavailable() -> ApiError {
    ApiError::new(503, "shell-unavailable", "The Shell jail is unavailable.")
}

fn idle(call: ShellCall) -> Result<ShellReply, ApiError> {
    match call {
        ShellCall::List => Ok(ShellReply::List { shell: Vec::new() }),
        ShellCall::Start(_) => Err(unavailable()),
        ShellCall::Read { .. }
        | ShellCall::Output { .. }
        | ShellCall::Input { .. }
        | ShellCall::Stop { .. } => {
            let message = "No such Shell process for this caller.";
            Err(ApiError::new(404, "shell-not-found", message).public(message))
        }
    }
}

impl ShellHost for Installed {
    fn processes(&self) -> ApiFuture<'_, vis_gateway_core::services::ResourceReport> {
        let context = self.shell_context.clone();
        Box::pin(async move {
            Ok(self
                .resource_cache
                .read(move || context.resource_report())
                .await)
        })
    }

    fn sample_shells<'a>(&'a self, session: &'a str) -> vis_gateway_core::ports::BoxFuture<'a, ()> {
        Box::pin(self.shell_context.sample(session))
    }

    fn shell_update(&self, session: &str) -> vis_gateway_core::services::ShellUpdate {
        self.shell_context.update(session)
    }

    fn shell_sent(&self, session: &str, update: &vis_gateway_core::services::ShellUpdate) {
        self.shell_context.sent(session, update);
    }

    fn next_shell_end(&self) -> vis_gateway_core::ports::BoxFuture<'static, ()> {
        Box::pin(self.shell_news.ended.clone().notified_owned())
    }

    fn tasks(&self, session: &str) -> Vec<Task> {
        self.shell_context.tasks(session)
    }

    fn work<'a>(&'a self, session: String, call: WorkCall) -> ApiFuture<'a, WorkAnswer> {
        Box::pin(async move {
            if matches!(call, WorkCall::OwnerEnded | WorkCall::WaiterEnded(_)) {
                self.shell_context.stop(&session, call).await
            } else {
                let workers = self.shell_context.workers(&session);
                self.shells.work(&session, workers, call).await
            }
        })
    }

    fn shell<'a>(
        &'a self,
        request: &'a Request,
        session: String,
        call: ShellCall,
    ) -> ApiFuture<'a, ShellReply> {
        Box::pin(async move {
            let gateway = self
                .gateway
                .lock()
                .upgrade()
                .filter(|gateway| gateway.has_named_lease(request))
                .ok_or_else(|| denied("A live named SDK client lease is required"))?;
            native::dispatch(self, &gateway, request, session, call).await
        })
    }

    fn extension_shell<'a>(
        &'a self,
        session: String,
        caller: ExtensionShell,
        call: ShellCall,
    ) -> ApiFuture<'a, ShellReply> {
        Box::pin(async move {
            let gateway = self.gateway.lock().upgrade().ok_or_else(unavailable)?;
            native::extension(self, &gateway, session, caller, call).await
        })
    }
}

mod native {
    use super::*;
    use crate::host::{
        environment, files,
        runtime::{ShellEnv, ToolClock, UserEnv, jailed_scratch},
    };
    use crate::server::NativeRandom;
    use std::{
        collections::BTreeMap,
        path::{Path, PathBuf},
        sync::{PoisonError, RwLock},
    };
    use vis_codec::lock::Lock;
    use vis_config::{ConfigSources, SESSION_SOURCES};
    use vis_contract::task::SessionResource;
    use vis_gateway_core::services::ShellStart;
    use vis_gateway_core::store::{SettingOwner, Store as _};
    use vis_policy::{Access, Policy};
    #[cfg(unix)]
    use vis_tools::jail::Jail;
    use vis_tools::jail::files::{Authority, Identity};
    use vis_tools::native::{JailedShell, ShellActor, ToolPorts, WorkerShells};
    use vis_tools::{
        Random,
        native::{ProcessLog, open_process_log},
    };

    pub(crate) fn safe_name(raw: &str) -> String {
        let mut name: String = raw
            .chars()
            .take(100)
            .map(|c| {
                if c.is_ascii_alphanumeric() || matches!(c, '.' | '_' | '-') {
                    c
                } else {
                    '_'
                }
            })
            .collect();
        if name.is_empty() || matches!(name.as_str(), "." | "..") {
            name = "_".into();
        }
        if name != raw {
            use std::fmt::Write;
            let hash =
                ring::digest::digest(&ring::digest::SHA1_FOR_LEGACY_USE_ONLY, raw.as_bytes());
            name.push('-');
            for b in hash.as_ref().iter().take(4) {
                let _ = write!(name, "{b:02x}");
            }
        }
        name
    }

    pub(crate) fn log_files(home: PathBuf) -> Box<ProcessLog> {
        Box::new(move |caller, alias, started_at| {
            let date = crate::client::utc_date(started_at);
            let session = safe_name(&caller.session);
            // `turn-<t>-step-<s>-form-<b>-<seq>` names the block that started it.
            let alias = match caller
                .call
                .as_ref()
                .and_then(|call| call.0.rsplit_once('-'))
            {
                Some((place, _)) if place.starts_with("turn-") => {
                    safe_name(&format!("{place}-{alias}"))
                }
                _ => safe_name(alias),
            };
            let parent = [
                crate::log_retention::OUTPUT_DIR,
                date.as_str(),
                "shell",
                session.as_str(),
            ];
            let first = open_process_log(&home, &parent, &format!("{alias}.log"));
            if !first
                .as_ref()
                .is_err_and(|e| e.kind() == std::io::ErrorKind::AlreadyExists)
            {
                return first;
            }
            // A lease can reuse an alias, but cannot take the old generation's bytes.
            let suffix = NativeRandom
                .uuid()
                .ok_or_else(|| std::io::Error::other("Cannot generate a log id"))?;
            open_process_log(&home, &parent, &format!("{alias}-{suffix}.log"))
        })
    }

    const IDLE_MS: i64 = 600_000;
    const MAX_SHELLS: usize = 128;
    type Key = (String, String);
    #[derive(Default)]
    pub(crate) struct Shells(Lock<BTreeMap<Key, Arc<Entry>>>);

    struct Entry {
        actor: ShellActor,
        root: PathBuf,
        root_inode: Option<(u64, u64)>,
        authority: Arc<LivePolicy>,
        scratch: PathBuf,
        used: Lock<Instant>,
    }

    impl Entry {
        fn permits(&self, root: &Path, inode: Option<(u64, u64)>, policy: &Policy) -> bool {
            self.root == root
                && self.root_inode == inode
                && (inode.is_none()
                    || super::super::retained::same_policy(&self.authority.policy(), policy))
        }

        fn expired(&self, now: Instant, ttl: Duration) -> bool {
            now.saturating_duration_since(self.used.get()) >= ttl
        }

        async fn work(&self, call: WorkCall) -> Result<WorkAnswer, ApiError> {
            let answer = self.actor.work(call).await;
            if !matches!(&answer, Err(error) if error.status == 404) {
                self.used.set(Instant::now());
            }
            answer
        }
    }

    /// An actor that runs shells of one session.
    #[derive(Clone)]
    enum Shop {
        /// The shells of an SDK client or of an extension.
        Client(Arc<Entry>),
        /// The shells of the model.
        Worker(WorkerShells),
    }

    impl Shop {
        async fn work(&self, call: WorkCall) -> Result<WorkAnswer, ApiError> {
            match self {
                Self::Client(entry) => entry.work(call).await,
                Self::Worker(shells) => shells.work(call).await,
            }
        }

        /// The shells that run. This is no use of the actor, so an idle one still expires.
        async fn resources(&self) -> Result<Vec<SessionResource>, ApiError> {
            let call = WorkCall::Resources;
            let answer = match self {
                Self::Client(entry) => entry.actor.work(call).await,
                Self::Worker(shells) => shells.work(call).await,
            };
            answer.map(WorkAnswer::into_resources).or_else(|error| {
                // An actor that closes has no shells any more.
                (error.status == 503).then(Vec::new).ok_or(error)
            })
        }
    }

    async fn retention_loop(host: Weak<Installed>, period: Duration, ttl: Duration) {
        loop {
            tokio::time::sleep(period).await;
            let Some(host) = host.upgrade() else { break };
            host.shells.sweep_idle(Instant::now(), ttl).await;
        }
    }

    /// The session policy plus the paths that an extension declares for its own shell.
    struct Granted {
        inner: Source,
        read: Vec<PathBuf>,
        read_write: Vec<PathBuf>,
    }
    impl Authority for Granted {
        fn policy(&self) -> Arc<Policy> {
            let mut shared = self.inner.policy();
            if !self.read.is_empty() || !self.read_write.is_empty() {
                let policy = Arc::make_mut(&mut shared);
                policy.read_only.extend(self.read.iter().cloned());
                policy.read_write.extend(self.read_write.iter().cloned());
            }
            shared
        }
        fn held(&self, path: &Path, identity: Option<Identity>) -> bool {
            self.inner.held(path, identity)
        }
        fn gate(&self, access: Access, path: &Path) -> Result<(), String> {
            let granted = |roots: &[PathBuf]| roots.iter().any(|root| path.starts_with(root));
            if granted(&self.read_write) || access == Access::Read && granted(&self.read) {
                Ok(())
            } else {
                self.inner.gate(access, path)
            }
        }
    }

    type Source = Arc<dyn Authority + Send + Sync>;
    struct LivePolicy(RwLock<Source>);
    impl Authority for LivePolicy {
        fn policy(&self) -> Arc<Policy> {
            self.0
                .read()
                .unwrap_or_else(PoisonError::into_inner)
                .policy()
        }
        fn held(&self, path: &Path, identity: Option<Identity>) -> bool {
            self.0
                .read()
                .unwrap_or_else(PoisonError::into_inner)
                .held(path, identity)
        }
        fn gate(&self, access: Access, path: &Path) -> Result<(), String> {
            self.0
                .read()
                .unwrap_or_else(PoisonError::into_inner)
                .gate(access, path)
        }
    }

    impl Shells {
        pub(crate) fn start_retention(host: &Arc<Installed>) {
            let ttl = crate::host::retention_duration(Var::SdkShellIdleTtlMs, IDLE_MS);
            let period = crate::host::retention_duration(Var::SdkShellReaperIntervalMs, 60_000);
            if !ttl.is_zero() && !period.is_zero() {
                crate::server::spawn(Box::pin(retention_loop(Arc::downgrade(host), period, ttl)));
            }
        }

        fn get(&self, key: &Key) -> Option<Arc<Entry>> {
            let entry = self.0.lock().get(key)?.clone();
            entry.used.set(Instant::now());
            Some(entry)
        }

        /// Keep `entry`, unless another call opened the shell of `key` for the same
        /// root in the meantime: then both calls use that one.
        fn keep(&self, key: Key, entry: Arc<Entry>) -> Result<Arc<Entry>, ApiError> {
            let mut entries = self.0.lock();
            if let Some(saved) = entries.get(&key).filter(|saved| {
                saved.permits(&entry.root, entry.root_inode, &entry.authority.policy())
            }) {
                return Ok(saved.clone());
            }
            if entries.len() >= MAX_SHELLS && !entries.contains_key(&key) {
                return Err(unavailable());
            }
            entries.insert(key, entry.clone());
            Ok(entry)
        }

        async fn sweep_idle(&self, now: Instant, ttl: Duration) {
            let keys: Vec<_> = self.0.lock().keys().cloned().collect();
            for key in keys {
                self.expire(&key, now, ttl).await;
            }
        }

        async fn expire(&self, key: &Key, now: Instant, ttl: Duration) {
            let Some(entry) = self
                .0
                .lock()
                .get(key)
                .filter(|entry| Arc::strong_count(entry) == 1 && entry.expired(now, ttl))
                .cloned()
            else {
                return;
            };
            // A background process can outlive its SDK call. Keep its registry.
            if !matches!(
                tokio::time::timeout(Duration::from_secs(1), entry.actor.is_idle()).await,
                Ok(true)
            ) {
                return;
            }
            // A call or lease release can run while the actor answers.
            let mut entries = self.0.lock();
            if Arc::strong_count(&entry) == 2
                && entry.expired(now, ttl)
                && entries
                    .get(key)
                    .is_some_and(|saved| Arc::ptr_eq(saved, &entry))
            {
                entries.remove(key);
            }
        }

        /// Keep `entry` of the person `member`. The removal of a person ends the seat
        /// first and the shells after it, so a shell that opens later is closed here.
        fn keep_for(
            &self,
            key: &Key,
            entry: Arc<Entry>,
            member: Option<&str>,
        ) -> Result<Arc<Entry>, ApiError> {
            let entry = self.keep(key.clone(), entry)?;
            #[cfg(feature = "identity-bootstrap")]
            let is_open = member.is_none_or(|owner| {
                crate::host::runtime::member::belongs(&entry.root.to_string_lossy(), owner)
            });
            #[cfg(not(feature = "identity-bootstrap"))]
            let is_open = member.is_none();
            if !is_open {
                self.release(|opened| opened == key);
                return Err(denied("This session requires a confined Shell process."));
            }
            Ok(entry)
        }

        pub(crate) fn release(&self, keep_out: impl Fn(&Key) -> bool) {
            self.0.lock().retain(|key, _| !keep_out(key));
        }

        fn entries(&self, sid: &str) -> Vec<Arc<Entry>> {
            self.0
                .lock()
                .iter()
                .filter(|((_, session), _)| session == sid)
                .map(|(_, entry)| Arc::clone(entry))
                .collect()
        }

        pub(super) async fn work(
            &self,
            sid: &str,
            workers: Vec<WorkerShells>,
            call: WorkCall,
        ) -> Result<WorkAnswer, ApiError> {
            let clients = self.entries(sid).into_iter().map(Shop::Client);
            let shops: Vec<_> = clients
                .chain(workers.into_iter().map(Shop::Worker))
                .collect();
            match &call {
                WorkCall::Resources | WorkCall::ResourceLogs(_) | WorkCall::ResourceStop(_) => {
                    let mut by_alias = BTreeMap::<String, (SessionResource, Shop)>::new();
                    for shop in shops {
                        for row in shop.resources().await? {
                            let saved = by_alias.get(&row.id);
                            if saved.is_none_or(|(saved, _)| saved.created_at <= row.created_at) {
                                by_alias.insert(row.id.clone(), (row, shop.clone()));
                            }
                        }
                    }
                    match &call {
                        WorkCall::ResourceLogs(id) | WorkCall::ResourceStop(id) => {
                            match by_alias.remove(id) {
                                Some((_, shop)) => shop.work(call).await,
                                None => call.offline(),
                            }
                        }
                        _ => {
                            let rows = by_alias.into_values().map(|(row, _)| row);
                            Ok(WorkAnswer::resources(rows.collect()))
                        }
                    }
                }
                _ => {
                    for shop in shops {
                        match shop.work(call.clone()).await {
                            // Not its task, or it closes.
                            Err(error) if matches!(error.status, 404 | 503) => (),
                            answer => return answer,
                        }
                    }
                    call.offline()
                }
            }
        }
    }

    pub(super) fn confined(mut body: ShellStart) -> Result<ShellStart, ApiError> {
        if !body.allow_read_write.is_empty() {
            return Err(denied(
                "The SDK caller does not have permission for this operation.",
            ));
        }
        // The SDK defaults to false. This port always uses the session jail.
        body.is_jailed = true;
        Ok(body)
    }

    /// The longest wait of one read.
    const READ_WAIT: Duration = Duration::from_secs(10);
    /// The end of a process wakes its reader. This is for an end that nobody told.
    const LOOK: Duration = Duration::from_secs(1);

    /// Make a call on an actor, which serves one call at a time. A read waits here: a wait in
    /// the actor holds each other start, stop and read of the same caller.
    async fn ask(
        host: &dyn ShellHost,
        actor: &ShellActor,
        call: ShellCall,
    ) -> Result<ShellReply, ApiError> {
        let ShellCall::Read { id, wait_ms } = call else {
            return actor.shell(call).await;
        };
        let started = Instant::now();
        let wait = Duration::from_millis(wait_ms).min(READ_WAIT);
        loop {
            // Listen before the look, so that an end between them counts.
            let ended = host.next_shell_end();
            let left = wait.saturating_sub(started.elapsed());
            if left.is_zero() || !actor.runs(&id).await? {
                return actor.shell(ShellCall::Read { id, wait_ms: 0 }).await;
            }
            tokio::select! {
                () = ended => {},
                () = tokio::time::sleep(left.min(LOOK)) => {},
            }
        }
    }

    pub(super) async fn dispatch(
        host: &Installed,
        gateway: &Gateway,
        request: &Request,
        session: String,
        call: ShellCall,
    ) -> Result<ShellReply, ApiError> {
        let lease = || denied("A live named SDK client lease is required");
        let principal = request.headers.get(Header::ClientId).ok_or_else(lease)?;
        let key = (principal.to_owned(), session.clone());
        let ShellCall::Start(body) = call else {
            let saved = host.shells.get(&key);
            return if let Some(entry) = saved {
                ask(host, &entry.actor, call).await
            } else {
                idle(call)
            };
        };
        let call = ShellCall::Start(confined(body)?);
        if !gateway.has_named_lease(request) {
            return Err(lease());
        }
        let entry = open(host, gateway, key, session, None).await?;
        if !gateway.has_named_lease(request) {
            return Err(lease());
        }
        entry.actor.shell(call).await
    }

    /// Accept `allow_read_write` only for a jailed call and only under the session scratch,
    /// the worker scratch or a declared read-write grant.
    pub(super) fn extension_paths(roots: &[PathBuf], body: &ShellStart) -> Result<(), ApiError> {
        let refused = || denied("The SDK caller does not have permission for this operation.");
        if body.allow_read_write.is_empty() {
            return Ok(());
        }
        if !body.is_jailed {
            return Err(refused());
        }
        for path in &body.allow_read_write {
            let path = Some(PathBuf::from(path))
                .filter(|path| path.is_absolute())
                .ok_or_else(refused)?;
            let path = vis_tools::jail::files::real_or_missing(&path).map_err(|_| refused())?;
            if !roots.iter().any(|root| path.starts_with(root)) {
                return Err(outside_grants(&path));
            }
        }
        Ok(())
    }

    pub(super) async fn extension(
        host: &Installed,
        gateway: &Gateway,
        session: String,
        caller: ExtensionShell,
        call: ShellCall,
    ) -> Result<ShellReply, ApiError> {
        let key = (format!("extension:{}", caller.name), session.clone());

        let ShellCall::Start(mut body) = call else {
            let saved = host.shells.get(&key);
            return if let Some(entry) = saved {
                ask(host, &entry.actor, call).await
            } else {
                idle(call)
            };
        };
        if host.store.has_identity() {
            // A built-in keeps its own actor, but never adds paths to the session jail.
            let body = confined(body)?;
            let entry = open(
                host,
                gateway,
                key,
                session,
                Some((caller.name, Vec::new(), Vec::new())),
            )
            .await?;
            return entry.actor.shell(ShellCall::Start(body)).await;
        }
        let real = |rows: &[String]| -> Vec<PathBuf> {
            rows.iter()
                .filter_map(|row| vis_tools::jail::files::real_or_missing(Path::new(row)).ok())
                .collect()
        };
        let read = real(&caller.read);
        let mut read_write = real(&caller.read_write);
        let worker_scratch = real(std::slice::from_ref(&caller.scratch));
        let declared = read_write.clone();
        read_write.extend(worker_scratch.iter().cloned());
        let entry = open(
            host,
            gateway,
            key,
            session,
            Some((caller.name, read, read_write)),
        )
        .await?;
        let roots: Vec<PathBuf> = std::iter::once(entry.scratch.clone())
            .chain(worker_scratch)
            .chain(declared)
            .collect();
        extension_paths(&roots, &body)?;
        // The worker runs in an OS jail, so its shell does too.
        body.is_jailed = true;
        entry.actor.shell(ShellCall::Start(body)).await
    }

    #[cfg(test)]
    #[test]
    fn identity_extensions_keep_the_session_authority_without_extra_grants() {
        let live: Source = Arc::new(super::super::WorkerAuthority::new(Policy::default(), None));
        let caller = |read, write| Some(("language".into(), read, write));
        let (name, source) = shell_source(live.clone(), caller(vec![], vec![]), true).unwrap();
        assert_eq!(name.as_deref(), Some("language"));
        assert!(Arc::ptr_eq(&source, &live));
        let extra = vec![std::env::temp_dir()];
        assert!(shell_source(live.clone(), caller(extra.clone(), vec![]), true).is_err());
        assert!(shell_source(live, caller(vec![], extra), true).is_err());
    }

    fn shell_source(
        live: Source,
        extra: Option<(String, Vec<PathBuf>, Vec<PathBuf>)>,
        identity: bool,
    ) -> Result<(Option<String>, Source), ApiError> {
        let Some((name, read, read_write)) = extra else {
            return Ok((None, live));
        };
        if identity && (!read.is_empty() || !read_write.is_empty()) {
            return Err(denied("This session requires a confined Shell process."));
        }
        if read.is_empty() && read_write.is_empty() {
            return Ok((Some(name), live));
        }
        Ok((
            Some(name),
            Arc::new(Granted {
                inner: live,
                read,
                read_write,
            }),
        ))
    }

    async fn open(
        host: &Installed,
        gateway: &Gateway,
        key: Key,
        session: String,
        extra: Option<(String, Vec<PathBuf>, Vec<PathBuf>)>,
    ) -> Result<Arc<Entry>, ApiError> {
        let confinement = || denied("This session requires a confined Shell process.");
        let identity = host.store.has_identity();
        let mut grant = files::grant(&host.store, &host.configuration, session.clone())
            .await
            .map_err(|error| match error.status {
                403 => confinement(),
                404 => error.public("No such session."),
                _ => error,
            })?;
        let root_dir = grant.scope.root.clone();
        let current = gateway
            .services()
            .store
            .session_get(session.clone())
            .await?;
        let is_member = current.as_ref().is_some_and(|facts| facts.is_member());
        let member = current
            .as_ref()
            .filter(|facts| facts.is_member())
            .and_then(|facts| facts.session.owner_id.clone());
        let (extension, source) = shell_source(grant.live, extra, identity)?;
        if !current
            .and_then(|facts| facts.root)
            .is_some_and(|root| Path::new(&root) == root_dir)
        {
            return Err(confinement());
        }
        let root_inode = identity
            .then(|| super::super::retained::inode(&root_dir))
            .transpose()
            .map_err(|_| confinement())?;
        let existing = host.shells.get(&key);
        let entry = if let Some(entry) =
            existing.filter(|entry| entry.permits(&root_dir, root_inode, &source.policy()))
        {
            *entry
                .authority
                .0
                .write()
                .unwrap_or_else(PoisonError::into_inner) = source;
            entry
        } else {
            let resources = host.resources.as_deref().ok_or_else(unavailable)?;
            // The policy can turn the jail on later, so keep this folder out of /tmp.
            let (namespace, scratch) = jailed_scratch().map_err(|_| unavailable())?;
            #[cfg(unix)]
            let jail = Jail::load(resources, &scratch).map_err(|_| unavailable())?;
            grant.scope.namespace = namespace;
            grant.scope.scratch = Some(scratch.clone());
            let scope = grant.scope;
            let authority = Arc::new(LivePolicy(RwLock::new(source)));
            let proxy =
                crate::host::runtime::egress::session_proxy(authority.clone(), host.home.clone())
                    .await
                    .map_err(|_| unavailable())?;
            let variables = if identity || is_member {
                None
            } else {
                let root = Some(root_dir.to_string_lossy().into_owned());
                Some(variables(host, &session, root).await?)
            };
            let (environment, egress) = (
                ShellEnv::of(&scope, identity || is_member)
                    .with_variables(variables.clone())
                    .with_proxy(proxy.clone()),
                crate::host::runtime::egress::egress(proxy.as_deref()),
            );
            #[cfg(unix)]
            let shell = Box::new(vis_tools::native::PolicyShell {
                jailed: JailedShell {
                    jail,
                    scope: scope.clone(),
                    authority: authority.clone(),
                    temp: scratch.clone(),
                    environment: Box::new(environment),
                    egress,
                    descriptors: None,
                },
                host: vis_tools::native::HostShell {
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(UserEnv { variables }),
                    descriptors: None,
                },
            });
            #[cfg(windows)]
            let shell = Box::new(vis_tools::native::PolicyShell {
                jailed: JailedShell {
                    resources: resources.to_owned(),
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(environment),
                    prepare_shell: super::super::interpreter::prepare_shell,
                    descriptors: None,
                    egress,
                },
                host: vis_tools::native::HostShell {
                    scope: scope.clone(),
                    authority: authority.clone(),
                    environment: Box::new(UserEnv { variables }),
                },
            });
            let actor = ShellActor::start(
                scope,
                ToolPorts {
                    authority: authority.clone(),
                    random: Box::new(NativeRandom),
                    clock: Box::new(ToolClock(Instant::now())),
                    shell: Some((shell, scratch.clone())),
                    bridge: Some(vis_tools::native::bridge::directory(&host.home)),
                    shell_logs: Some(log_files(host.home.clone())),
                    task_number: Some(host.store.shell_task_number()),
                    shell_context: Some(host.shell_context.clone()),
                    extension,
                    attachments: None,
                    skills: None,
                },
            )
            .map_err(|_| unavailable())?;
            let entry = Arc::new(Entry {
                actor,
                root: root_dir,
                root_inode,
                authority,
                scratch: scratch.clone(),
                used: Lock::new(Instant::now()),
            });
            host.shells.keep_for(&key, entry, member.as_deref())?
        };
        Ok(entry)
    }

    /// The variables that the configuration of `session` gives to its processes.
    async fn variables(
        host: &Installed,
        session: &str,
        root: Option<String>,
    ) -> Result<environment::Reader, ApiError> {
        let owner = SettingOwner::Session(session.to_owned());
        let settings = host.store.settings_read(owner).await?;
        let sources = ConfigSources::from_saved(settings.get(SESSION_SOURCES));
        let origin = environment::Origin::new(&host.configuration, root, sources);
        Ok(environment::Reader::new(origin))
    }

    #[cfg(all(test, unix))]
    fn test_entry(root: &Path, now: Instant) -> Arc<Entry> {
        use super::super::{Scope, WorkerAuthority};
        let root = root.to_owned();
        // Each actor deletes its own scratch on exit, never the shared project.
        let (namespace, scratch) = jailed_scratch().unwrap();
        let authority = Arc::new(LivePolicy(RwLock::new(Arc::new(WorkerAuthority::new(
            Policy::default(),
            None,
        )))));
        let scope = Scope {
            session: "session".into(),
            namespace,
            root: root.clone(),
            scratch: Some(scratch.clone()),
            home: root.clone(),
        };
        let actor = ShellActor::start(
            scope.clone(),
            ToolPorts {
                authority: authority.clone(),
                random: Box::new(NativeRandom),
                clock: Box::new(ToolClock(now)),
                shell: Some((
                    Box::new(vis_tools::native::HostShell {
                        scope,
                        authority: authority.clone(),
                        environment: Box::new(UserEnv { variables: None }),
                        #[cfg(any(target_os = "macos", target_os = "linux"))]
                        descriptors: None,
                    }),
                    scratch.clone(),
                )),
                bridge: None,
                shell_logs: None,
                shell_context: None,
                task_number: None,
                extension: Some("tools".into()),
                attachments: None,
                skills: None,
            },
        )
        .unwrap();
        Arc::new(Entry {
            actor,
            root: root.clone(),
            root_inode: Some(super::super::retained::inode(&root).unwrap()),
            scratch,
            authority,
            used: Lock::new(now),
        })
    }

    #[cfg(all(test, unix))]
    #[tokio::test]
    async fn sdk_replaces_actor_when_project_directory_is_replaced() {
        let parent = jailed_scratch().unwrap().1;
        let root = parent.join("work");
        std::fs::create_dir(&root).unwrap();
        let shells = Shells::default();
        let key = ("client".to_owned(), "session".to_owned());
        let open = || {
            shells
                .keep(key.clone(), test_entry(&root, Instant::now()))
                .ok()
                .unwrap()
        };
        let first = open();
        std::fs::rename(&root, parent.join("old")).unwrap();
        std::fs::create_dir(&root).unwrap();
        let second = open();
        std::fs::remove_dir_all(parent).unwrap();
        assert!(!Arc::ptr_eq(&first, &second));
    }

    #[cfg(all(test, unix))]
    #[tokio::test]
    async fn two_calls_that_open_one_shell_use_the_same_one() {
        let roots: Vec<_> = (0..2)
            .map(|_| jailed_scratch().unwrap().1.canonicalize().unwrap())
            .collect();
        let (first, other) = (roots[0].as_path(), roots[1].as_path());
        let shells = Shells::default();
        let key = |name: &str| (name.to_owned(), "session".to_owned());
        let now = Instant::now();
        let saved = shells
            .keep(key("one"), test_entry(first, now))
            .ok()
            .unwrap();
        // The second call built its own shell while the first call was still opening.
        let again = shells
            .keep(key("one"), test_entry(first, now))
            .ok()
            .unwrap();
        assert!(Arc::ptr_eq(&saved, &again));
        let moved = shells
            .keep(key("one"), test_entry(other, now))
            .ok()
            .unwrap();
        assert!(!Arc::ptr_eq(&saved, &moved), "a new root needs a new shell");
        for index in 1..MAX_SHELLS {
            shells
                .0
                .lock()
                .insert(key(&index.to_string()), moved.clone());
        }
        assert!(shells.keep(key("more"), saved.clone()).is_err());
        assert!(shells.keep(key("one"), saved).is_ok());
        shells.release(|_| true);
        for root in &roots {
            let _ = std::fs::remove_dir_all(root);
        }
    }

    #[cfg(all(test, unix, feature = "identity-bootstrap"))]
    #[tokio::test]
    async fn a_shell_that_opens_after_the_removal_of_the_person_is_closed() {
        use crate::host::runtime::member;
        let base = jailed_scratch().unwrap().1.canonicalize().unwrap();
        let area = base.join("personal");
        let files = area.join("bob").join("files");
        std::fs::create_dir_all(&files).unwrap();
        member::reserve(&area).unwrap();
        let owner = format!("row-{}", base.display());
        member::bind(&files, &owner).unwrap();
        let shells = Shells::default();
        let key = |name: &str| (name.to_owned(), "session".to_owned());
        let open = |name: &str, member: Option<&str>| {
            shells
                .keep_for(&key(name), test_entry(&files, Instant::now()), member)
                .is_ok()
        };
        assert!(open("before", Some(&owner)));
        member::end(&owner);
        shells.release(|_| true);
        assert!(!open("late", Some(&owner)));
        assert!(shells.entries("session").is_empty());
        // The owner of the gateway has no seat that can end.
        assert!(open("owner", None));
        shells.release(|_| true);
        let _ = std::fs::remove_dir_all(&base);
    }

    #[cfg(all(test, unix))]
    fn process(reply: Result<ShellReply, ApiError>) -> vis_gateway_core::services::ShellProcess {
        match reply {
            Ok(ShellReply::Process(process)) => *process,
            other => panic!("{other:?}"),
        }
    }

    // `py.check` took 5.3 s and not 35 ms while `py.run_tests` ran in the same session.
    #[cfg(all(test, unix))]
    #[tokio::test]
    async fn a_waiting_read_does_not_hold_another_call() {
        struct Silent;
        impl ShellHost for Silent {}
        let (_, root) = jailed_scratch().unwrap();
        let root = root.canonicalize().unwrap();
        let entry = test_entry(&root, Instant::now());
        let start = |id: &str, command: &str| {
            ask(
                &Silent,
                &entry.actor,
                ShellCall::Start(ShellStart {
                    id: Some(id.into()),
                    ..ShellStart::new(command)
                }),
            )
        };
        let slow = start("slow", "while [ ! -f go ]; do sleep 0.05; done").await;
        let id = process(slow).result.id;
        let read = |wait_ms| {
            let id = id.clone();
            ask(&Silent, &entry.actor, ShellCall::Read { id, wait_ms })
        };
        let go = root.join("go");
        let (end, ()) = tokio::join!(read(8_000), async {
            // The read waits already.
            tokio::time::sleep(Duration::from_millis(100)).await;
            assert_eq!(process(start("quick", "true").await).name, "quick");
            assert_eq!(
                process(read(0).await).result.status,
                vis_contract::shell::ShellStatus::Running
            );
            std::fs::write(&go, b"").unwrap();
        });
        // The read ended with the process, so the other calls did not wait for it.
        assert_eq!(process(end).result.exit, Some(0));
        drop(entry);
        std::fs::remove_dir_all(root).unwrap();
    }

    #[cfg(all(test, unix))]
    #[tokio::test]
    async fn sweep_releases_only_unused_actors_without_live_processes() {
        let (_, root) = jailed_scratch().unwrap();
        let root = root.canonicalize().unwrap();
        let now = Instant::now();
        let entry = test_entry(&root, now);
        let live = entry
            .actor
            .shell(ShellCall::Start(ShellStart {
                id: Some("live".into()),
                ..ShellStart::new("while [ ! -f go ]; do sleep 0.05; done")
            }))
            .await;
        let live = process(live).result;
        assert_eq!(live.status, vis_contract::shell::ShellStatus::Running);
        let key = ("extension:tools".into(), "session".into());
        let shells = Shells::default();
        shells.0.lock().insert(key.clone(), entry.clone());
        let call = WorkCall::Task {
            id: live.id.clone(),
            include_record: false,
        };
        let answer = shells.work("session", Vec::new(), call).await.unwrap();
        let WorkAnswer::Task(status) = answer else {
            panic!("{answer:?}")
        };
        assert_eq!(status.task.origin.extension.as_deref(), Some("tools"));
        let ttl = Duration::from_millis(IDLE_MS.unsigned_abs());
        let future = entry.used.get().checked_add(ttl).unwrap();
        shells.sweep_idle(future, ttl).await;
        assert!(shells.0.lock().contains_key(&key));
        drop(entry);
        shells.sweep_idle(now, ttl).await;
        assert!(shells.0.lock().contains_key(&key));
        shells.sweep_idle(future, ttl).await;
        assert!(shells.0.lock().contains_key(&key));
        let entry = shells.0.lock().get(&key).cloned().unwrap();
        std::fs::write(root.join("go"), b"").unwrap();
        let end = entry
            .actor
            .shell(ShellCall::Read {
                id: live.id,
                wait_ms: 5000,
            })
            .await;
        assert_eq!(process(end).result.exit, Some(0));
        // A silent command leaves no log.
        let is_log = |path: &Path| path.extension().is_some_and(|ext| ext == "log");
        let scratch = entry.scratch.clone();
        let mut files = std::fs::read_dir(&scratch).unwrap().flatten();
        assert!(!files.any(|entry| is_log(&entry.path())));
        drop(entry);
        shells.sweep_idle(future, ttl).await;
        assert!(!shells.0.lock().contains_key(&key));
        tokio::time::timeout(Duration::from_secs(5), async {
            while scratch.exists() {
                tokio::time::sleep(Duration::from_millis(10)).await;
            }
        })
        .await
        .unwrap();
        std::fs::remove_dir_all(root).unwrap();
    }
}

pub(crate) use native::{Shells, log_files};

#[cfg(all(test, unix))]
pub(super) mod task_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};
    use std::{fs, path::PathBuf};
    use vis_gateway_core::ports::Random;
    use vis_gateway_core::services::ShellStart;

    #[test]
    fn sdk_shell_uses_the_session_home_for_missing_xdg_dirs() {
        use vis_tools::native::Environment;
        let home = std::env::temp_dir().join("vis-sdk-home");
        let caller = vis_tools::Caller {
            session: "session".into(),
            namespace: vis_contract::worker::Namespace("sdk".into()),
            call: None,
        };
        let env = super::super::ShellEnv::new(home.clone(), false)
            .base(&caller, &home)
            .unwrap();
        for (key, subdir) in [
            ("XDG_CONFIG_HOME", ".config"),
            ("XDG_CACHE_HOME", ".cache"),
            ("XDG_STATE_HOME", ".local/state"),
            ("XDG_DATA_HOME", ".local/share"),
        ] {
            let expected = std::env::var_os(key)
                .map(PathBuf::from)
                .filter(|p| p.is_absolute())
                .unwrap_or_else(|| home.join(subdir));
            assert_eq!(env.get(key).map(PathBuf::from), Some(expected));
        }
    }
    /// A start request as an SDK client sends it.
    fn start(body: Value) -> ShellStart {
        serde_json::from_value(body).unwrap()
    }

    #[test]
    fn an_extension_can_ask_for_write_paths_only_under_its_roots() {
        let base = std::env::temp_dir().canonicalize().unwrap().join(format!(
            "vis-ext-shell-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        let [session, worker, grant, other] =
            ["session", "worker", "grant", "other"].map(|name| base.join(name));
        for dir in [&session, &worker, &grant, &other] {
            fs::create_dir_all(dir).unwrap();
        }
        let roots = [session.clone(), worker.clone(), grant.clone()];
        let ask = |jailed: bool, paths: &[&PathBuf]| {
            native::extension_paths(
                &roots,
                &start(json!({"command":"true","is_jailed":jailed,"allow_read_write":paths})),
            )
        };
        let inside = [&session.join("a"), &worker, &grant.join("new/b")];
        let accepted = ask(true, &inside);
        let outside = ask(true, &[&other]);
        let escape = ask(true, &[&worker.join("../other")]);
        let trusted = ask(false, &[&worker]);
        let _ = fs::remove_dir_all(&base);
        assert!(accepted.is_ok(), "{accepted:?}");
        for refused in [outside, escape, trusted] {
            let error = refused.unwrap_err();
            assert_eq!(error.status, 403);
            assert_eq!(error.envelope()["error"]["type"], "permission-denied");
        }
        assert!(native::extension_paths(&roots, &ShellStart::new("true")).is_ok());
    }

    #[test]
    fn sdk_shell_defaults_to_the_confined_launcher() {
        for input in [
            json!({"command":"true","is_jailed":false}),
            json!({"command":"true"}),
        ] {
            assert!(native::confined(start(input)).unwrap().is_jailed);
        }
    }

    #[test]
    fn sdk_shell_uses_the_public_permission_refusal_for_ungranted_roots() {
        let error = native::confined(start(json!({
            "command":"true", "is_jailed":true, "allow_read_write":["/outside"]
        })))
        .unwrap_err();
        assert_eq!(error.status, 403);
        assert_eq!(
            error.envelope(),
            json!({"error":{
                "type":"permission-denied", "is_public":true,
                "message":"The SDK caller does not have permission for this operation."
            }})
        );
    }
}
