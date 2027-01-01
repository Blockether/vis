//! LOCAL custody for the common gateway. Only the launcher touches borrowed slots.
use super::{PORTAL, Places, Portal, PortalGuard, Projects};
use crate::{
    Options,
    client_proof::{
        portal::{Bearer, Entrant, Reply, hex},
        site::{
            Site,
            seats::{EndWork, Taking},
        },
    },
    identity_files::{bootstrap::LocalOwner, protection::host::password::terminal},
};
use std::{
    io,
    path::{Path, PathBuf},
    sync::mpsc,
    thread,
};
use vis_crypto::{IdentityId, jws::Invalid};

use super::super::ingress::authority;

fn loopback(host: &str) -> Result<(), &'static str> {
    if host
        .parse::<std::net::IpAddr>()
        .is_ok_and(|ip| ip.is_loopback())
    {
        Ok(())
    } else {
        Err("Development identity requires a numeric loopback address without TLS.")
    }
}

#[cfg(test)]
#[test]
fn no_plaintext_login_off_host() {
    assert_eq!(authority("[::1]:80".parse().unwrap()), "[::1]");
    assert_eq!(authority("127.0.0.1:80".parse().unwrap()), "127.0.0.1");
    assert_eq!(
        authority("127.0.0.1:7890".parse().unwrap()),
        "127.0.0.1:7890"
    );
    for host in ["127.0.0.1", "::1"] {
        assert!(loopback(host).is_ok());
    }
    for host in ["", "localhost", "0.0.0.0", "::", "192.0.2.1"] {
        assert!(loopback(host).is_err());
    }
}

pub(crate) fn check_development(
    options: &Options,
    remote: Option<&vis_cli::Arguments>,
) -> Result<(), &'static str> {
    if !crate::DEVELOPMENT_IDENTITY
        || crate::release_tag().is_some()
        || options.managed
        || options.detached
        || options.owner.is_some()
        || options.pair
        || options
            .advertise
            .as_deref()
            .is_some_and(|origin| !explicit_https(remote, origin))
        || options.port == 0
    {
        return Err(
            "Development identity requires a foreground gateway on a stable loopback port.",
        );
    }
    loopback(&options.host)?;
    eprintln!(
        "VIS-FED development: workers share the operator account. Use trusted projects only."
    );
    Ok(())
}

fn explicit_https(remote: Option<&vis_cli::Arguments>, origin: &str) -> bool {
    remote.is_some_and(|args| args.repeated(vis_cli::Name::Advertise).eq([origin]))
        && crate::endpoint::HttpsOrigin::parse(origin).is_some()
}

#[test]
fn external_origin_is_explicit_and_remote_only() {
    let origin = "https://office.example";
    assert!(!explicit_https(None, origin));
    assert!(!explicit_https(
        Some(&vis_cli::Arguments::default()),
        origin
    ));
    let (_, command) =
        vis_cli::parse(["gateway", "start", "--advertise", origin].map(str::to_owned));
    let vis_cli::Command::Local(_, args) = command else {
        panic!("expected gateway start")
    };
    assert!(explicit_https(Some(&args), origin));
    assert!(!explicit_https(Some(&args), "https://other.example"));
}

type Owner<'a> = Site<LocalOwner<'a>>;
type Job = Box<dyn FnOnce(&mut Owner<'_>) + Send>;

// The process portal serializes calls. Only owned requests and replies cross
// the rendezvous. Store futures are awaited outside the portal as in REMOTE.
struct Lease {
    send: mpsc::SyncSender<Job>,
    root: PathBuf,
    verified: Verified,
    authority: String,
    pairing: bool,
}

impl Lease {
    fn ask<T: Send + 'static>(
        &self,
        f: impl FnOnce(&mut Owner<'_>) -> Result<T, Invalid> + Send + 'static,
    ) -> Result<T, Invalid> {
        let (reply, result) = mpsc::sync_channel(1);
        self.send
            .send(Box::new(move |site| {
                let _ = reply.send(f(site));
            }))
            .map_err(|_| Invalid)?;
        result.recv().map_err(|_| Invalid)?
    }
}

pub(super) fn call(
    site: &mut Owner<'_>,
    operation: &str,
    bearer: Option<Bearer>,
    body: &[u8],
) -> Result<Reply, Invalid> {
    // LOCAL enrollment requires explicit terminal approval. A browser cannot replace that offer.
    if matches!(
        operation,
        "device/offer" | "device/review" | "device/approve"
    ) {
        return Err(Invalid);
    }
    site.call(operation, bearer, body)
}

impl Portal for Lease {
    fn local_binding(&self) -> Option<(&Verified, &str)> {
        Some((&self.verified, &self.authority))
    }
    fn identity_root(&self) -> Option<&Path> {
        Some(&self.root)
    }
    fn pinned_gateway(&self, home: &Path) -> Result<IdentityId, Invalid> {
        let home = home.to_owned();
        self.ask(move |site| site.pinned_gateway(&home))
    }
    fn attach(&mut self, projects: Projects, places: Places) -> Result<(), Invalid> {
        let pair = self.pairing;
        let origin = self.authority.clone();
        self.ask(move |site| {
            site.attach(projects, places)?;
            if pair {
                let code = site.offer_browser()?;
                let link = zeroize::Zeroizing::new(format!(
                    "http://{origin}/#/identity?device={}",
                    hex(&code)
                ));
                terminal::show_pair_link(&link).map_err(|_| Invalid)?;
            }
            Ok(())
        })
    }
    fn finish_pair(&mut self) {
        if std::mem::take(&mut self.pairing)
            && self
                .ask(|site| {
                    site.confirm_browser(|target, number, deadline| {
                        terminal::approve_browser(target, number, deadline).map_err(|_| Invalid)
                    })?
                    .then_some(())
                    .ok_or(Invalid)
                })
                .is_err()
        {
            eprintln!("LOCAL browser approval failed.");
        }
    }
    fn call(
        &mut self,
        operation: &str,
        bearer: Option<Bearer>,
        body: &[u8],
    ) -> Result<Reply, Invalid> {
        let operation = operation.to_owned();
        let body = zeroize::Zeroizing::new(body.to_vec());
        self.ask(move |site| call(site, &operation, bearer, &body))
    }
    fn enter(&self, bearer: &Bearer) -> Result<Entrant, Invalid> {
        let bearer = bearer.clone();
        self.ask(move |site| site.enter(&bearer))
    }
    fn seat(&self, bearer: &Bearer) -> Result<Taking, Invalid> {
        let bearer = bearer.clone();
        self.ask(move |site| Portal::seat(site, &bearer))
    }
    fn reach(&mut self, addresses: Vec<String>) {
        let _ = self.ask(move |site| {
            site.reach(addresses);
            Ok(())
        });
    }
    fn on_removal(&mut self, end: EndWork) {
        let _ = self.ask(move |site| {
            site.on_removal(end);
            Ok(())
        });
    }
}

pub(crate) fn authority_for_listener() -> Option<String> {
    PORTAL
        .lock()
        .as_ref()?
        .local_binding()
        .map(|(_, origin)| origin.to_owned())
}

pub(crate) fn finished() {
    if let Some(portal) = PORTAL.lock().as_mut() {
        portal.finish_pair();
    }
}

#[derive(Clone)]
pub(crate) struct Verified {
    pub(crate) home: PathBuf,
    pub(crate) database: PathBuf,
    pub(crate) human: PathBuf,
    pub(crate) projects: Option<PathBuf>,
    pub(crate) binding: vis_store_sqlite::ownership::session::Binding,
    pub(crate) file: (u64, u64),
}
impl Verified {
    pub(crate) fn connection(&self) -> vis_store::Result<vis_store_sqlite::SqliteStore> {
        vis_store_sqlite::SqliteStore::open_bound(
            &self.database,
            &self.binding,
            self.file.0,
            self.file.1,
        )
        .map_err(Into::into)
    }
    pub(crate) fn open(self) -> vis_store::Result<Box<dyn vis_store::Store>> {
        let verify = || {
            let guard = PORTAL.lock();
            let portal = guard.as_ref().ok_or(vis_store::Error::Closed)?;
            if !portal
                .local_binding()
                .is_some_and(|(path, _)| path.database == self.database)
            {
                return Err(vis_store::Error::Closed);
            }
            portal
                .pinned_gateway(&self.home)
                .map_err(|_| vis_store::Error::Closed)
        };
        let id = verify()?;
        let store = self.connection()?;
        if let Some(base) = &self.projects {
            use crate::identity_files::{Custodian, LocalFiles, protection::host};
            let root = PORTAL
                .lock()
                .as_ref()
                .and_then(|p| p.identity_root())
                .ok_or(vis_store::Error::Closed)?
                .to_owned();
            let files = LocalFiles::open(&root, Custodian::Gateway)
                .map_err(|_| vis_store::Error::Closed)?;
            host::seed_personal(
                &files,
                id,
                base,
                &store,
                &[root, self.home.clone(), self.human.clone()],
            )
            .map_err(|_| vis_store::Error::Closed)?;
        }
        if verify()? != id {
            return Err(vis_store::Error::Closed);
        }
        Ok(Box::new(store))
    }
}

pub(crate) fn verified(options: &Options) -> io::Result<Option<Verified>> {
    let guard = PORTAL.lock();
    let Some((pin, _)) = guard.as_ref().and_then(|p| p.local_binding()) else {
        return Ok(None);
    };
    let database = &pin.database;
    if pin.home != options.home
        || database.as_os_str() != Path::new(&options.db).as_os_str()
        || database.parent() != Some(&options.home)
    {
        return Err(io::Error::other("Wrong LOCAL database"));
    }
    Ok(Some(pin.clone()))
}

pub(crate) fn run(
    site: Owner<'_>,
    device: Option<crate::local_agent::Device>,
    verified: Verified,
    options: Options,
    pairing: bool,
) -> Result<(), &'static str> {
    let address = std::net::SocketAddr::new(
        options.host.parse().map_err(|_| "Invalid LOCAL address")?,
        options.port,
    );
    if !crate::DEVELOPMENT_IDENTITY || !address.ip().is_loopback() || address.port() == 0 {
        return Err("Invalid LOCAL listener");
    }
    if pairing && crate::site::local_web_root().is_none() {
        return Err("Missing bundled LOCAL Web assets");
    }
    let runtime = crate::gateway_runtime().map_err(|_| "Cannot prepare LOCAL runtime")?;
    let _entered = runtime.enter();
    let root = site
        .identity_root()
        .ok_or("Missing LOCAL identity root")?
        .to_owned();
    scoped(site, root, verified, authority(address), pairing, |lease| {
        let _guard = PortalGuard;
        let _entered = runtime.enter();
        let native =
            device.and_then(
                |device| match crate::local_agent::Listener::bind(&lease.root) {
                    Ok(socket) => Some((socket, device)),
                    Err(_) => {
                        eprintln!("LOCAL CLI endpoint unavailable.");
                        None
                    }
                },
            );
        super::install(Box::new(lease));
        runtime
            .block_on(crate::server::serve_with_agent(options, native))
            .map_err(|_| "LOCAL gateway failed")
    })
}

fn scoped<T: Send>(
    mut site: Owner<'_>,
    root: PathBuf,
    verified: Verified,
    authority: String,
    pairing: bool,
    serve: impl FnOnce(Lease) -> T + Send,
) -> T {
    let (send, jobs) = mpsc::sync_channel::<Job>(0);
    let lease = Lease {
        send,
        root,
        verified,
        authority,
        pairing,
    };
    thread::scope(|scope| {
        let server = scope.spawn(move || serve(lease));
        // Dropping the portal must release project handles before the gateway joins its store worker.
        for job in jobs {
            job(&mut site);
        }
        drop(site);
        server
            .join()
            .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
    })
}
