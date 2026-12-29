//! Start an approved program in its own jail, with only its reviewed permissions.

use super::{Approved, Dirs, Io, Program};
use crate::host::extensions::{Gate, Proxy, Verdict, gateway_ports};
use std::{collections::BTreeMap, fs, io, process::Command, sync::Arc};
use vis_policy::{Egress, Network as Rules, Profile};
use vis_tools::jail::{Jail, Launcher};
use vis_tools::worker::host::{LaunchPurpose, LaunchStdio, WorkerProcess};

/// The network of one call: none, open, or a proxy that dials only the listed hosts.
pub(in super::super) struct Network {
    proxy: Option<Proxy>,
    egress: Egress,
}

struct Hosts {
    rules: Rules,
    reserved: Vec<u16>,
}

impl Gate for Hosts {
    fn refuse<'a>(
        &'a self,
        host: &'a str,
        port: u16,
        method: Option<&'a str>,
        path: Option<&'a str>,
    ) -> Verdict<'a> {
        Box::pin(async move {
            self.rules
                .decide(host, method, path, Some(port))
                .err()
                .map(|refusal| {
                    format!(
                        "{refusal}: {host}:{port}. The program's reviewed network does not list it."
                    )
                })
        })
    }

    fn floor(&self) -> (Rules, Vec<u16>) {
        (self.rules.clone(), self.reserved.clone())
    }
}

impl Network {
    pub(in super::super) async fn start(approved: &Approved, pin: &Program) -> io::Result<Self> {
        let egress = match pin.hosts() {
            _ if !pin.jail => Egress::Off,
            None => Egress::Open,
            Some([]) => Egress::Off,
            Some(hosts) => {
                if pin.background {
                    return Err(io::Error::other(
                        "Background programs cannot use a host list",
                    ));
                }
                check_host_filter()?;
                let gate = Hosts {
                    rules: Rules {
                        allowed_domains: hosts.to_vec(),
                        ..Rules::default()
                    },
                    reserved: approved
                        .vis_home
                        .as_deref()
                        .map(gateway_ports)
                        .unwrap_or_else(|| vec![7890]),
                };
                let proxy = Proxy::session(Arc::new(gate)).await?;
                let egress = Egress::Proxy {
                    port: proxy.port,
                    loopback: false,
                    loopback_deny: Vec::new(),
                };
                return Ok(Self {
                    proxy: Some(proxy),
                    egress,
                });
            }
        };
        Ok(Self {
            proxy: None,
            egress,
        })
    }

    /// The proxy variables for the program, when it has a host list.
    pub(in super::super) fn environment(&self) -> BTreeMap<String, String> {
        self.proxy
            .as_ref()
            .map(Proxy::environment)
            .unwrap_or_default()
    }
}

/// Refuse a host list where the jail cannot route the program through the proxy.
#[cfg_attr(
    not(target_os = "linux"),
    expect(
        clippy::unnecessary_wraps,
        reason = "Linux can refuse; the signature is shared by every platform"
    )
)]
fn check_host_filter() -> io::Result<()> {
    #[cfg(target_os = "linux")]
    if !vis_tools::jail::userns::proxy_available() {
        return Err(io::Error::other(
            "This Linux jail cannot limit a program to a host list: it has no user namespaces. Declare \"network\": [\"*\"] for the program, or enable user namespaces.",
        ));
    }
    Ok(())
}

/// The jail profile of one program, built only from its reviewed permissions.
pub(in super::super) fn profile(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    egress: Egress,
) -> io::Result<Profile> {
    let vis_home = approved
        .vis_home
        .clone()
        .unwrap_or_else(|| approved.user_home.join(".vis"));
    let files = super::super::super::super::grants::policy(
        &pin.files,
        approved.session_root.as_deref(),
        Some(&approved.state),
        &approved.user_home,
        &vis_home,
    )?;
    let mut read_only = files.read_only;
    let user = fs::canonicalize(&approved.user_home).unwrap_or_else(|_| approved.user_home.clone());
    // The package directory of the program, unless that would expose the user home.
    match pin.path.parent() {
        Some(parent) if !user.starts_with(parent) => read_only.push(parent.to_owned()),
        _ => read_only.push(pin.path.clone()),
    }
    let mut read_write = vec![dirs.home.clone(), dirs.tmp.clone()];
    read_write.extend(files.read_write);
    Ok(Profile {
        read_write,
        read_only,
        unix_socket_dirs: vec![dirs.home.clone(), dirs.tmp.clone()],
        egress,
        program: true,
        display: pin.display,
        ..Profile::default()
    })
}

fn launcher(approved: &Approved, pin: &Program, dirs: &Dirs) -> io::Result<Launcher> {
    let mut launchers = approved
        .live
        .launchers
        .lock()
        .map_err(|_| io::Error::other("The program launchers are unavailable."))?;
    if let Some(launcher) = launchers.get(&pin.name) {
        return Ok(launcher.clone());
    }
    // The jail library is staged in the host-only directory: the program cannot change it.
    let jail =
        Jail::load(&crate::host::runtime::gateway_resources()?, &dirs.io).map_err(|error| {
            io::Error::other(format!(
                "The process jail for host program {:?} is unavailable: {error}",
                pin.name
            ))
        })?;
    let launcher = Launcher::new(
        jail,
        |_: &LaunchPurpose| -> io::Result<Profile> {
            Err(io::Error::other(
                "A host program starts only with its reviewed profile.",
            ))
        },
        dirs.home.clone(),
        dirs.tmp.clone(),
    );
    launchers.insert(pin.name.clone(), launcher.clone());
    Ok(launcher)
}

pub(in super::super) fn spawn(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    command: Command,
    io: &Io,
    network: &Network,
) -> io::Result<Box<dyn WorkerProcess>> {
    let profile = profile(approved, pin, dirs, network.egress.clone())?;
    launcher(approved, pin, dirs)?.spawn_command(
        command,
        &profile,
        LaunchStdio {
            stdout: Some(io.output(1)?),
            stderr: Some(io.output(2)?.into()),
        },
        Some(io.input()?),
    )
}

#[cfg(target_os = "linux")]
pub(super) fn background(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    command: Command,
    io: &Io,
    network: &Network,
) -> io::Result<(Box<dyn WorkerProcess>, fs::File, [fs::File; 2])> {
    let profile = profile(approved, pin, dirs, network.egress.clone())?;
    launcher(approved, pin, dirs)?.spawn_background(command, &profile, io.input()?)
}
