//! Exercise the CLI gateway client against a real, re-opened Site without a listener.
use super::*;
use crate::client_proof::{
    enrollment::Surface,
    native::{Launcher, agent::Agent},
};
use vis_crypto::jws::Invalid;
use vis_identity_client::{NativeClient, Pinned};

use super::super::cli::Channel;

pub(super) fn enroll(host: &Host, device: &Client) -> crate::client_proof::enrollment::Target {
    host.unlocked(|devices| {
        let document = devices
            .begin_on(device.genesis.clone(), [1; 32], Surface::Native)?
            .to_vec();
        devices.test_finish(&device.proof(&document), |review| {
            assert_eq!(review.target.surface, Surface::Native);
            Ok(sha256_hex(&document))
        })
    })
    .unwrap()
}

#[test]
fn one_unlock_serves_multiple_commands_but_not_a_revoked_device() {
    let host = Host::new();
    host.initialize();
    let prompts = std::cell::Cell::new(0);
    let read = |input| {
        assert!(matches!(input, Input::Unlock));
        prompts.set(prompts.get() + 1);
        Ok(Zeroizing::new(PASSWORD.to_vec()))
    };
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    launcher
        .with_runtime(&host.database, |runtime| {
            let target = runtime.device.as_ref().unwrap().target;
            let first = runtime.status()?;
            assert_eq!(first.code, 0);
            assert_eq!(runtime.status()?, first);
            assert_eq!(prompts.get(), 1);
            runtime
                .site
                .state()
                .unwrap()
                .authority
                .revoke(target)
                .unwrap();
            assert!(runtime.status().is_err());
            Ok(())
        })
        .unwrap();
    assert_eq!(prompts.get(), 1);
    launcher
        .with_runtime(&host.database, |runtime| {
            assert!(runtime.device.is_none());
            assert!(runtime.site.claimed());
            assert!(runtime.status().is_err());
            Ok(())
        })
        .unwrap();
    assert_eq!(prompts.get(), 2);
}

#[test]
fn fresh_cli_is_independent_and_never_reenrolled_on_reopen() {
    let host = Host::new();
    let active = host.initialize().installation;
    let [id] = host
        .unlocked(|d| d.owner_devices())
        .unwrap()
        .try_into()
        .unwrap();
    assert_ne!(id, active.gateway);
    assert_ne!(Some(id), active.owner);
    let read = |input| {
        assert!(matches!(input, Input::Unlock));
        Ok(Zeroizing::new(PASSWORD.to_vec()))
    };
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    let run = || launcher.cli_status(&host.database);
    let expected = run().unwrap();
    assert_eq!(expected.code, 0);
    assert!(
        expected
            .stdout
            .contains(&crate::client_proof::portal::hex(id.as_bytes()))
    );
    let file = host.root.join("local.cli");
    let saved = fs::read(&file).unwrap();
    fs::remove_file(&file).unwrap();
    assert!(run().is_err());
    assert!(!file.exists());
    assert_eq!(
        launcher.reopen_store(&host.database).unwrap().installation,
        active
    );
    let mut broken = saved.clone();
    *broken.last_mut().unwrap() ^= 1;
    File::options()
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(&file)
        .unwrap()
        .write_all(&broken)
        .unwrap();
    assert!(run().is_err());
    assert_eq!(fs::read(&file).unwrap(), broken);
    fs::write(&file, &saved).unwrap();
    assert_eq!(run().unwrap(), expected);
    host.unlocked(|devices| devices.test_revoke(id, |review| Ok(review.confirmation.clone())))
        .unwrap();
    assert!(run().is_err());
    assert!(host.unlocked(|d| d.owner_devices()).unwrap().is_empty());
    assert_eq!(fs::read(&file).unwrap(), saved);
}

#[test]
fn active_cli_session_respects_expiry_and_revocation() {
    use crate::client_proof::{enrollment::Target, site::Site};
    use crate::identity_files::bootstrap::LocalOwner;
    use std::cell::Cell;
    use vis_contract::identity::{LOGIN_FINISH_PATH, LoginFinish, LoginResult};

    #[derive(Clone, Copy)]
    enum Event {
        Access,
        Refresh,
        Revoke,
    }
    struct Fixture<'a, 'slot> {
        site: &'a mut Site<LocalOwner<'slot>>,
        target: Target,
        event: &'a Cell<Option<Event>>,
    }
    impl Pinned for Fixture<'_, '_> {
        fn post(
            &mut self,
            path: &'static str,
            authorization: Option<&str>,
            body: &[u8],
        ) -> Result<Vec<u8>, Invalid> {
            match self.event.get() {
                Some(Event::Revoke) => {
                    self.event.set(None);
                    self.site.state()?.authority.revoke(self.target)?;
                }
                Some(period) if path == LOGIN_FINISH_PATH => {
                    assert!(authorization.is_none());
                    self.event.set(None);
                    let LoginFinish { attempt, proof } = serde_json::from_slice(body).unwrap();
                    let credential = self.site.finish_login(&attempt, proof.as_bytes())?;
                    match period {
                        Event::Access => credential.observe_access_expiry(),
                        Event::Refresh => credential.observe_refresh_expiry(),
                        Event::Revoke => unreachable!(),
                    }
                    return Ok(vis_codec::json::to_vec(&LoginResult {
                        ticket: crate::client_proof::portal::hex(credential.ticket())
                            .try_into()
                            .unwrap(),
                    })
                    .unwrap());
                }
                _ => (),
            }
            Channel(self.site).post(path, authorization, body)
        }
    }
    let host = Host::new();
    host.initialize();
    let read = |_| Ok(Zeroizing::new(PASSWORD.to_vec()));
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    launcher
        .with_runtime(&host.database, |runtime| {
            let device = runtime.device.as_ref().unwrap();
            let event = Cell::new(Some(Event::Refresh));

            let mut expired = NativeClient::login(
                Fixture {
                    site: runtime.site,
                    target: device.target,
                    event: &event,
                },
                device.target,
                [0; 3],
                &device.keys,
            )
            .unwrap();
            assert_ne!(status(&mut expired).code, 0);
            assert!(expired.renew().is_err());
            assert!(expired.authorization().is_err());
            event.set(Some(Event::Access));
            let mut active = NativeClient::login(
                Fixture {
                    site: runtime.site,
                    target: device.target,
                    event: &event,
                },
                device.target,
                [0; 3],
                &device.keys,
            )
            .unwrap();
            assert_ne!(status(&mut active).code, 0);
            active.renew().unwrap();
            assert_eq!(status(&mut active).code, 0);
            event.set(Some(Event::Revoke));
            assert_ne!(status(&mut active).code, 0);
            assert!(active.renew().is_err());
            assert!(active.authorization().is_err());
            Ok(())
        })
        .unwrap();
}

struct LostRenewal<T>(T);
impl<T: Pinned> Pinned for LostRenewal<T> {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, Invalid> {
        if path == vis_contract::identity::LOGIN_RENEW_PATH {
            return Err(Invalid);
        }
        self.0.post(path, authorization, body)
    }
}

fn status(client: &mut NativeClient<'_, impl Pinned>) -> vis_cli::Output {
    Launcher(client).command(["gateway", "status"].map(str::to_owned))
}

fn check_agent(client: &mut NativeClient<'_, impl Pinned>, args: &[&str], allowed: bool) {
    let expected = allowed.then(|| status(client));
    let (agent, mut endpoint) = Agent::fixture_agent(client).unwrap();
    std::thread::scope(|scope| {
        let cli = scope.spawn(move || {
            let output = endpoint.command(args.iter().map(|arg| (*arg).to_owned()));
            assert_ne!(
                endpoint
                    .command(["gateway", "status"].map(str::to_owned))
                    .code,
                0
            );
            output
        });
        assert_eq!(agent.serve().is_ok(), allowed);
        let output = cli.join().unwrap();
        if let Some(expected) = expected {
            assert_eq!(expected.code, 0);
            assert_eq!(output, expected);
        } else {
            assert_ne!(output.code, 0);
            assert!(output.stdout.is_empty());
        }
    });
}

#[test]
#[ignore = "child of native_owner_cli_uses_only_the_approved_surface_after_restart"]
fn inherited_cli_status_child() {
    crate::main_with(["gateway", "status", "--native"].map(str::to_owned).into()).unwrap();
}

fn check_child(client: &mut NativeClient<'_, impl Pinned>, home: &std::path::Path) {
    use std::process::{Command, Stdio};
    let expected = status(client);
    assert_eq!(expected.code, 0);
    #[cfg(target_os = "macos")]
    std::thread::scope(|scope| {
        let (send, wait) = std::sync::mpsc::channel::<()>();
        scope.spawn(move || {
            let _ = wait.recv();
        });
        assert!(
            matches!(Agent::open(client), Err(e) if e.kind() == std::io::ErrorKind::PermissionDenied)
        );
        send.send(()).unwrap();
    });
    let (agent, endpoint) = Agent::fixture_agent(client).unwrap();
    let child = Command::new(std::env::current_exe().unwrap())
        .env_clear()
        .env("HOME", home)
        .args(["--ignored", "--nocapture", "inherited_cli_status_child"])
        .stdin(endpoint.into_stdio().unwrap())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let served = agent.serve();
    let output = child.wait_with_output().unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    served.unwrap();
    assert!(String::from_utf8_lossy(&output.stdout).contains(&expected.stdout));
}

#[test]
fn native_owner_cli_uses_only_the_approved_surface_after_restart() {
    let host = Host::new();
    host.initialize();
    let device = Client::new(97);
    let browser = Client::new(101);
    host.enroll(&browser);
    let target = enroll(&host, &device);
    let keys = pair(device.seed);
    let read = |_| Ok(Zeroizing::new(PASSWORD.to_vec()));
    let launcher = LocalPassphrase::new(&host.root, &host.home).reading(&read);
    launcher
        .with_site(&host.database, |site| {
            let mut wrong = target;
            wrong.client = browser.id;
            assert!(
                NativeClient::login(Channel(site), wrong, [0; 3], &pair(browser.seed)).is_err()
            );
            wrong = target;
            wrong.human = browser.id;
            assert!(NativeClient::login(Channel(site), wrong, [0; 3], &keys).is_err());
            assert!(NativeClient::login(Channel(site), target, [0, 0, 1], &keys).is_err());
            let mut client = NativeClient::login(Channel(site), target, [0; 3], &keys).unwrap();
            assert_eq!(status(&mut client).code, 0);
            assert_eq!(format!("{client:?}"), "NativeClient(..)");
            check_child(&mut client, &host.home);
            let command = ["gateway", "status"];
            check_agent(&mut client, &command, true);
            check_agent(&mut client, &["gateway", "start"], false);
            for args in [
                ["--gateway", "other", "gateway", "status"],
                ["gateway", "status", "--db", "other"],
                ["--gateway-token", "forbidden", "gateway", "status"],
            ] {
                check_agent(&mut client, &args, false);
                let output = Launcher(&mut client).command(args.map(str::to_owned));
                assert_ne!(output.code, 0);
                assert!(!output.stderr.contains("forbidden"));
            }
            for _ in 0..2 {
                client.renew().unwrap();
                assert_eq!(status(&mut client).code, 0);
            }
            check_agent(&mut client, &command, true);
            client.logout().unwrap();
            check_agent(&mut client, &command, false);
            assert!(client.renew().is_err());
            assert_ne!(status(&mut client).code, 0);
            let mut lost =
                NativeClient::login(LostRenewal(Channel(site)), target, [0; 3], &keys).unwrap();
            assert!(lost.renew().is_err());
            assert_ne!(status(&mut lost).code, 0);
            assert!(lost.renew().is_err());
            Ok(())
        })
        .unwrap();
    host.unlocked(|devices| {
        devices.test_revoke(target.client, |review| Ok(review.confirmation.clone()))
    })
    .unwrap();
    launcher
        .with_site(&host.database, |site| {
            assert!(NativeClient::login(Channel(site), target, [0; 3], &keys).is_err());
            Ok(())
        })
        .unwrap();
}
