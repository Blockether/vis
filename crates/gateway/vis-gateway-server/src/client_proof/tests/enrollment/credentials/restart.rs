//! The test client keeps both tickets outside the gateway process. Only this
//! inherited socket reaches the private credential code, never a public route.
mod settings;
use super::*;
use crate::client_proof::authority::Authority;
use std::{
    env, fs,
    io::{self, BufRead, Read, Write},
    os::{
        fd::{AsFd, OwnedFd},
        unix::{fs::DirBuilderExt, net::UnixStream},
    },
    path::Path,
    process::{Command, Stdio},
};
use zeroize::Zeroizing;

struct Gateway(std::process::Child);

impl Drop for Gateway {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

const PHASE: &str = "VIS_TEST_PRIVATE_RESTART";
type Ticket = Zeroizing<[u8; 64]>;

pub(super) fn login(
    auth: &Authority<Host>,
    p: &Parties<'_>,
    seed: u8,
    epoch: u64,
    prior: Option<&Credential>,
) -> Credential {
    let t = target(p, Surface::Native);
    let exchange = auth.issue(t, p, prior).unwrap();
    let proof = pair(seed)
        .sign(
            Context {
                signer: t.client,
                epoch,
                purpose: Purpose::ClientProof,
            },
            exchange.document().unwrap(),
        )
        .unwrap();
    auth.finish(exchange, t, p, &proof).unwrap()
}

fn run_phase(dir: &Path, phase: &str, mut pipe: UnixStream) {
    let mut tickets: [Ticket; 2] = std::array::from_fn(|_| Zeroizing::new([0; 64]));
    for t in &mut tickets {
        pipe.read_exact(&mut **t).unwrap();
    }
    if matches!(phase, "settings-create" | "settings-resume") {
        settings::check(dir, phase == "settings-create", &mut tickets);
        for ticket in tickets {
            pipe.write_all(&*ticket).unwrap();
        }
        return;
    }
    let gateway = history(Kind::Gateway, 1, 2);
    let human = history(Kind::Human, 3, 4);
    let mut first = history(Kind::Client, 5, 6);
    let other = history(Kind::Client, 7, 8);
    let mut registry = host(&gateway);
    let a = Parties {
        gateway: &gateway,
        human: &human,
        client: &first,
    };
    let b = Parties {
        client: &other,
        gateway: &gateway,
        human: &human,
    };
    let t = target(&a, Surface::Native);
    let u = target(&b, Surface::Native);
    if phase == "login" {
        crate::identity_files::bootstrap::CredentialAnchor::provision(
            &dir.join("anchor"),
            gateway.id(),
        )
        .unwrap();
    }
    let mut db = worker_ledger(dir, gateway.id());
    if phase == "login" {
        enroll(&mut db, &mut registry, &a, 5);
        enroll(&mut db, &mut registry, &b, 7);
        let auth = Authority::new(db, registry);
        tickets[0].copy_from_slice(login(&auth, &a, 5, 0, None).ticket());
        tickets[1].copy_from_slice(login(&auth, &b, 7, 0, None).ticket());
    } else {
        for (target, p) in [(t, &a), (u, &b)] {
            let row = restore_approval(&db, target, p, &registry).unwrap();
            registry.insert(&row).unwrap();
        }
        let c = client(t).unwrap();
        for r in db.rotations(c).unwrap() {
            first.apply(&mut registry, &r).unwrap();
        }
        let a = Parties {
            client: &first,
            ..b
        };
        let rotation =
            (phase == "rotate").then(|| first.sign(&registry, &pair(5), &pair(9), None).unwrap());
        let auth = Authority::new(db, registry);
        let unrelated = auth.resume(u, &b, &tickets[1]).unwrap();
        auth.dispatch(&unrelated, u, &b, || Ok(|| Ok(()))).unwrap();
        assert!(auth.resume(t, &a, &tickets[1]).is_err());
        let prior = auth.resume(t, &a, &tickets[0]);
        match phase {
            "refresh" => {
                let old = prior.unwrap();
                auth.dispatch(&old, t, &a, || Ok(|| Ok(()))).unwrap();
                for i in [0, 32, 40, 48, 56] {
                    tickets[0][i] ^= 1;
                    assert!(auth.resume(t, &a, &tickets[0]).is_err());
                    tickets[0][i] ^= 1;
                }
                let fresh = login(&auth, &a, 5, 0, Some(&old));
                assert!(auth.resume(t, &a, &tickets[0]).is_err());
                for i in [40, 56] {
                    assert!(old.ticket()[i..i + 8] == fresh.ticket()[i..i + 8]);
                }
                tickets[0].copy_from_slice(fresh.ticket());
            }
            "logout" => auth.logout(&prior.unwrap()).unwrap(),
            "login_again" | "rotated" => {
                assert!(prior.is_err());
                let (seed, epoch) = if phase == "rotated" { (9, 1) } else { (5, 0) };
                let active = login(&auth, &a, seed, epoch, None);
                tickets[0].copy_from_slice(active.ticket());
            }
            "rotate" => {
                auth.dispatch(&prior.unwrap(), t, &a, || Ok(|| Ok(())))
                    .unwrap();
                auth.rotate(t, &mut first, &rotation.unwrap()).unwrap();
            }
            "revoke" => {
                auth.dispatch(&prior.unwrap(), t, &a, || Ok(|| Ok(())))
                    .unwrap();
                auth.revoke(t).unwrap();
            }
            "denied" => {
                assert!(prior.is_err());
                assert!(auth.issue(t, &a, None).is_err());
            }
            _ => panic!("unexpected phase"),
        }
    }
    for ticket in tickets {
        pipe.write_all(&*ticket).unwrap();
    }
}

#[test]
fn gateway_restart_with_client_tickets() {
    if let Ok(phase) = env::var(PHASE) {
        let dir = env::current_dir().unwrap();
        assert_eq!(env::var_os("VIS_HOME").unwrap(), dir);
        assert_eq!(fs::read_to_string(dir.join("phase")).unwrap(), phase);
        let mut options = crate::Options::new(&Default::default(), &Default::default()).unwrap();
        assert_eq!(options.home, dir);
        options.port = 0;
        options.force_token = true;
        options.host = "127.0.0.1".into();
        let pipe = UnixStream::from(io::stdin().as_fd().try_clone_to_owned().unwrap());
        let rt = crate::gateway_runtime().unwrap();
        tokio::task::LocalSet::new().block_on(&rt,async move {
            tokio::select! {
                result=crate::server::serve(options)=> panic!("early shutdown: {result:?}"),
                result=tokio::task::spawn_blocking(move ||run_phase(&dir,&phase,pipe))=>result.unwrap(),
            }
        });
        return;
    }
    phases(&[
        "login",
        "refresh",
        "logout",
        "login_again",
        "rotate",
        "rotated",
        "revoke",
        "denied",
    ]);
}

fn phases(sequence: &[&'static str]) {
    let (_, dir) = crate::host::runtime::scratch::create("vis-auth-").unwrap();
    let dir = dir.canonicalize().unwrap();
    for name in ["anchor", "ledger"] {
        fs::DirBuilder::new()
            .mode(0o700)
            .create(dir.join(name))
            .unwrap();
    }
    let mut tickets = Zeroizing::new([0u8; 128]);
    for &phase in sequence {
        fs::write(dir.join("phase"), phase).unwrap();
        let (mut client, server) = UnixStream::pair().unwrap();
        client
            .set_read_timeout(Some(Duration::from_secs(30)))
            .unwrap();
        let child=Command::new(env::current_exe().unwrap())
            .args(["--exact","client_proof::tests::enrollment::credentials::restart::gateway_restart_with_client_tickets","--nocapture"])
            .env_clear().current_dir(&dir).env("HOME",&dir).env("VIS_HOME",&dir).env("TMPDIR",&dir).env(PHASE,phase)
            .stdin(Stdio::from(OwnedFd::from(server))).stdout(Stdio::piped()).spawn().unwrap();
        let deadline = Instant::now() + Duration::from_secs(30);
        let mut guard = Gateway(child);
        let stdout = guard.0.stdout.take().unwrap();
        let exchange = std::thread::spawn(move || {
            let output = io::BufReader::new(stdout);
            let mut lines = output.lines().map(Result::unwrap);
            assert!(
                lines.any(|l| l.contains("gateway listening on http://127.0.0.1:")),
                "{phase}"
            );
            client.write_all(&*tickets).unwrap();
            client.read_exact(&mut *tickets).unwrap();
            assert!(lines.any(|l| l.contains("1 passed")), "{phase}");

            tickets
        });
        loop {
            assert!(Instant::now() < deadline, "{phase} timed out");
            if exchange.is_finished() {
                tickets = exchange.join().unwrap();
                break;
            }
            std::thread::sleep(Duration::from_millis(10));
        }
        loop {
            assert!(Instant::now() < deadline, "{phase} did not exit");
            if let Some(status) = guard.0.try_wait().unwrap() {
                assert!(status.success(), "{phase}");
                break;
            }
            std::thread::sleep(Duration::from_millis(10));
        }
    }
    fs::remove_dir_all(dir).unwrap();
}
