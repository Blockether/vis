//! Exercise the CLI gateway client against a real, re-opened Site without a listener.
use super::*;
use crate::client_proof::{
    enrollment::Surface,
    native::{NativeClient, Pinned},
    portal::{Bearer, Reply},
    site::{Installation, Site},
};
use vis_crypto::jws::Invalid;

struct Channel<'a, I>(&'a mut Site<I>);
impl<I: Installation> Pinned for Channel<'_, I> {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, Invalid> {
        let operation = path.strip_prefix("/v1/identity/").ok_or(Invalid)?;
        let bearer = authorization
            .map(|h| Bearer::parse(h).ok_or(Invalid))
            .transpose()?;
        let Reply::Ready(answer) = self.0.dispatch_http(operation, bearer, body)? else {
            return Err(Invalid);
        };
        serde_json::to_vec(&answer).map_err(|_| Invalid)
    }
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
    client.command(["gateway", "status"].map(str::to_owned))
}

fn check_agent(client: &mut NativeClient<'_, impl Pinned>, args: &[&str], allowed: bool) {
    let expected = allowed.then(|| status(client));
    let (agent, mut endpoint) = client.agent().unwrap();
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
fn native_owner_cli_uses_only_the_approved_surface_after_restart() {
    let host = Host::new();
    host.initialize();
    let device = Client::new(97);
    let browser = Client::new(101);
    host.enroll(&browser);
    let target = host
        .unlocked(|devices| {
            let document = devices
                .begin_on(device.genesis.clone(), [1; 32], Surface::Native)?
                .to_vec();
            devices.test_finish(&device.proof(&document), |review| {
                assert_eq!(review.target.surface, Surface::Native);
                Ok(sha256_hex(&document))
            })
        })
        .unwrap();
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
            let command = ["gateway", "status"];
            check_agent(&mut client, &command, true);
            check_agent(&mut client, &["gateway", "start"], false);
            for args in [
                ["--gateway", "other", "gateway", "status"],
                ["gateway", "status", "--db", "other"],
                ["--gateway-token", "forbidden", "gateway", "status"],
            ] {
                check_agent(&mut client, &args, false);
                let output = client.command(args.map(str::to_owned));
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
