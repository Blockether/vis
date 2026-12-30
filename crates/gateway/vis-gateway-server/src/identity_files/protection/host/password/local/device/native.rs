//! Exercise the CLI gateway client against a real, re-opened Site without sockets.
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
            for args in [
                ["--gateway", "other", "gateway", "status"],
                ["gateway", "status", "--db", "other"],
                ["--gateway-token", "forbidden", "gateway", "status"],
            ] {
                let output = client.command(args.map(str::to_owned));
                assert_ne!(output.code, 0);
                assert!(!output.stderr.contains("forbidden"));
            }
            for _ in 0..2 {
                client.renew().unwrap();
                assert_eq!(status(&mut client).code, 0);
            }
            client.logout().unwrap();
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
