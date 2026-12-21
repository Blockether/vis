use super::*;
use crate::client_proof::{
    authority::Authority,
    credentials::{Credential, Exchange},
    invitation::admission::restore_browser,
};
use vis_store_sqlite::credentials::{Credentials, empty_seal};

pub(super) fn exercise(
    review: &Review,
    ledger: &Ledger,
    p: &Parties<'_>,
    mut authenticate: impl FnMut(&Authority<Host>, Target, Exchange) -> (Credential, Vec<u8>),
) {
    let (_, dir) = crate::host::runtime::scratch::create("vis-login-").unwrap();
    let slot = Slot(Arc::new(Mutex::new(empty_seal())));
    let open = || Credentials::open(&dir, slot.clone()).unwrap();
    let member = || {
        let mut live = host(p.gateway);
        live.member = Some(p.human.id());
        live
    };
    assert!(restore_browser(ledger, &open(), p, &mut member()).is_err());
    assert!(
        review
            .provision_browser(ledger, &mut open(), p, &host(p.gateway))
            .is_err()
    );
    review
        .provision_browser(ledger, &mut open(), p, &member())
        .unwrap();
    assert!(
        review
            .provision_browser(ledger, &mut open(), p, &member())
            .is_err()
    );
    let mut stale = member();
    stale.frozen = Some(p.client.id());
    assert!(restore_browser(ledger, &open(), p, &mut stale).is_err());
    assert!(restore_browser(ledger, &open(), p, &mut host(p.gateway)).is_err());
    let restart = || {
        let db = open();
        let mut live = member();
        let target = restore_browser(ledger, &db, p, &mut live).unwrap();
        (Authority::new(db, live), target)
    };
    let (a, t) = restart();
    let pending = a.issue(t, p, None).unwrap();
    let (credential, proof) = authenticate(&a, t, pending);
    let ticket = *credential.ticket();
    drop(credential);
    drop(a);
    let (a, t) = restart();
    assert!(a.resume(t, p, &ticket).is_ok());
    let retry = a.issue(t, p, None).unwrap();
    assert!(a.finish(retry, t, p, &proof).is_err());
    let fresh = a.issue(t, p, None).unwrap();
    let (credential, _) = authenticate(&a, t, fresh);
    assert!(a.resume(t, p, &ticket).is_err());
    a.revoke(t).unwrap();
    assert!(a.resume(t, p, credential.ticket()).is_err());
    drop(a);
    assert!(restore_browser(ledger, &open(), p, &mut member()).is_err());
    assert!(
        review
            .provision_browser(ledger, &mut open(), p, &member())
            .is_err()
    );
    std::fs::remove_dir_all(dir).unwrap();
}
