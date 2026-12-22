use super::*;
use crate::client_proof::{authority::Client, tests::verified_genesis};
use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};
use std::task::Wake;

#[derive(Default)]
struct Signal(AtomicBool);
impl Wake for Signal {
    fn wake(self: Arc<Self>) {
        self.0.store(true, Ordering::SeqCst);
    }
}

#[test]
fn removal_wakes_idle_model_and_blocks_queued_send() {
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap();
    let _entered = runtime.enter();
    let (_, dir) = crate::host::runtime::scratch::create("vis-model-removal-").unwrap();
    fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let bob = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let alice = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 7, 8),
        client: &history(Kind::Client, 9, 10),
    };
    let mut registry = host(&gateway);
    registry.owner = Some(alice.human.id());
    registry.member = Some(bob.human.id());
    let mut db = ledger(&dir).unwrap();
    let b = enroll(&mut db, &mut registry, &bob, 5);
    let a = target(&alice, Surface::Native);
    let enrollment = Enrollment::issue(a, [9; 32], &alice, &registry).unwrap();
    let consent = sign(&enrollment, a.human, 7, Purpose::ClientEnrollment);
    let proof = sign(&enrollment, a.client, 9, Purpose::ClientProof);
    enrollment
        .finish(a, &alice, &mut registry, &consent, &proof)
        .unwrap();
    provision(&mut db, registry.rows.last().unwrap()).unwrap();
    let auth = Authority::new(db, registry);
    let member = restart::login(&auth, &bob, 5, 0, None);
    let owner = restart::login(&auth, &alice, 9, 0, None);
    let store = SqliteStore::memory().unwrap();
    let pins = Pins(
        b.gateway,
        vec![(
            b.human,
            session::provision(&store, b.gateway, b.human).unwrap(),
        )],
    );
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    let id = sessions
        .create(
            &member,
            b,
            &bob,
            &NewSession {
                root: "/private".into(),
                ..Default::default()
            },
        )
        .unwrap();
    let http = Rc::new(Transport::default());
    let driver = native_providers_with_http(
        provider_config(),
        NativeOptions::new(dir.clone()),
        http.clone(),
    )
    .driver;
    let access = Access::default();
    let pin = ModelPin {
        provider: "primary".into(),
        model: "same".into(),
    };
    access.replace(&driver, [(b, pin.clone())]).unwrap();
    let models = sessions.models(&member, b, &bob, &access, &id);
    models.select(&pin).unwrap();

    let signal = Arc::new(Signal::default());
    let waker = Waker::from(signal.clone());
    let mut cx = Context::from_waker(&waker);
    let mut idle = Box::pin(models.complete(request(&id, &pin)));
    assert!(idle.as_mut().poll(&mut cx).is_pending());
    assert!(idle.as_mut().poll(&mut cx).is_pending());
    assert_eq!(http.0.get(), 1);
    let mut queued = Box::pin(models.complete(request(&id, &pin)));
    let mut silent = Context::from_waker(Waker::noop());
    assert!(queued.as_mut().poll(&mut silent).is_pending());
    assert_eq!(http.0.get(), 1);
    signal.0.store(false, Ordering::SeqCst);
    let person = verified_genesis(Kind::Human, pair(3), pair(4))
        .human_id()
        .unwrap();
    Client {
        authority: &auth,
        credential: &owner,
        target: a,
        parties: &alice,
    }
    .remove_member(person)
    .unwrap();
    assert!(
        signal.0.load(Ordering::SeqCst),
        "idle model stayed asleep after removal"
    );
    assert!(matches!(idle.as_mut().poll(&mut cx), Poll::Ready(Err(_))));
    assert!(matches!(
        queued.as_mut().poll(&mut silent),
        Poll::Ready(Err(_))
    ));
    assert_eq!(http.0.get(), 1);
    fs::remove_dir_all(dir).unwrap();
}
