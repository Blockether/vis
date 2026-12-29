use super::*;
mod bootstrap;
mod steering;
use crate::client_proof::session::{Members, Sessions, provision as pin_owner};
use crate::client_proof::{
    authority::{Authority, Client, Membership},
    tests::verified_genesis,
};
use vis_crypto::genesis::HumanId;
use vis_gateway_core::membership::Role;
use vis_store::{NewSession, PendingTurnInput, QueueStore, QueueUpdate};
use vis_store_sqlite::SqliteStore;

// Leave stale owner pins in place across removal. They cannot authorize a read.
struct Pins(IdentityId, [(IdentityId, String); 2]);
impl Members for Pins {
    fn owner(&self, gateway: IdentityId, human: IdentityId) -> Result<String, Invalid> {
        self.1
            .iter()
            .find(|(id, _)| gateway == self.0 && *id == human)
            .map(|(_, row)| row.clone())
            .ok_or(Invalid)
    }
}

impl crate::client_proof::session::steering::Admissions for Host {
    fn active_people(&self) -> Result<Vec<(IdentityId, Role)>, Invalid> {
        if self.offline {
            return Err(Invalid);
        }
        self.owner
            .into_iter()
            .chain(self.member)
            .map(|id| Ok((id, self.role(id)?)))
            .collect()
    }
    fn admission(
        &self,
        gateway: IdentityId,
        human: IdentityId,
    ) -> Result<(crate::client_proof::roster::Person, bool), Invalid> {
        if gateway != self.gateway {
            return Err(Invalid);
        }
        let role = self.role(human)?;
        let admission = if role == Role::Owner {
            [0; 32]
        } else {
            self.admission
        };
        Ok((
            crate::client_proof::roster::Person { role, admission },
            false,
        ))
    }
}
impl Membership for Host {
    fn forget(&mut self, person: IdentityId) {
        assert_eq!(self.member.take(), Some(person));
    }
    fn role(&self, person: IdentityId) -> Result<Role, Invalid> {
        if self.offline {
            return Err(Invalid);
        }
        match (self.owner == Some(person), self.member == Some(person)) {
            (true, false) => Ok(Role::Owner),
            (false, true) => Ok(Role::Member),
            _ => Err(Invalid),
        }
    }
}

impl Client<'_, Host> {
    pub(super) fn remove_member(&self, person: HumanId) -> Result<(), Invalid> {
        self.confirm_removal(self.review_removal(person)?, person.id().as_bytes())
    }
}

fn person(seed: u8) -> HumanId {
    verified_genesis(Kind::Human, pair(seed), pair(seed + 1))
        .human_id()
        .unwrap()
}

fn enroll_owner(db: &mut Credentials, registry: &mut Host, alice: &Parties<'_>) -> Target {
    let owner = target(alice, Surface::Native);
    let challenge = Enrollment::issue(owner, [11; 32], alice, registry).unwrap();
    let consent = sign(&challenge, owner.human, 9, Purpose::ClientEnrollment);
    let proof = sign(&challenge, owner.client, 11, Purpose::ClientProof);
    challenge
        .finish(owner, alice, registry, &consent, &proof)
        .unwrap();
    provision(db, registry.rows.last().unwrap()).unwrap();
    owner
}

#[tokio::test]
async fn owner_removal_cuts_off_all_devices_and_outstanding_proofs_across_restart() {
    // Workspace reservations survive moves and fixture teardown. Do not mix
    // another test gateway's retained directory handles with this one.
    const CHILD: &str = "VIS_TEST_STEERING_GATEWAY";
    if std::env::var_os(CHILD).is_none() {
        let thread = std::thread::current();
        let name = thread.name().unwrap();
        assert!(name.ends_with(
            "::owner_removal_cuts_off_all_devices_and_outstanding_proofs_across_restart"
        ));
        let output = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", name])
            .env(CHILD, "1")
            .output()
            .unwrap();
        let log = String::from_utf8_lossy(&output.stdout);
        assert!(
            output.status.success() && log.contains("1 passed"),
            "{log}{}",
            String::from_utf8_lossy(&output.stderr)
        );
        return;
    }
    let (_, dir) = crate::host::runtime::scratch::create("vis-removal-").unwrap();
    std::fs::write(dir.join("host-slot"), empty_seal()).unwrap();
    let gateway = history(Kind::Gateway, 1, 2);
    let bob = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 3, 4),
        client: &history(Kind::Client, 5, 6),
    };
    let phone = Parties {
        client: &history(Kind::Client, 7, 8),
        ..bob
    };
    let alice = Parties {
        gateway: &gateway,
        human: &history(Kind::Human, 9, 10),
        client: &history(Kind::Client, 11, 12),
    };
    let roles = || {
        let mut registry = host(&gateway);
        registry.owner = Some(alice.human.id());
        registry.member = Some(bob.human.id());
        registry
    };
    let mut registry = roles();
    let mut db = ledger(&dir).unwrap();
    let b = enroll(&mut db, &mut registry, &bob, 5);
    let p = enroll(&mut db, &mut registry, &phone, 7);
    let a = enroll_owner(&mut db, &mut registry, &alice);
    let auth = Authority::new(db, registry);
    let first = restart::login(&auth, &bob, 5, 0, None);
    let second = restart::login(&auth, &phone, 7, 0, None);
    let owner = restart::login(&auth, &alice, 11, 0, None);
    let member = person(3);
    let previous = Client {
        authority: &auth,
        credential: &owner,
        target: a,
        parties: &alice,
    }
    .review_removal(member)
    .unwrap();
    let owner = restart::login(&auth, &alice, 11, 0, None);
    let operator = person(9);
    let admin = || Client {
        authority: &auth,
        credential: &owner,
        target: a,
        parties: &alice,
    };
    assert!(
        admin()
            .confirm_removal(previous, member.id().as_bytes())
            .is_err()
    );
    let user = || Client {
        authority: &auth,
        credential: &first,
        target: b,
        parties: &bob,
    };
    let review = admin().review_removal(member).unwrap();
    assert!(
        admin()
            .confirm_removal(review, operator.id().as_bytes())
            .is_err()
    );
    let review = admin().review_removal(member).unwrap();
    assert!(
        user()
            .confirm_removal(review, member.id().as_bytes())
            .is_err()
    );
    assert!(admin().remove_member(operator).is_err());
    assert!(admin().remove_member(person(13)).is_err());
    assert!(user().remove_member(operator).is_err());
    assert!(user().remove_member(member).is_err());
    let wrong = Client {
        credential: &first,
        ..admin()
    };
    assert!(wrong.remove_member(member).is_err());

    let path = dir.join("sessions");
    let store = SqliteStore::open(&path).unwrap();
    let pins = Pins(
        a.gateway,
        [a.human, b.human].map(|human| (human, pin_owner(&store, a.gateway, human).unwrap())),
    );
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    let private = dir.canonicalize().unwrap().join("private");
    std::fs::create_dir(&private).unwrap();
    let [alice_id, bob_id] = [admin(), user()].map(|c| {
        let sid = sessions
            .create(
                c.credential,
                c.target,
                c.parties,
                &NewSession {
                    root: private.to_str().unwrap().into(),
                    ..Default::default()
                },
            )
            .unwrap();
        let entry = PendingTurnInput {
            turn_id: format!("queued-{sid}"),
            payload: serde_json::json!({"input":sid}).to_string(),
        };
        store
            .replace_session_queue(
                &sid,
                &QueueUpdate {
                    turns: vec![entry.clone()],
                    ..Default::default()
                },
            )
            .unwrap();
        let row = sessions
            .queued_turn(
                c.credential,
                c.target,
                c.parties,
                &sid,
                &entry.turn_id,
                None,
            )
            .unwrap();
        assert_eq!(row.payload, entry.payload);
        sid
    });
    use crate::client_proof::session::steering::{Current, Origin, Right, Scope};
    let generation = std::cell::Cell::new(1);
    let policy = |scope: Scope<'_>| {
        assert_eq!(scope.owner, a.human);
        assert_eq!(scope.sender, b.human);
        assert_eq!(scope.session, alice_id);
        if let Origin::Space(space) = scope.origin {
            assert!(!space.as_str().is_empty());
        }
        Some(Current {
            epoch: std::num::NonZeroU64::new(generation.get())?,
        })
    };
    let base = dir.canonicalize().unwrap().join("member-projects");
    let policy = crate::client_proof::session::steering::delivery::Host::new(&policy, &base);
    let mut desk = steering::exercise(
        &sessions,
        [
            admin(),
            user(),
            Client {
                authority: &auth,
                credential: &second,
                target: p,
                parties: &phone,
            },
        ],
        [&alice_id, &bob_id],
        &dir,
        &policy,
        &generation,
    )
    .await;
    Box::pin(bootstrap::exercise(
        &sessions,
        &admin(),
        &user(),
        &policy,
        &alice_id,
        &dir,
        std::num::NonZeroU64::new(generation.get()).unwrap(),
    ))
    .await;
    // The stream interruption case explicitly logged out the second device.
    assert!(auth.dispatch(&second, p, &phone, || Ok(|| Ok(()))).is_err());
    let second = restart::login(&auth, &phone, 7, 0, None);
    steering::share(&mut desk, &admin(), &user(), Origin::Direct, &Right::SHARED);
    desk.check(&user(), &alice_id, &Origin::Direct, Right::Read)
        .unwrap();
    let bob_turn = format!("queued-{bob_id}");
    assert!(
        sessions
            .queued_turn(&owner, a, &alice, &bob_id, &bob_turn, None)
            .is_err()
    );
    assert!(
        sessions
            .queued_turn(&owner, a, &alice, &alice_id, &bob_turn, None)
            .is_err()
    );
    let held = sessions
        .queued_turn(&first, b, &bob, &bob_id, &bob_turn, None)
        .unwrap();
    assert!(
        sessions
            .claim_queued_turn(&owner, a, &alice, &held, None)
            .is_err()
    );
    let stale = admin().review_removal(member).unwrap();
    let pending = auth.issue(p, &phone, None).unwrap();
    let proof = pair(7)
        .sign(
            Context {
                signer: p.client,
                epoch: 0,
                purpose: Purpose::ClientProof,
            },
            pending.document().unwrap(),
        )
        .unwrap();
    auth.dispatch(&first, b, &bob, || Ok(|| Ok(()))).unwrap();
    auth.dispatch(&second, p, &phone, || Ok(|| Ok(()))).unwrap();
    super::sse::remove_while_idle(&auth, (&bob, &first), (&alice, &owner), || {
        admin().remove_member(member).unwrap()
    })
    .await;
    assert!(
        admin()
            .confirm_removal(stale, member.id().as_bytes())
            .is_err()
    );
    assert!(
        sessions
            .queued_turn(&first, b, &bob, &bob_id, &bob_turn, None)
            .is_err()
    );
    assert!(
        sessions
            .claim_queued_turn(&first, b, &bob, &held, None)
            .is_err()
    );
    assert!(auth.finish(pending, p, &phone, &proof).is_err());
    for (t, party, credential) in [(b, &bob, &first), (p, &phone, &second)] {
        assert!(
            auth.dispatch(credential, t, party, || Ok(|| Ok(())))
                .is_err()
        );
        assert!(auth.issue(t, party, None).is_err());
    }
    assert!(
        desk.check(&user(), &alice_id, &Origin::Direct, Right::Read)
            .is_err()
    );
    auth.dispatch(&owner, a, &alice, || Ok(|| Ok(()))).unwrap();
    drop(desk);
    drop(store);
    drop(auth);

    let db = ledger(&dir).unwrap();
    let mut registry = roles();
    for (t, party) in [(b, &bob), (p, &phone), (a, &alice)] {
        let row = restore_approval(&db, t, party, &registry).unwrap();
        registry.insert(&row).unwrap();
    }
    let auth = Authority::new(db, registry);
    for (t, party, credential) in [(b, &bob, &first), (p, &phone, &second)] {
        assert!(auth.resume(t, party, credential.ticket()).is_err());
        assert!(auth.issue(t, party, None).is_err());
    }
    let store = SqliteStore::open(&path).unwrap();
    assert!(store.queued_turn(&bob_id, &bob_turn).unwrap().is_some());
    let sessions = Sessions {
        authority: &auth,
        store: &store,
        members: &pins,
    };
    assert!(
        sessions
            .queued_turn(&first, b, &bob, &bob_id, &bob_turn, None)
            .is_err()
    );
    assert!(
        sessions
            .queued_turn(&second, p, &phone, &bob_id, &bob_turn, None)
            .is_err()
    );
    assert!(
        sessions
            .claim_queued_turn(&first, b, &bob, &held, None)
            .is_err()
    );
    assert!(
        sessions
            .claim_queued_turn(&second, p, &phone, &held, None)
            .is_err()
    );
    let resumed = auth.resume(a, &alice, owner.ticket()).unwrap();
    assert!(
        sessions
            .queued_turn(&resumed, a, &alice, &bob_id, &bob_turn, None)
            .is_err()
    );
    let ready = sessions
        .queued_turn(
            &resumed,
            a,
            &alice,
            &alice_id,
            &format!("queued-{alice_id}"),
            None,
        )
        .unwrap();
    assert_eq!(
        ready.payload,
        serde_json::json!({"input":alice_id}).to_string()
    );
    sessions
        .claim_queued_turn(&resumed, a, &alice, &ready, None)
        .unwrap();
    assert!(
        sessions
            .claim_queued_turn(&resumed, a, &alice, &ready, None)
            .is_err()
    );
    assert!(
        store
            .queued_turn(&alice_id, &ready.turn_id)
            .unwrap()
            .is_none()
    );
    let parked = store.parked_run(&ready.turn_id).unwrap().unwrap();
    assert_eq!(parked.session_id, alice_id);
    assert_eq!(parked.owner.owner_pid, Some(i64::from(std::process::id())));
    assert_eq!(parked.payload, ready.payload);
    assert_eq!(store.queued_turn(&bob_id, &bob_turn).unwrap(), Some(held));
    drop(store);
    auth.dispatch(&resumed, a, &alice, || Ok(|| Ok(())))
        .unwrap();
    drop(auth);
    std::fs::remove_dir_all(dir).unwrap();
}
