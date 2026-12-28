pub(crate) mod credentials;
mod invitation;
use super::{Head, Record, pair, with_keys};
use crate::client_proof::{
    enrollment::{ClientPurpose, Enrollment, Parties, Registration, Registry, Surface, Target},
    *,
};
use vis_crypto::jws::SigningPair;

struct Host {
    gateway: IdentityId,
    rows: Vec<Registration>,
    frozen: Option<IdentityId>,
    rotated: Option<(IdentityId, Head)>,
    offline: bool,
    fail_commit: bool,
    owner: Option<IdentityId>,
    member: Option<IdentityId>,
    admission: [u8; 32],
}

impl Journal for Host {
    fn current(&self, id: IdentityId, seal: Head) -> bool {
        let current = self
            .rotated
            .filter(|(who, _)| *who == id)
            .map_or(*id.as_bytes(), |(_, head)| head);
        self.frozen != Some(id) && seal == current
    }
    fn append(&mut self, id: IdentityId, prior: Head, next: Head, record: &Record) -> bool {
        if !self.current(id, prior) {
            return false;
        }
        let keys = &record.change.identity;
        let components = [
            *keys.ed.fingerprint().as_bytes(),
            *keys.ml.fingerprint().as_bytes(),
        ];
        if components
            .iter()
            .any(|key| self.key_owner(*key) != Ok(None))
        {
            return false;
        }
        if let Some(row) = self.rows.iter_mut().find(|r| r.target.client == id) {
            row.components.extend(components.map(|key| (key, id)));
        }
        self.rotated = Some((id, next));
        true
    }
}

impl Registry for Host {
    fn gateway(&self) -> IdentityId {
        self.gateway
    }
    fn registered(&self, client: IdentityId) -> Result<bool, Invalid> {
        Ok(self.rows.iter().any(|r| r.target.client == client))
    }
    fn key_owner(&self, key: Head) -> Result<Option<IdentityId>, Invalid> {
        if self.offline {
            return Err(Invalid);
        }
        Ok(self
            .rows
            .iter()
            .find_map(|r| r.components.get(&key).copied()))
    }
    fn insert(&mut self, r: &Registration) -> Result<(), Invalid> {
        if self.fail_commit || self.registered(r.target.client)? {
            return Err(Invalid);
        }
        for (key, id) in &r.components {
            if self.key_owner(*key)?.is_some_and(|prior| prior != *id) {
                return Err(Invalid);
            }
        }
        self.rows.push(Registration {
            components: r.components.clone(),
            ..*r
        });
        Ok(())
    }
}

fn history(kind: Kind, seed: u8, backup: u8) -> History {
    with_keys(kind, pair(seed), pair(backup)).0
}

fn host(gateway: &History) -> Host {
    Host {
        gateway: gateway.id(),
        rows: Vec::new(),
        frozen: None,
        rotated: None,
        offline: false,
        fail_commit: false,
        owner: None,
        member: None,
        admission: [1; 32],
    }
}

fn target(parties: &Parties<'_>, surface: Surface) -> Target {
    Target {
        gateway: parties.gateway.id(),
        human: parties.human.id(),
        client: parties.client.id(),
        surface,
        client_purpose: ClientPurpose::Interactive,
    }
}

fn sign(e: &Enrollment, signer: IdentityId, seed: u8, purpose: Purpose) -> Vec<u8> {
    pair(seed)
        .sign(
            Context {
                signer,
                epoch: 0,
                purpose,
            },
            e.document().unwrap(),
        )
        .unwrap()
}

#[test]
fn each_surface_needs_new_keys_and_its_own_human_approval() {
    let gateway = history(Kind::Gateway, 1, 2);
    let bob = history(Kind::Human, 3, 4);
    let mut store = host(&gateway);
    for (surface, label, seed, backup) in [
        (Surface::Browser, "browser", 5, 6),
        (Surface::Tui, "tui", 7, 8),
        (Surface::Native, "native", 9, 10),
    ] {
        let client = history(Kind::Client, seed, backup);
        let p = Parties {
            gateway: &gateway,
            human: &bob,
            client: &client,
        };
        let t = target(&p, surface);
        let issue = |nonce| Enrollment::issue(t, [nonce; 32], &p, &store).unwrap();
        let first = issue(seed);
        let competing = issue(backup);
        let doc: serde_json::Value = serde_json::from_slice(first.document().unwrap()).unwrap();
        assert_eq!(
            doc.get("enrollment"),
            Some(&serde_json::json!({
                "client_nonce": vec![seed; 32], "client_purpose": "interactive", "gateway_epoch": 0,
                "human": bob.id().as_bytes(), "human_epoch": 0, "surface": label,
            }))
        );
        let finish = |e: Enrollment, store: &mut Host| {
            let human = sign(&e, t.human, 3, Purpose::ClientEnrollment);
            let proof = sign(&e, t.client, seed, Purpose::ClientProof);
            e.finish(t, &p, store, &human, &proof)
        };
        finish(first, &mut store).unwrap();
        assert!(finish(competing, &mut store).is_err());
        assert_eq!(store.rows.last().unwrap().target, t);
        assert!(
            Enrollment::issue(
                Target {
                    surface: Surface::Tui,
                    ..t
                },
                [8; 32],
                &p,
                &store
            )
            .is_err()
        );
    }
    assert_eq!(store.rows.len(), 3);
}

#[test]
fn inviter_or_another_exchange_cannot_approve_for_bob() {
    let gateway = history(Kind::Gateway, 1, 2);
    let bob = history(Kind::Human, 3, 4);
    let client = history(Kind::Client, 5, 6);
    let alice = history(Kind::Human, 7, 8);
    let p = Parties {
        gateway: &gateway,
        human: &bob,
        client: &client,
    };
    let mut store = host(&gateway);
    let t = target(&p, Surface::Browser);
    let issue = |store: &Host| Enrollment::issue(t, [11; 32], &p, store).unwrap();
    for case in 0..11 {
        let e = issue(&store);
        let mut human = sign(&e, t.human, 3, Purpose::ClientEnrollment);
        let mut proof = sign(&e, t.client, 5, Purpose::ClientProof);
        let mut expected = t;
        match case {
            0 => human = sign(&e, alice.id(), 7, Purpose::ClientEnrollment),
            1 => human = sign(&e, t.human, 3, Purpose::InstallationOwner),
            2 => human = sign(&issue(&store), t.human, 3, Purpose::ClientEnrollment),
            3 => proof = sign(&issue(&store), t.client, 5, Purpose::ClientProof),
            4 => expected.surface = Surface::Native,
            5 => expected.human = alice.id(),
            6 => store.frozen = Some(t.human),
            7 => store.frozen = Some(t.gateway),
            8 => store.offline = true,
            9 => expected.client_purpose = ClientPurpose::Automation,
            _ => store.fail_commit = true,
        }
        assert!(
            e.finish(expected, &p, &mut store, &human, &proof).is_err(),
            "case {case}"
        );
        assert!(store.rows.is_empty());
        store = host(&gateway);
    }
}

#[test]
fn even_one_reused_component_or_recovery_key_blocks_registration() {
    let gateway = history(Kind::Gateway, 1, 2);
    let bob = history(Kind::Human, 3, 4);
    let client = history(Kind::Client, 5, 6);
    let mut store = host(&gateway);
    let p = Parties {
        gateway: &gateway,
        human: &bob,
        client: &client,
    };
    let t = target(&p, Surface::Native);
    let first = Enrollment::issue(t, [9; 32], &p, &store).unwrap();
    let human = sign(&first, t.human, 3, Purpose::ClientEnrollment);
    let proof = sign(&first, t.client, 5, Purpose::ClientProof);
    first.finish(t, &p, &mut store, &human, &proof).unwrap();
    for other in [
        history(Kind::Client, 1, 8),
        history(Kind::Client, 7, 4),
        history(Kind::Client, 6, 8),
        history(Kind::Device, 7, 8),
        with_keys(
            Kind::Client,
            SigningPair {
                ml: pair(5).ml,
                ed: pair(7).ed,
            },
            pair(8),
        )
        .0,
        with_keys(
            Kind::Client,
            pair(7),
            SigningPair {
                ml: pair(8).ml,
                ed: pair(5).ed,
            },
        )
        .0,
    ] {
        let next = Parties {
            client: &other,
            ..p
        };
        let expected = target(&next, Surface::Tui);
        assert!(Enrollment::issue(expected, [10; 32], &next, &store).is_err());
    }
    assert_eq!(store.rows.len(), 1);
}
