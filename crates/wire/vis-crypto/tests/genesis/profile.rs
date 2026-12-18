use super::{Kind, history::start_for, pair};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde_json::{Value, json};
use vis_crypto::{
    genesis::profile::View,
    jws::{Context, Purpose},
};

const VIEW: View<'static> = View {
    id: [7; 32],
    revision: 1,
    name: Some("Łukasz"),
};

#[test]
fn separate_views_bind_subject_name_and_revision_without_changing_identity() {
    let keys = pair(1, 2);
    for kind in [Kind::Human, Kind::Gateway, Kind::Device] {
        let (h, j) = start_for(kind);
        let id = h.id();
        let wire = VIEW.sign(&h, &j, &keys).unwrap();
        VIEW.verify(&h, &j, &wire).unwrap();
        let other = View {
            id: [8; 32],
            name: Some("L"),
            ..VIEW
        };
        let second = other.sign(&h, &j, &keys).unwrap();
        let renamed = View {
            revision: 2,
            name: Some("Nowa nazwa"),
            ..VIEW
        };
        let cleared = View {
            revision: 3,
            name: None,
            ..VIEW
        };
        for changed in [
            View {
                id: other.id,
                ..VIEW
            },
            View {
                name: other.name,
                ..VIEW
            },
            View {
                revision: 2,
                ..VIEW
            },
            renamed,
            cleared,
        ] {
            assert!(changed.verify(&h, &j, &wire).is_err());
            let new = changed.sign(&h, &j, &keys).unwrap();
            changed.verify(&h, &j, &new).unwrap();
        }
        other.verify(&h, &j, &second).unwrap();
        assert_eq!(h.id(), id);
    }
}

#[test]
fn only_the_current_identity_can_sign() {
    let (mut h, mut j) = start_for(Kind::Human);
    let keys = pair(1, 2);
    let wire = VIEW.sign(&h, &j, &keys).unwrap();
    let (other, store) = start_for(Kind::Device);
    assert!(VIEW.verify(&other, &store, &wire).is_err());
    assert!(VIEW.verify(&h, &store, &wire).is_err());
    for wrong in [pair(3, 4), pair(1, 4), pair(3, 2)] {
        assert!(VIEW.sign(&h, &j, &wrong).is_err());
    }
    let next = pair(5, 6);
    let change = h.sign(&j, &keys, &next, None).unwrap();
    h.apply(&mut j, &change).unwrap();
    assert!(VIEW.verify(&h, &j, &wire).is_err());
    assert!(VIEW.sign(&h, &j, &keys).is_err());
    let current = VIEW.sign(&h, &j, &next).unwrap();
    VIEW.verify(&h, &j, &current).unwrap();
    let (client, store) = start_for(Kind::Client);
    assert!(VIEW.sign(&client, &store, &keys).is_err());
}

#[test]
fn signed_extra_fields_and_wrong_domains_are_not_profiles() {
    let (h, j) = start_for(Kind::Human);
    let keys = pair(1, 2);
    let wire = VIEW.sign(&h, &j, &keys).unwrap();
    let env: Value = serde_json::from_slice(&wire).unwrap();
    let bytes = Url::decode_vec(env["payload"].as_str().unwrap()).unwrap();
    let ctx = Context {
        signer: h.id(),
        epoch: 0,
        purpose: Purpose::Profile,
    };
    for field in ["alias", "private", "role"] {
        let mut data: Value = serde_json::from_slice(&bytes).unwrap();
        data[field] = json!("owner");
        let doc = vis_crypto::canonicalize(&serde_json::to_vec(&data).unwrap()).unwrap();
        let forged = keys.sign(ctx, &doc).unwrap();
        assert!(VIEW.verify(&h, &j, &forged).is_err());
    }
    let grant = Context {
        purpose: Purpose::Delegation,
        ..ctx
    };
    assert!(
        VIEW.verify(&h, &j, &keys.sign(grant, &bytes).unwrap())
            .is_err()
    );
    assert!(
        h.active(&j)
            .unwrap()
            .1
            .verify(grant, &bytes, &wire)
            .is_err()
    );
    for index in 0..2 {
        let mut missing = env.clone();
        missing["signatures"].as_array_mut().unwrap().remove(index);
        assert!(
            VIEW.verify(&h, &j, &serde_json::to_vec(&missing).unwrap())
                .is_err()
        );
    }
    for name in ["", "  ", "x\ny", &"a".repeat(257)] {
        assert!(
            View {
                name: Some(name),
                ..VIEW
            }
            .sign(&h, &j, &keys)
            .is_err()
        );
    }
    for revision in [0, 1 << 53] {
        assert!(View { revision, ..VIEW }.sign(&h, &j, &keys).is_err());
    }
}
