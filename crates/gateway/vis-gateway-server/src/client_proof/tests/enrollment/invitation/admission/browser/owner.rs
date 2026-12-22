//! The supervisor activates a fresh owner before creating the admission ledger.
//! Only the owner's browser holds the signing keys.
use super::*;

pub(super) struct Owner {
    pub evidence: [String; 2],
    pub registration: Registration,
}

pub(super) fn activate(transport: &transport::Transport, input: &mut impl Write) -> Owner {
    let gateway = history(Kind::Gateway, 1, 2);
    let mut live = host(&gateway);
    let first = transport::ticket();
    let next = transport::ticket();
    writeln!(input, "{}", json!([gateway.id().as_bytes(), 0, first])).unwrap();
    let (keys, parties, challenge, target) = transport.post(&first, |body| {
        let (human, client, nonce): (String, String, Head) = serde_json::from_slice(body).unwrap();
        let restore =
            |raw, kind| History::restore(process::verified(raw, kind), [], &live).unwrap();
        let people = (restore(&human, Kind::Human), restore(&client, Kind::Client));
        let p = Parties {
            gateway: &gateway,
            human: &people.0,
            client: &people.1,
        };
        let t = target(&p, Surface::Browser);
        let challenge = Enrollment::issue(t, nonce, &p, &live).unwrap();
        let reply = json!([
            std::str::from_utf8(challenge.document().unwrap()).unwrap(),
            next
        ]);
        (([human, client], people, challenge, t), Some(reply))
    });
    let p = Parties {
        gateway: &gateway,
        human: &parties.0,
        client: &parties.1,
    };
    transport.post(&next, |body| {
        let (human, client): (String, String) = serde_json::from_slice(body).unwrap();
        challenge
            .finish(target, &p, &mut live, human.as_bytes(), client.as_bytes())
            .unwrap();
        ((), Some(json!(["ok", null])))
    });
    Owner {
        evidence: keys,
        registration: live.rows.pop().unwrap(),
    }
}
