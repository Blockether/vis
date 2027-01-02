use super::*;
use vis_contract::identity::proof::{BeginDevice, DEVICE_BEGIN, DEVICE_FINISH, DeviceApproval};
use vis_crypto::{Algorithm, Material, SecretSeed, genesis::Kind};

fn pair(seed: u8) -> SigningPair {
    SigningPair {
        ml: SecretSeed::import(Algorithm::MlDsa65, Material::Seed, vec![seed; 32]).unwrap(),
        ed: SecretSeed::import(Algorithm::Ed25519, Material::Seed, vec![!seed; 32]).unwrap(),
    }
}

struct Fixture {
    keys: SigningPair,
    evidence: Vec<u8>,
    target: Target,
}

impl Fixture {
    fn new() -> Self {
        use vis_crypto::genesis::body;

        let keys = pair(19);
        let recovery = pair(40);
        let document = body(
            Kind::Client,
            &keys.public_keys().unwrap(),
            &recovery.public_keys().unwrap(),
        )
        .unwrap();
        let client = IdentityId::from_genesis(&document).unwrap();
        let sign = |pair: &SigningPair, purpose| {
            pair.sign(
                Context {
                    signer: client,
                    epoch: 0,
                    purpose,
                },
                &document,
            )
            .unwrap()
        };
        let evidence = vis_codec::json::to_vec(
            &[
                document.as_slice(),
                &sign(&keys, Purpose::Genesis),
                &sign(&recovery, Purpose::GenesisRecovery),
            ]
            .map(|bytes| std::str::from_utf8(bytes).unwrap()),
        )
        .unwrap();
        Self {
            keys,
            evidence,
            target: Target {
                gateway: IdentityId::from_digest([61; 32]),
                human: IdentityId::from_digest([62; 32]),
                client,
                surface: Surface::Native,
                client_purpose: ClientPurpose::Interactive,
            },
        }
    }
}

type Change = fn(&mut Body<'_>, &mut Target, &mut [u8; 32]);

struct Exchange<'a> {
    fixture: &'a Fixture,
    sent: Option<LoginChallenge>,
    finished: bool,
    change: Change,
    number: &'static str,
}

impl Pinned for Exchange<'_> {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, Invalid> {
        assert!(authorization.is_none());
        let fixture = self.fixture;
        match path {
            DEVICE_BEGIN => {
                assert!(self.sent.is_none());
                let BeginDevice::<String> {
                    client,
                    nonce,
                    secret,
                } = serde_json::from_slice(body).unwrap();
                assert_eq!(client.as_bytes(), fixture.evidence);
                assert_eq!(secret, hex(&[44; 32]));
                let issued_at = millis(SystemTime::now()).unwrap();
                let window = u64::try_from(LIFETIME.as_millis()).unwrap();
                let mut document = Body {
                    action: Action::Enroll,
                    client: fixture.target.client.as_bytes(),
                    terms: None,
                    epoch: 0,
                    expires_at: issued_at + window,
                    gateway: fixture.target.gateway.as_bytes(),
                    issued_at,
                    nonce: [32; 32],
                };
                let mut target = fixture.target;
                let mut nonce = nonce;
                (self.change)(&mut document, &mut target, &mut nonce);
                document.terms = Some(Terms::Enrollment(target.enrollment(nonce, 0, 0)));
                let sent = LoginChallenge {
                    attempt: [23; 32],
                    document: vis_codec::json::to_string(&document).unwrap(),
                };
                let response = vis_codec::json::to_vec(&sent).unwrap();
                self.sent = Some(sent);
                Ok(response)
            }
            DEVICE_FINISH => {
                assert!(!self.finished);
                self.finished = true;
                let sent = self.sent.as_ref().unwrap();
                let LoginFinish { attempt, proof } = serde_json::from_slice(body).unwrap();
                assert_eq!(attempt, sent.attempt);
                fixture
                    .keys
                    .public_keys()
                    .unwrap()
                    .verify(
                        Context {
                            signer: fixture.target.client,
                            epoch: 0,
                            purpose: Purpose::ClientProof,
                        },
                        sent.document.as_bytes(),
                        proof.as_bytes(),
                    )
                    .unwrap();
                Ok(vis_codec::json::to_vec(&DeviceApproval {
                    number: self.number.into(),
                })
                .unwrap())
            }
            _ => panic!("Unexpected enrollment operation"),
        }
    }
}

#[test]
fn remote_channel_enrolls_and_checks_the_approval_number() {
    let fixture = Fixture::new();
    for number in ["012345", "12345", "１２３４５６"] {
        let mut channel = Exchange {
            fixture: &fixture,
            sent: None,
            finished: false,
            change: |_, _, _| {},
            number,
        };
        let result = enroll(
            &mut channel,
            fixture.target,
            &fixture.keys,
            &fixture.evidence,
            [44; 32],
        );
        assert_eq!(
            result,
            if number == "012345" {
                Ok(number.into())
            } else {
                Err(Invalid)
            }
        );
        assert!(channel.finished);
    }
}

#[test]
fn remote_channel_never_signs_tampered_enrollment() {
    let fixture = Fixture::new();
    let changes: [Change; 9] = [
        |doc, _, _| doc.gateway = &[7; 32],
        |doc, _, _| doc.client = &[8; 32],
        |_, target, _| target.human = IdentityId::from_digest([9; 32]),
        |_, _, nonce| nonce[0] ^= 1,
        |_, target, _| target.client_purpose = ClientPurpose::Automation,
        |_, target, _| target.surface = Surface::Browser,
        |doc, _, _| doc.epoch = 1,
        |doc, _, _| doc.expires_at += 1,
        |doc, _, _| {
            let window = u64::try_from(LIFETIME.as_millis()).unwrap();
            doc.issued_at -= window;
            doc.expires_at -= window;
        },
    ];
    for change in changes {
        let mut channel = Exchange {
            fixture: &fixture,
            sent: None,
            finished: false,
            change,
            number: "012345",
        };
        assert_eq!(
            enroll(
                &mut channel,
                fixture.target,
                &fixture.keys,
                &fixture.evidence,
                [44; 32]
            ),
            Err(Invalid)
        );
        assert!(channel.sent.is_some());
        assert!(!channel.finished);
    }
}

#[test]
fn remote_channel_rejects_mismatched_evidence_before_posting() {
    let fixture = Fixture::new();
    let wrong_keys = pair(50);
    let mut channel = Exchange {
        fixture: &fixture,
        sent: None,
        finished: false,
        change: |_, _, _| {},
        number: "012345",
    };
    assert_eq!(
        enroll(
            &mut channel,
            fixture.target,
            &wrong_keys,
            &fixture.evidence,
            [44; 32]
        ),
        Err(Invalid)
    );
    assert!(channel.sent.is_none());
}

struct SessionChannel {
    target: Target,
    generation: u64,
    ticket: Option<String>,
    lose_finish: bool,
}

impl SessionChannel {
    fn new(target: Target) -> Self {
        Self {
            target,
            generation: 1,
            ticket: None,
            lose_finish: false,
        }
    }
}

impl Pinned for SessionChannel {
    fn post(
        &mut self,
        path: &'static str,
        authorization: Option<&str>,
        body: &[u8],
    ) -> Result<Vec<u8>, Invalid> {
        if path == LOGIN_FINISH_PATH {
            assert!(authorization.is_none());
            let response: LoginFinish = serde_json::from_slice(body).unwrap();
            assert_eq!(response.attempt, [17; 32]);
            self.generation += 1;
            if self.lose_finish {
                return Err(Invalid);
            }
            let ticket = format!("{:0128x}", self.generation);
            self.ticket = Some(format!(
                "Vis-Identity {}.{ticket}",
                hex(self.target.client.as_bytes())
            ));
            return Ok(vis_codec::json::to_vec(&LoginResult {
                ticket: ticket.try_into().unwrap(),
            })
            .unwrap());
        }
        assert_eq!(authorization, self.ticket.as_deref());
        match path {
            LOGIN_BEGIN_PATH => {
                let begin: LoginBegin = serde_json::from_slice(body).unwrap();
                assert_eq!(&begin.client, self.target.client.as_bytes());
            }
            LOGIN_RENEW_PATH => assert!(authorization.is_some()),
            LOGOUT_PATH => return Ok(br#"{"closed":true}"#.to_vec()),
            _ => panic!("Unexpected session operation"),
        }
        let issued_at = millis(SystemTime::now()).unwrap();
        let document = Body {
            action: Action::Authenticate,
            client: self.target.client.as_bytes(),
            epoch: 0,
            gateway: self.target.gateway.as_bytes(),
            issued_at,
            expires_at: issued_at + 60_000,
            nonce: [7; 32],
            terms: Some(Terms::Credential(Credential {
                client_purpose: self.target.client_purpose,
                epochs: [0; 3],
                generation: self.generation,
                human: *self.target.human.as_bytes(),
                refresh: path == LOGIN_RENEW_PATH,
                surface: self.target.surface,
            })),
        };
        Ok(vis_codec::json::to_vec(&LoginChallenge {
            attempt: [17; 32],
            document: vis_codec::json::to_string(&document).unwrap(),
        })
        .unwrap())
    }
}

#[test]
fn rotation_and_logout_retire_previous_access() {
    let Fixture { keys, target, .. } = Fixture::new();
    let mut client =
        NativeClient::login(SessionChannel::new(target), target, [0; 3], &keys).unwrap();
    assert_eq!(client.generation(), Ok(2));
    client.renew().unwrap();
    assert_eq!(client.generation(), Ok(3));
    client.logout().unwrap();
    assert!(client.authorization().is_err());
    assert!(client.renew().is_err());
}

#[test]
fn rejected_challenge_or_lost_reply_ends_the_session() {
    let Fixture { keys, target, .. } = Fixture::new();
    let changes: [fn(&mut SessionChannel); 5] = [
        |c| c.target.gateway = IdentityId::from_digest([3; 32]),
        |c| c.target.human = IdentityId::from_digest([4; 32]),
        |c| c.target.surface = Surface::Browser,
        |c| c.generation += 1,
        |c| c.lose_finish = true,
    ];
    for change in changes {
        let mut client =
            NativeClient::login(SessionChannel::new(target), target, [0; 3], &keys).unwrap();
        change(&mut client.channel);
        let initial = client.channel.generation;
        assert!(client.renew().is_err());
        assert_eq!(
            client.channel.generation,
            initial + u64::from(client.channel.lose_finish)
        );
        assert!(client.authorization().is_err());
        assert!(client.renew().is_err());
    }
}
