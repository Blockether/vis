use super::{Pinned, Target, hex, millis};
use std::time::SystemTime;
use vis_contract::identity::{
    LoginChallenge, LoginFinish,
    proof::{
        Action, BeginDevice, Body, DEVICE_BEGIN, DEVICE_FINISH, DeviceApproval, Enrollment,
        LIFETIME, Terms,
    },
};
use vis_crypto::{
    IdentityId,
    genesis::{Genesis, Kind},
    jws::{Context, Invalid, Purpose, SigningPair},
};
use zeroize::Zeroizing;

/// The same bound applies to a record on the wire.
pub const MAX_EVIDENCE: usize = 65536;

/// Decode `[document, identity proof, recovery proof]` and verify all of it.
pub fn verify_genesis(kind: Kind, bytes: &[u8]) -> Result<Genesis, Invalid> {
    if bytes.len() > MAX_EVIDENCE {
        return Err(Invalid);
    }
    let [document, identity, recovery]: [String; 3] =
        serde_json::from_slice(bytes).map_err(|_| Invalid)?;
    let id = IdentityId::from_genesis(document.as_bytes()).map_err(|_| Invalid)?;
    Genesis::verify(
        kind,
        id,
        document.as_bytes(),
        identity.as_bytes(),
        recovery.as_bytes(),
    )
    .map_err(|_| Invalid)
}

/// Accept only timing, nonce and peer epoch metadata from the reply. Rebuild the
/// same signed document the site issues, with every identity and intent pinned.
fn validate_native_document(
    target: Target,
    client_nonce: [u8; 32],
    document: &[u8],
    now_ms: u64,
) -> Result<(), Invalid> {
    #[derive(serde::Deserialize)]
    struct Input {
        enrollment: Enrollment,
        issued_at: u64,
        nonce: [u8; 32],
    }

    if document.len() > 2048 {
        return Err(Invalid);
    }
    let Input {
        enrollment,
        issued_at,
        nonce,
    } = serde_json::from_slice(document).map_err(|_| Invalid)?;
    let expires_at = issued_at
        .checked_add(u64::try_from(LIFETIME.as_millis()).map_err(|_| Invalid)?)
        .ok_or(Invalid)?;
    if !(issued_at..expires_at).contains(&now_ms) {
        return Err(Invalid);
    }
    let terms = target.enrollment(
        client_nonce,
        enrollment.gateway_epoch,
        enrollment.human_epoch,
    );
    let expected = Body {
        action: Action::Enroll,
        client: target.client.as_bytes(),
        terms: Some(Terms::Enrollment(terms)),
        epoch: 0,
        expires_at,
        gateway: target.gateway.as_bytes(),
        issued_at,
        nonce,
    };
    if vis_codec::json::to_vec(&expected).map_err(|_| Invalid)? != document {
        return Err(Invalid);
    }
    Ok(())
}

/// Submit the device proof and return the comparison number, not a login.
pub fn enroll(
    channel: &mut impl Pinned,
    target: Target,
    keys: &SigningPair,
    evidence: &[u8],
    secret: [u8; 32],
) -> Result<String, Invalid> {
    let secret = Zeroizing::new(secret);
    target.validate()?;
    let genesis = verify_genesis(Kind::Client, evidence)?;
    let public = keys.public_keys()?;
    if genesis.id() != target.client
        || genesis.identity().ed.fingerprint() != public.ed.fingerprint()
        || genesis.identity().ml.fingerprint() != public.ml.fingerprint()
    {
        return Err(Invalid);
    }
    let code = Zeroizing::new(hex(secret.as_ref()));
    let mut nonce = [0; 32];
    getrandom::fill(&mut nonce).map_err(|_| Invalid)?;
    let begin = Zeroizing::new(
        vis_codec::json::to_vec(&BeginDevice {
            secret: code.as_str(),
            client: std::str::from_utf8(evidence).map_err(|_| Invalid)?,
            nonce,
        })
        .map_err(|_| Invalid)?,
    );
    let reply = channel.post(DEVICE_BEGIN, None, &begin)?;
    let LoginChallenge { attempt, document } =
        serde_json::from_slice(&reply).map_err(|_| Invalid)?;
    validate_native_document(
        target,
        nonce,
        document.as_bytes(),
        millis(SystemTime::now())?,
    )?;
    let proof = keys.sign(
        Context {
            signer: target.client,
            epoch: 0,
            purpose: Purpose::ClientProof,
        },
        document.as_bytes(),
    )?;
    let finish = vis_codec::json::to_vec(&LoginFinish {
        attempt,
        proof: String::from_utf8(proof).map_err(|_| Invalid)?,
    })
    .map_err(|_| Invalid)?;
    let reply = channel.post(DEVICE_FINISH, None, &finish)?;
    let DeviceApproval { number } = serde_json::from_slice(&reply).map_err(|_| Invalid)?;
    if number.len() != 6 || !number.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(Invalid);
    }
    Ok(number)
}
