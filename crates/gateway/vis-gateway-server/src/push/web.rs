//! Gateway-owned VAPID identity and one-record Web Push delivery.
use super::mobile::{self, ES256};
use hyper::Uri;
use ring::{aead, agreement, hmac, rand, signature};
use serde::{Deserialize, Serialize};
use std::{
    fs,
    io::{self, Read},
    path::Path,
    time::Duration,
};
use vis_contract::{
    base64::{base64_decode, base64_encode},
    env::Var,
    push::{PushSetting, PushSource, WebPushStatus},
};
use vis_gateway_core::devices::{Alert, AlertData, Verdict};
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::{Header, Headers, HttpRequest, Method, PortError};

const SUBJECT: &str = "mailto:vis@localhost";
const BEGIN: &str = "-----BEGIN PRIVATE KEY-----\n";
const END: &str = "-----END PRIVATE KEY-----";
const SPKI: &[u8] = b"\x30\x59\x30\x13\x06\x07\x2a\x86\x48\xce\x3d\x02\x01\x06\x08\x2a\x86\x48\xce\x3d\x03\x01\x07\x03\x42\x00";
const BARE_PKCS8: &[u8] = b"\x30\x41\x02\x01\x00\x30\x13\x06\x07\x2a\x86\x48\xce\x3d\x02\x01\x06\x08\x2a\x86\x48\xce\x3d\x03\x01\x07\x04\x27\x30\x25\x02\x01\x01\x04\x20";
const MAX_PAYLOAD: usize = 4079;
const RECORD_SIZE: u32 = 4096;

pub(super) fn url64(bytes: &[u8]) -> String {
    base64_encode(bytes)
        .trim_end_matches('=')
        .replace('+', "-")
        .replace('/', "_")
}

fn decode_url64(text: &str, len: usize) -> Option<Vec<u8>> {
    let text = text.trim();
    if text.len() > len.div_ceil(3) * 4 || text.contains(['+', '/']) {
        return None;
    }
    let decoded = base64_decode(&text.replace('-', "+").replace('_', "/"))?;
    (decoded.len() == len).then_some(decoded)
}

fn read_small(path: &Path) -> io::Result<Vec<u8>> {
    // Reject links and special files before reading key data.
    if !fs::symlink_metadata(path)?.is_file() {
        return Err(io::Error::other("Invalid VAPID key file"));
    }
    let mut options = fs::OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt as _;
        options.custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK);
    }
    let file = options.open(path)?;
    if !file.metadata()?.is_file() {
        return Err(io::Error::other("Invalid VAPID key file"));
    }
    let mut bytes = Vec::new();
    file.take(1024).read_to_end(&mut bytes)?;
    Ok(bytes)
}

fn identity(home: &Path, rng: &rand::SystemRandom) -> Option<signature::EcdsaKeyPair> {
    use signature::KeyPair as _;
    let dir = home.join("web-push");
    fs::create_dir_all(&dir).ok()?;
    if !fs::symlink_metadata(&dir).ok()?.is_dir() {
        return None;
    }
    let private = dir.join("vapid.p8");
    let public = dir.join("vapid.pub");
    let load = |bytes: Vec<u8>| {
        let pem = std::str::from_utf8(&bytes)
            .ok()?
            .trim_end()
            .strip_prefix(BEGIN)?;
        let pem = pem
            .strip_suffix(END)?
            .split_ascii_whitespace()
            .collect::<String>();
        let der = base64_decode(&pem)?;
        let key = signature::EcdsaKeyPair::from_pkcs8(ES256, &der, rng);
        if let Ok(key) = key {
            return Some(key);
        }
        // A stored key may keep the public point only in the separate SPKI file.
        let scalar = der.strip_prefix(BARE_PKCS8).filter(|b| b.len() == 32)?;
        let public = read_small(&public).ok()?;
        signature::EcdsaKeyPair::from_private_key_and_public_key(
            ES256,
            scalar,
            public.strip_prefix(SPKI)?,
            rng,
        )
        .ok()
    };
    match read_small(&private) {
        Ok(bytes) => return load(bytes),
        Err(error) if error.kind() == io::ErrorKind::NotFound => {}
        Err(_) => return None,
    }
    let _lock = crate::discovery::try_lock(&dir.join("vapid.lock")).ok()??;
    match read_small(&private) {
        Ok(bytes) => return load(bytes),
        Err(error) if error.kind() == io::ErrorKind::NotFound => {}
        Err(_) => return None,
    }
    let der = signature::EcdsaKeyPair::generate_pkcs8(ES256, rng).ok()?;
    let key = signature::EcdsaKeyPair::from_pkcs8(ES256, der.as_ref(), rng).ok()?;
    let mut pem = String::from(BEGIN);
    for line in base64_encode(der.as_ref()).as_bytes().chunks(64) {
        pem.push_str(std::str::from_utf8(line).ok()?);
        pem.push('\n');
    }
    pem.push_str(END);
    pem.push('\n');
    crate::discovery::write_atomic(&public, &[SPKI, key.public_key().as_ref()].concat()).ok()?;
    crate::discovery::write_atomic(&private, pem.as_bytes()).ok()?;
    Some(key)
}

fn subject() -> String {
    Var::WebPushSubject.text().unwrap_or_else(|| SUBJECT.into())
}

fn valid_subject(subject: &str) -> bool {
    subject.starts_with("mailto:") || subject.starts_with("https://")
}

pub(crate) fn status(home: &Path) -> WebPushStatus {
    use signature::KeyPair as _;
    let key = identity(home, &rand::SystemRandom::new());
    let subject = subject();
    let valid = valid_subject(&subject);
    let missing = [
        (key.is_none(), PushSetting::VapidKey),
        (!valid, PushSetting::Subject),
    ]
    .into_iter()
    .filter(|(absent, _)| *absent)
    .map(|(_, setting)| setting)
    .collect();
    WebPushStatus {
        is_available: key.is_some() && valid,
        application_server_key: key.as_ref().map(|k| url64(k.public_key().as_ref())),
        subject,
        source: key.is_some().then_some(PushSource::Generated),
        missing,
    }
}

/// `PushSubscription` of a browser.
#[derive(Deserialize)]
struct Registration {
    endpoint: String,
    keys: Keys,
}

#[derive(Deserialize)]
struct Keys {
    p256dh: String,
    auth: String,
}

/// What the service worker of the Companion shows.
#[derive(Serialize)]
struct Notice<'a> {
    title: &'a str,
    body: &'a str,
    data: &'a AlertData,
    /// A later notice with the same tag replaces this one.
    #[serde(skip_serializing_if = "Option::is_none")]
    tag: Option<String>,
}

struct Subscription {
    endpoint: Uri,
    public: Vec<u8>,
    auth: Vec<u8>,
}

fn subscription(token: &str) -> Option<Subscription> {
    let given: Registration = serde_json::from_str(token).ok()?;
    let endpoint: Uri = given.endpoint.trim().parse().ok()?;
    if endpoint.scheme_str() != Some("https")
        || endpoint.authority()?.as_str().contains(['@', '%'])
        || given.endpoint.contains('#')
    {
        return None;
    }
    let public = decode_url64(&given.keys.p256dh, 65)?;
    let auth = decode_url64(&given.keys.auth, 16)?;
    (public.first() == Some(&4)).then_some(Subscription {
        endpoint,
        public,
        auth,
    })
}

fn expand(key: &hmac::Key, info: &[&[u8]]) -> hmac::Tag {
    let mut ctx = hmac::Context::with_key(key);
    for part in info {
        ctx.update(part);
    }
    ctx.update(&[1]);
    ctx.sign()
}

fn content_keys(
    target: &Subscription,
    server: &[u8],
    shared: &[u8],
    salt: &[u8],
) -> (hmac::Tag, hmac::Tag) {
    let auth = hmac::Key::new(hmac::HMAC_SHA256, &target.auth);
    let prk = hmac::Key::new(hmac::HMAC_SHA256, hmac::sign(&auth, shared).as_ref());
    let ikm = expand(&prk, &[b"WebPush: info\0", &target.public, server]);
    let salt = hmac::Key::new(hmac::HMAC_SHA256, salt);
    let key = hmac::Key::new(hmac::HMAC_SHA256, hmac::sign(&salt, ikm.as_ref()).as_ref());
    (
        expand(&key, &[b"Content-Encoding: aes128gcm\0"]),
        expand(&key, &[b"Content-Encoding: nonce\0"]),
    )
}

// RFC 8188 and RFC 8291: a fresh key and salt, one final record, no padding.
fn encrypt(
    rng: &rand::SystemRandom,
    target: &Subscription,
    payload: &[u8],
) -> Result<Vec<u8>, ring::error::Unspecified> {
    use rand::SecureRandom as _;
    let secret = agreement::EphemeralPrivateKey::generate(&agreement::ECDH_P256, rng)?;
    let server = secret.compute_public_key()?;
    let client = agreement::UnparsedPublicKey::new(&agreement::ECDH_P256, &target.public);
    let mut salt = [0; 16];
    rng.fill(&mut salt)?;
    let (cek, nonce) = agreement::agree_ephemeral(secret, &client, |shared| {
        content_keys(target, server.as_ref(), shared, &salt)
    })?;
    let nonce = nonce.as_ref().get(..12).ok_or(ring::error::Unspecified)?;
    let nonce = aead::Nonce::try_assume_unique_for_key(nonce)?;
    let cek = cek.as_ref().get(..16).ok_or(ring::error::Unspecified)?;
    let key = aead::LessSafeKey::new(aead::UnboundKey::new(&aead::AES_128_GCM, cek)?);
    let mut result = Vec::with_capacity(payload.len() + 103);
    result.extend_from_slice(&salt);
    result.extend_from_slice(&RECORD_SIZE.to_be_bytes());
    result.push(65);
    result.extend_from_slice(server.as_ref());
    let start = result.len();
    result.extend_from_slice(payload);
    result.push(2);
    let record = result.get_mut(start..).ok_or(ring::error::Unspecified)?;
    let tag = key.seal_in_place_separate_tag(nonce, aead::Aad::empty(), record)?;
    result.extend_from_slice(tag.as_ref());
    Ok(result)
}

#[derive(Serialize)]
struct Claims<'a> {
    aud: &'a str,
    exp: u64,
    sub: &'a str,
}

fn authorization(
    rng: &rand::SystemRandom,
    key: &signature::EcdsaKeyPair,
    endpoint: &Uri,
    subject: &str,
    now: u64,
) -> Option<String> {
    use signature::KeyPair as _;
    let audience = format!("https://{}", endpoint.host()?.to_ascii_lowercase());
    let claims = Claims {
        aud: &audience,
        exp: now + 43_200,
        sub: subject,
    };
    let token = mobile::jwt(
        rng,
        &mobile::JwtHeader {
            alg: "ES256",
            kid: None,
            typ: Some("JWT"),
        },
        &claims,
        mobile::JwtKey::Es256(key),
    )?;
    Some(format!(
        "vapid t={token}, k={}",
        url64(key.public_key().as_ref())
    ))
}

fn request(home: &Path, token: &str, alert: &Alert) -> Result<HttpRequest, Verdict> {
    let result = |status, reason: &str| Verdict {
        status,
        reason: reason.into(),
        ..Verdict::default()
    };
    let subject = subject();
    let rng = rand::SystemRandom::new();
    let key = identity(home, &rng)
        .filter(|_| valid_subject(&subject))
        .ok_or_else(|| result(0, "not-configured"))?;
    let target = subscription(token).ok_or_else(|| result(400, "invalid-subscription"))?;
    let tag = if let AlertData::AutomationRun { run_id, .. } = &alert.data {
        Some(format!("automation:{run_id}"))
    } else {
        None
    };
    let payload = crate::json_text(&Notice {
        title: &alert.title,
        body: &alert.body,
        data: &alert.data,
        tag,
    });
    if payload.len() > MAX_PAYLOAD {
        return Err(result(413, "payload-too-large"));
    }
    let body = encrypt(&rng, &target, payload.as_bytes())
        .map_err(|_| result(400, "invalid-subscription"))?;
    let now = mobile::now();
    let authorization = authorization(&rng, &key, &target.endpoint, &subject, now)
        .ok_or_else(|| result(0, "not-configured"))?;
    Ok(HttpRequest {
        method: Method::Post,
        url: target.endpoint.to_string(),
        headers: Headers::from([
            (Header::Authorization, authorization.into()),
            (Header::Ttl, "86400".into()),
            (Header::ContentEncoding, "aes128gcm".into()),
            (Header::ContentType, "application/octet-stream".into()),
        ]),
        body,
    })
}

pub(super) async fn send(http: &NativeHttp, home: &Path, token: &str, alert: &Alert) -> Verdict {
    let req = match request(home, token, alert) {
        Ok(req) => req,
        Err(verdict) => return verdict,
    };
    match tokio::time::timeout(Duration::from_secs(15), http.send_public_https_status(req)).await {
        Ok(Ok(status)) => Verdict {
            status,
            evict: matches!(status, 404 | 410),
            ..Verdict::default()
        },
        Ok(Err(PortError::Unavailable)) => super::failed("endpoint-not-allowed"),
        _ => super::failed("transport-error"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use ring::hkdf;
    use serde_json::json;
    use signature::KeyPair as _;

    #[test]
    fn vapid_key_survives_reload_and_signs_the_service_origin() {
        let rng = rand::SystemRandom::new();
        use vis_gateway_core::ports::Random as _;
        let id = crate::server::NativeRandom.uuid().unwrap();
        let home = std::env::temp_dir().join(format!("vis-vapid-{id}"));
        let key = identity(&home, &rng);
        let second = identity(&home, &rng);
        fs::remove_dir_all(&home).unwrap();
        let key = key.unwrap();
        let second = second.unwrap();
        assert_eq!(key.public_key().as_ref(), second.public_key().as_ref());
        let header = authorization(
            &rng,
            &key,
            &"https://PUSH.example:443/path?token=x".parse().unwrap(),
            SUBJECT,
            200_000,
        )
        .unwrap();
        let (token, public) = header
            .strip_prefix("vapid t=")
            .unwrap()
            .split_once(", k=")
            .unwrap();
        let (message, sig) = token.rsplit_once('.').unwrap();
        let claims = message.split_once('.').unwrap().1;
        let bytes = base64_decode(&claims.replace('-', "+").replace('_', "/")).unwrap();
        assert_eq!(
            serde_json::from_slice::<serde_json::Value>(&bytes).unwrap(),
            json!({
                "aud":"https://push.example", "sub":SUBJECT, "exp":243_200,
            })
        );
        signature::UnparsedPublicKey::new(
            &signature::ECDSA_P256_SHA256_FIXED,
            decode_url64(public, 65).unwrap(),
        )
        .verify(message.as_bytes(), &decode_url64(sig, 64).unwrap())
        .unwrap();
    }

    struct Len(usize);

    impl hkdf::KeyType for Len {
        fn len(&self) -> usize {
            self.0
        }
    }

    fn derived<const N: usize>(key: &hkdf::Prk, info: &[&[u8]]) -> [u8; N] {
        let mut bytes = [0; N];
        key.expand(info, Len(N)).unwrap().fill(&mut bytes).unwrap();
        bytes
    }

    #[test]
    fn subscription_opens_the_one_record_as_a_browser() {
        let rng = rand::SystemRandom::new();
        let client = agreement::EphemeralPrivateKey::generate(&agreement::ECDH_P256, &rng).unwrap();
        let public = client.compute_public_key().unwrap();
        let text = json!({"endpoint":"https://push.example/receive","keys":{
            "p256dh":url64(public.as_ref()),"auth":url64(&[5; 16]),
        }})
        .to_string();
        let target = subscription(&text).unwrap();
        let bytes = b"A notification";
        let mut frame = encrypt(&rng, &target, bytes).unwrap();
        assert_eq!(&frame[16..21], &[0, 0, 16, 0, 65]);
        assert_eq!(frame.len(), 86 + bytes.len() + 17);
        let server = agreement::UnparsedPublicKey::new(&agreement::ECDH_P256, &frame[21..86]);
        let (key, nonce) = agreement::agree_ephemeral(client, &server, |shared| {
            let salt = hkdf::Salt::new(hkdf::HKDF_SHA256, &[5; 16]);
            let ikm: [u8; 32] = derived(
                &salt.extract(shared),
                &[b"WebPush: info\0", public.as_ref(), &frame[21..86]],
            );
            let content = hkdf::Salt::new(hkdf::HKDF_SHA256, &frame[..16]).extract(&ikm);
            let key: [u8; 16] = derived(&content, &[b"Content-Encoding: aes128gcm\0"]);
            let nonce = derived(&content, &[b"Content-Encoding: nonce\0"]);
            (key, nonce)
        })
        .unwrap();
        let cipher =
            aead::LessSafeKey::new(aead::UnboundKey::new(&aead::AES_128_GCM, &key).unwrap());
        let record = cipher
            .open_in_place(
                aead::Nonce::assume_unique_for_key(nonce),
                aead::Aad::empty(),
                &mut frame[86..],
            )
            .unwrap();
        assert_eq!(record.split_last(), Some((&2, bytes.as_slice())));
    }
}
