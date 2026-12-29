//! Shared native push credential and bounded response helpers.
use super::web::url64;
use ring::{digest, rand, signature};
use serde::{Serialize, de::DeserializeOwned};
use serde_json::Value;
use std::{
    fs,
    future::poll_fn,
    path::{Path, PathBuf},
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};
use vis_codec::base64::base64_decode;
use vis_codec::lock::Lock;
use vis_contract::foreign;
use vis_llm_providers::ports::{BoxFuture, HttpPort, HttpRequest};

/// The known keys of a credential file or of an answer. Other JSON gives the default.
pub(super) fn known<T: DeserializeOwned + Default>(json: &[u8]) -> T {
    let value = serde_json::from_slice::<Value>(json);
    value.map(foreign::view).unwrap_or_default()
}

pub(super) fn discover(dir: &Path, extension: &str) -> Option<PathBuf> {
    fs::read_dir(dir)
        .ok()?
        .filter_map(Result::ok)
        .map(|entry| entry.path())
        .filter(|p| p.extension().and_then(|s| s.to_str()) == Some(extension) && p.is_file())
        .min()
}

pub(super) fn pem(text: &str) -> Option<Vec<u8>> {
    let body = text
        .trim()
        .strip_prefix("-----BEGIN PRIVATE KEY-----")?
        .strip_suffix("-----END PRIVATE KEY-----")?;
    base64_decode(&body.split_ascii_whitespace().collect::<String>())
}

pub(super) const ES256: &signature::EcdsaSigningAlgorithm =
    &signature::ECDSA_P256_SHA256_FIXED_SIGNING;

pub(super) enum JwtKey<'a> {
    Es256(&'a signature::EcdsaKeyPair),
    Rs256(&'a signature::RsaKeyPair),
}

/// Apple wants the key id, and the others the type.
#[derive(Default, Serialize)]
pub(super) struct JwtHeader<'a> {
    pub alg: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub kid: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub typ: Option<&'static str>,
}

pub(super) fn jwt(
    rng: &rand::SystemRandom,
    header: &JwtHeader<'_>,
    claims: &impl Serialize,
    key: JwtKey<'_>,
) -> Option<String> {
    let mut input = format!(
        "{}.{}",
        url64(&vis_codec::json::to_vec(header).ok()?),
        url64(&vis_codec::json::to_vec(claims).ok()?)
    );
    let data = input.as_bytes();
    let encoded = match key {
        JwtKey::Es256(key) => url64(key.sign(rng, data).ok()?.as_ref()),
        JwtKey::Rs256(key) => {
            let mut sig = vec![0; key.public().modulus_len()];
            key.sign(&signature::RSA_PKCS1_SHA256, rng, data, &mut sig)
                .ok()?;
            url64(&sig)
        }
    };
    input.push('.');
    input.push_str(&encoded);
    Some(input)
}

pub(super) fn now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs()
}

#[derive(Default)]
pub(super) struct Token(Lock<Option<(digest::Digest, Instant, String)>>);

impl Token {
    pub(super) fn get(&self, stamp: digest::Digest) -> Option<String> {
        let cache = self.0.lock();
        let (key, expiry, token) = cache.as_ref()?;
        (key.as_ref() == stamp.as_ref() && Instant::now() < *expiry).then(|| token.clone())
    }

    pub(super) fn put(&self, stamp: digest::Digest, lifetime: u64, token: &str) {
        self.0.replace(Some((
            stamp,
            Instant::now() + Duration::from_secs(lifetime),
            token.into(),
        )));
    }
}

pub(super) fn stamp(values: &[&str]) -> digest::Digest {
    let mut hash = digest::Context::new(&digest::SHA256);
    for value in values {
        hash.update(&value.len().to_le_bytes());
        hash.update(value.as_bytes());
    }
    hash.finish()
}

pub(super) fn request<T: DeserializeOwned + Default + Send + 'static>(
    http: &dyn HttpPort,
    req: HttpRequest,
) -> BoxFuture<'_, Option<(u16, T)>> {
    Box::pin(async move {
        tokio::time::timeout(Duration::from_secs(15), async {
            let mut response = http.send(req).await.ok()?;
            let mut bytes = Vec::new();
            while let Some(Ok(chunk)) = poll_fn(|cx| response.chunks.as_mut().poll_chunk(cx)).await
            {
                if bytes.len() + chunk.len() > 16_384 {
                    response.abort.abort();
                    break;
                }
                bytes.extend(chunk);
            }
            Some((response.status, known(&bytes)))
        })
        .await
        .ok()
        .flatten()
    })
}
