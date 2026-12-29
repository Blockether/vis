//! Grants are bearer capabilities. Never persist or log their contents.
use super::Unavailable;
use base64::{Engine, engine::general_purpose::URL_SAFE_NO_PAD};
use ring::{
    aead::{self, Aad, LessSafeKey, Nonce, UnboundKey},
    digest::{SHA256, digest},
    rand::{SecureRandom, SystemRandom},
};
use serde::{Deserialize, Serialize};
use vis_contract::{
    open::or_default,
    push::{ApnsEnvironment, DevicePlatform},
};

const AAD: &[u8] = b"vis-companion-relay/grant/v1";
const PREFIX: &str = "vg1.";
#[derive(Serialize, Deserialize)]
pub(super) struct Grant {
    #[serde(rename = "t")]
    pub token: String,
    #[serde(rename = "p")]
    pub platform: DevicePlatform,
    #[serde(rename = "e", deserialize_with = "or_default")]
    pub environment: ApnsEnvironment,
    #[serde(rename = "x")]
    pub expires: u64,
}

fn key(secret: &str) -> Result<LessSafeKey, Unavailable> {
    let hash = digest(&SHA256, secret.as_bytes());
    UnboundKey::new(&aead::AES_256_GCM, hash.as_ref())
        .map(LessSafeKey::new)
        .map_err(|_| Unavailable)
}

impl Grant {
    pub(super) fn valid(&self) -> bool {
        let token = &self.token;
        match self.platform {
            DevicePlatform::Ios | DevicePlatform::Ipados => {
                (32..=200).contains(&token.len()) && token.bytes().all(|b| b.is_ascii_hexdigit())
            }
            DevicePlatform::Android => {
                (32..=4096).contains(&token.len())
                    && token
                        .bytes()
                        .all(|b| b.is_ascii_alphanumeric() || b"_:.-".contains(&b))
            }
            DevicePlatform::Web => false,
        }
    }
    pub(super) fn fingerprint(&self) -> String {
        let hash = digest(&SHA256, self.token.as_bytes());
        let mut result = String::from("device:");
        for byte in hash.as_ref().iter().take(16) {
            use std::fmt::Write;
            let _written = write!(result, "{byte:02x}");
        }
        result
    }
    pub(super) fn seal(&self, secret: &str) -> Result<String, Unavailable> {
        let mut iv = [0; 12];
        SystemRandom::new().fill(&mut iv).map_err(|_| Unavailable)?;
        let mut body = serde_json::to_vec(self).map_err(|_| Unavailable)?;
        key(secret)?
            .seal_in_place_append_tag(Nonce::assume_unique_for_key(iv), Aad::from(AAD), &mut body)
            .map_err(|_| Unavailable)?;
        let packed = [iv.as_slice(), &body].concat();
        Ok(format!("{PREFIX}{}", URL_SAFE_NO_PAD.encode(packed)))
    }
    pub(super) fn open(token: &str, secrets: &[&str], now: u64) -> Option<Self> {
        let packed = URL_SAFE_NO_PAD.decode(token.strip_prefix(PREFIX)?).ok()?;
        let (iv, cipher) = packed.split_first_chunk::<12>()?;
        for secret in secrets {
            let mut buf = cipher.to_vec();
            let Ok(bytes) = key(secret).ok()?.open_in_place(
                Nonce::assume_unique_for_key(*iv),
                Aad::from(AAD),
                &mut buf,
            ) else {
                continue;
            };
            let grant: Self = serde_json::from_slice(bytes).ok()?;
            return (grant.expires > now && grant.valid()).then_some(grant);
        }
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn rotation_expiry_and_tampering() {
        let grant = Grant {
            token: "a".repeat(64),
            platform: DevicePlatform::Ios,
            environment: ApnsEnvironment::Sandbox,
            expires: 500,
        };
        let sealed = grant.seal("first").unwrap();
        assert_ne!(sealed, grant.seal("first").unwrap());
        assert!(Grant::open(&sealed, &["second"], 0).is_none());
        assert!(Grant::open(&sealed, &["second", "first"], 499).is_some());
        assert!(Grant::open(&sealed, &["first"], 500).is_none());
        let mut altered = sealed;
        altered.replace_range(15..17, "!?");
        assert!(Grant::open(&altered, &["first"], 0).is_none());
    }
}
