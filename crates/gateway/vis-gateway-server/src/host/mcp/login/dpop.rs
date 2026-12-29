//! DPoP keys and proofs (RFC 9449) and signed client assertions (RFC 7523).

use super::shapes::{Jwk, KeyRow};
use ring::{
    rand::SystemRandom,
    signature::{
        ECDSA_P256_SHA256_FIXED_SIGNING, EcdsaKeyPair, KeyPair, RSA_PKCS1_SHA256, RsaKeyPair,
    },
};
use serde::Serialize;
use vis_contract::base64::{base64_decode, base64_encode};
use vis_gateway_core::mcp::oauth::base64url;

/// A P-256 key that binds tokens. The token file keeps it as Vis does:
/// `{"private_key": <PKCS#8 in base64>, "jwk": {"kty":"EC","crv":"P-256","x":..,"y":..}}`.
pub(super) struct Key {
    pair: EcdsaKeyPair,
    pkcs8: String,
    jwk: Jwk,
}

fn unbase64url(text: &str) -> Option<Vec<u8>> {
    base64_decode(&text.replace('-', "+").replace('_', "/"))
}

fn random_id() -> Option<String> {
    let mut bytes = [0; 16];
    getrandom::fill(&mut bytes).ok()?;
    Some(base64url(&bytes))
}

/// One DER element: its tag, its content and the bytes after it.
fn element(input: &[u8]) -> Option<(u8, &[u8], &[u8])> {
    let (&tag, rest) = input.split_first()?;
    let (&first, rest) = rest.split_first()?;
    let (length, rest) = match first {
        0..=0x7f => (usize::from(first), rest),
        0x81 => {
            let (&n, rest) = rest.split_first()?;
            (usize::from(n), rest)
        }
        0x82 => {
            let (bytes, rest) = rest.split_at_checked(2)?;
            (
                usize::from(u16::from_be_bytes([*bytes.first()?, *bytes.get(1)?])),
                rest,
            )
        }
        _ => return None,
    };
    let (content, rest) = rest.split_at_checked(length)?;
    Some((tag, content, rest))
}

/// The private scalar of an unencrypted PKCS#8 P-256 key. Earlier Vis versions write
/// the key without the public point, which `ring` needs, so the JWK supplies it.
fn p256_scalar(der: &[u8]) -> Option<[u8; 32]> {
    const EC_KEY: &[u8] = &[0x2a, 0x86, 0x48, 0xce, 0x3d, 0x02, 0x01];
    const P256: &[u8] = &[0x2a, 0x86, 0x48, 0xce, 0x3d, 0x03, 0x01, 0x07];
    let (0x30, info, _) = element(der)? else {
        return None;
    };
    let (0x02, _, rest) = element(info)? else {
        return None;
    };
    let (0x30, algorithm, rest) = element(rest)? else {
        return None;
    };
    let (0x06, oid, curve) = element(algorithm)? else {
        return None;
    };
    if oid != EC_KEY || element(curve).is_some_and(|(tag, oid, _)| tag != 0x06 || oid != P256) {
        return None;
    }
    let (0x04, private, _) = element(rest)? else {
        return None;
    };
    let (0x30, key, _) = element(private)? else {
        return None;
    };
    let (0x02, _, rest) = element(key)? else {
        return None;
    };
    let (0x04, scalar, _) = element(rest)? else {
        return None;
    };
    let scalar = match scalar {
        [0, tail @ ..] if scalar.len() > 32 => tail,
        _ => scalar,
    };
    let mut out = [0; 32];
    out.get_mut(32usize.checked_sub(scalar.len())?..)?
        .copy_from_slice(scalar);
    Some(out)
}

fn coordinates(point: &[u8]) -> Option<Jwk> {
    let (x, y) = point.strip_prefix(&[4])?.split_at_checked(32)?;
    (y.len() == 32).then(|| Jwk {
        kty: "EC".into(),
        crv: "P-256".into(),
        x: base64url(x),
        y: base64url(y),
    })
}

/// The header of a proof. It has the public key only.
#[derive(Serialize)]
struct ProofHeader<'a> {
    typ: &'static str,
    alg: &'static str,
    jwk: &'a Jwk,
}

/// What a proof says about its request (RFC 9449 section 4.2).
#[derive(Serialize)]
struct Claims<'a> {
    jti: String,
    htm: &'a str,
    htu: &'a str,
    iat: u64,
    /// The digest of the access token.
    #[serde(skip_serializing_if = "Option::is_none")]
    ath: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    nonce: Option<&'a str>,
}

/// The DER of a PKCS#8 key in base64, with or without the PEM lines.
pub(super) fn pem_der(text: &str) -> Option<Vec<u8>> {
    let body: String = text
        .lines()
        .filter(|line| !line.trim_start().starts_with("-----"))
        .flat_map(str::chars)
        .filter(|c| !c.is_whitespace())
        .collect();
    base64_decode(&body)
}

impl Key {
    pub(super) fn generate() -> Option<Self> {
        let random = SystemRandom::new();
        let document =
            EcdsaKeyPair::generate_pkcs8(&ECDSA_P256_SHA256_FIXED_SIGNING, &random).ok()?;
        let pair =
            EcdsaKeyPair::from_pkcs8(&ECDSA_P256_SHA256_FIXED_SIGNING, document.as_ref(), &random)
                .ok()?;
        let jwk = coordinates(pair.public_key().as_ref())?;
        Some(Self {
            pair,
            pkcs8: base64_encode(document.as_ref()),
            jwk,
        })
    }

    /// The key of the `dpop` object of a token file, of this gateway or of Vis.
    pub(super) fn from_row(row: &KeyRow) -> Option<Self> {
        let jwk = row.jwk.as_ref()?;
        let der = pem_der(&row.private_key)?;
        let random = SystemRandom::new();
        let pair = EcdsaKeyPair::from_pkcs8(&ECDSA_P256_SHA256_FIXED_SIGNING, &der, &random)
            .ok()
            .or_else(|| {
                let x = unbase64url(&jwk.x)?;
                let y = unbase64url(&jwk.y)?;
                let mut point = vec![4];
                point.extend(x);
                point.extend(y);
                EcdsaKeyPair::from_private_key_and_public_key(
                    &ECDSA_P256_SHA256_FIXED_SIGNING,
                    &p256_scalar(&der)?,
                    &point,
                    &random,
                )
                .ok()
            })?;
        let own = coordinates(pair.public_key().as_ref())?;
        (own.x == jwk.x && own.y == jwk.y).then(|| Self {
            pair,
            pkcs8: row.private_key.clone(),
            jwk: own,
        })
    }

    pub(super) fn to_row(&self) -> KeyRow {
        KeyRow {
            private_key: self.pkcs8.clone(),
            jwk: Some(self.jwk.clone()),
        }
    }

    /// The proof for one `method` request to `url`. `token` binds the proof to an
    /// access token (`ath`); `nonce` is the last nonce of that server.
    pub(super) fn proof(
        &self,
        method: &str,
        url: &str,
        token: Option<&str>,
        nonce: Option<&str>,
        now_ms: u64,
    ) -> Option<String> {
        let header = crate::json_text(&ProofHeader {
            typ: "dpop+jwt",
            alg: "ES256",
            jwk: &self.jwk,
        });
        let claims = Claims {
            jti: random_id()?,
            htm: method,
            // Without the query and the fragment (section 4.2).
            htu: url.split(['?', '#']).next()?,
            iat: now_ms / 1000,
            ath: token.map(|token| base64url(&vis_codec::etag::sha256(token.as_bytes()))),
            nonce,
        };
        let input = format!(
            "{}.{}",
            base64url(header.as_bytes()),
            base64url(crate::json_text(&claims).as_bytes())
        );
        let signature = self
            .pair
            .sign(&SystemRandom::new(), input.as_bytes())
            .ok()?;
        Some(format!("{input}.{}", base64url(signature.as_ref())))
    }
}

#[derive(Serialize)]
struct AssertionHeader {
    alg: &'static str,
    typ: &'static str,
}

/// The claims of a client assertion (RFC 7523 section 3).
#[derive(Serialize)]
struct Assertion<'a> {
    iss: &'a str,
    sub: &'a str,
    aud: &'a str,
    jti: String,
    iat: u64,
    exp: u64,
}

/// Why a client assertion cannot be signed. The text completes "MCP server 'x': ".
#[derive(Debug)]
pub(super) enum Refusal {
    NotPkcs8,
    Algorithm {
        configured: String,
        key: &'static str,
    },
    Sign,
}

impl Refusal {
    pub(super) fn text(&self) -> String {
        match self {
            Self::NotPkcs8 => "The private key is not a PKCS#8 key (`BEGIN PRIVATE KEY`).".into(),
            Self::Algorithm { configured, key } => format!(
                "`auth.signing_algorithm` is {configured}, but the private key signs {key}."
            ),
            Self::Sign => "cannot sign the client assertion.".into(),
        }
    }
}

/// The signed JWT that authenticates `client` at the authorization server
/// `issuer` (RFC 7523 section 3). The key selects ES256 or RS256; a configured
/// `algorithm` must name the same one.
pub(super) fn client_assertion(
    client: &str,
    issuer: &str,
    pem: &str,
    algorithm: Option<&str>,
    now_ms: u64,
) -> Result<String, Refusal> {
    let der = pem_der(pem).ok_or(Refusal::NotPkcs8)?;
    let random = SystemRandom::new();
    let ec = EcdsaKeyPair::from_pkcs8(&ECDSA_P256_SHA256_FIXED_SIGNING, &der, &random).ok();
    let rsa = if ec.is_none() {
        Some(RsaKeyPair::from_pkcs8(&der).map_err(|_| Refusal::NotPkcs8)?)
    } else {
        None
    };
    let alg = if ec.is_some() { "ES256" } else { "RS256" };
    if let Some(configured) = algorithm.filter(|value| *value != alg) {
        return Err(Refusal::Algorithm {
            configured: configured.into(),
            key: alg,
        });
    }
    let now = now_ms / 1000;
    let header = crate::json_text(&AssertionHeader { alg, typ: "JWT" });
    let claims = crate::json_text(&Assertion {
        iss: client,
        sub: client,
        aud: issuer,
        jti: random_id().ok_or(Refusal::Sign)?,
        iat: now,
        exp: now.saturating_add(300),
    });
    let input = format!(
        "{}.{}",
        base64url(header.as_bytes()),
        base64url(claims.as_bytes())
    );
    let signature = match (ec, rsa) {
        (Some(pair), _) => pair
            .sign(&random, input.as_bytes())
            .map_err(|_| Refusal::Sign)?
            .as_ref()
            .to_vec(),
        (None, Some(pair)) => {
            let mut out = vec![0; pair.public().modulus_len()];
            pair.sign(&RSA_PKCS1_SHA256, &random, input.as_bytes(), &mut out)
                .map_err(|_| Refusal::Sign)?;
            out
        }
        (None, None) => return Err(Refusal::NotPkcs8),
    };
    Ok(format!("{input}.{}", base64url(&signature)))
}

#[cfg(test)]
pub(super) mod tests {
    use super::*;
    use ring::signature::{ECDSA_P256_SHA256_FIXED, UnparsedPublicKey};
    use serde_json::Value;
    use serde_json::json;

    pub(crate) fn verify(jws: &str, jwk: &Jwk) -> Value {
        let mut parts = jws.split('.');
        let (header, claims, signature) = (
            parts.next().unwrap(),
            parts.next().unwrap(),
            parts.next().unwrap(),
        );
        let mut point = vec![4];
        point.extend(unbase64url(&jwk.x).unwrap());
        point.extend(unbase64url(&jwk.y).unwrap());
        UnparsedPublicKey::new(&ECDSA_P256_SHA256_FIXED, point)
            .verify(
                format!("{header}.{claims}").as_bytes(),
                &unbase64url(signature).unwrap(),
            )
            .unwrap();
        let head: Value = serde_json::from_slice(&unbase64url(header).unwrap()).unwrap();
        assert_eq!(head["typ"], "dpop+jwt");
        assert_eq!(head["alg"], "ES256");
        assert_eq!(head["jwk"], json!(jwk));
        serde_json::from_slice(&unbase64url(claims).unwrap()).unwrap()
    }

    #[test]
    fn a_proof_names_the_request_and_binds_the_token() {
        let key = Key::generate().unwrap();
        let row = key.to_row();
        let again = Key::from_row(&row).unwrap();
        let proof = again
            .proof(
                "POST",
                "https://mcp.example.test/mcp?x=1#f",
                Some("tok"),
                Some("n1"),
                1_700_000_000_123,
            )
            .unwrap();
        let claims = verify(&proof, &key.jwk);
        assert_eq!(claims["htm"], "POST");
        assert_eq!(claims["htu"], "https://mcp.example.test/mcp");
        assert_eq!(claims["iat"], 1_700_000_000);
        assert_eq!(claims["nonce"], "n1");
        assert_eq!(claims["ath"], base64url(&vis_codec::etag::sha256(b"tok")));
        assert!(claims["jti"].as_str().is_some_and(|j| j.len() >= 16));
        let bare = key.proof("GET", "https://a.test/t", None, None, 0).unwrap();
        let claims = verify(&bare, &key.jwk);
        assert!(claims.get("ath").is_none() && claims.get("nonce").is_none());
    }

    /// A key as earlier Vis versions write it: PKCS#8 without the public point.
    #[test]
    fn a_vis_key_without_the_public_point_signs() {
        let key = Key::generate().unwrap();
        let der = base64_decode(&key.pkcs8).unwrap();
        let scalar = p256_scalar(&der).unwrap();
        let mut short = vec![
            0x30, 0x41, 0x02, 0x01, 0x00, 0x30, 0x13, 0x06, 0x07, 0x2a, 0x86, 0x48, 0xce, 0x3d,
            0x02, 0x01, 0x06, 0x08, 0x2a, 0x86, 0x48, 0xce, 0x3d, 0x03, 0x01, 0x07, 0x04, 0x27,
            0x30, 0x25, 0x02, 0x01, 0x01, 0x04, 0x20,
        ];
        short.extend(scalar);
        let row = KeyRow {
            private_key: base64_encode(&short),
            jwk: Some(key.jwk.clone()),
        };
        let vis = Key::from_row(&row).unwrap();
        verify(
            &vis.proof("GET", "https://a.test/", None, None, 0).unwrap(),
            &key.jwk,
        );
        let other = KeyRow {
            jwk: Some(Key::generate().unwrap().jwk),
            ..row
        };
        assert!(Key::from_row(&other).is_none());
    }

    #[test]
    fn a_client_assertion_names_the_client_and_the_issuer() {
        let key = Key::generate().unwrap();
        let pem = format!(
            "-----BEGIN PRIVATE KEY-----\n{}\n-----END PRIVATE KEY-----\n",
            key.pkcs8
        );
        let jws =
            client_assertion("client", "https://auth.example.test", &pem, None, 1_000_000).unwrap();
        let mut parts = jws.split('.');
        let head: Value =
            serde_json::from_slice(&unbase64url(parts.next().unwrap()).unwrap()).unwrap();
        let claims: Value =
            serde_json::from_slice(&unbase64url(parts.next().unwrap()).unwrap()).unwrap();
        assert_eq!(head, json!({"alg":"ES256","typ":"JWT"}));
        assert_eq!(claims["iss"], "client");
        assert_eq!(claims["sub"], "client");
        assert_eq!(claims["aud"], "https://auth.example.test");
        assert_eq!(claims["exp"], 1300);
        let refused = client_assertion("c", "i", &pem, Some("RS256"), 0)
            .err()
            .unwrap();
        assert_eq!(
            refused.text(),
            "`auth.signing_algorithm` is RS256, but the private key signs ES256."
        );
        assert!(matches!(
            client_assertion("c", "i", "not a key", None, 0),
            Err(Refusal::NotPkcs8)
        ));
    }
}
