//! Optional self-signed display data, never a credential or a grant. A view
//! identifies a sharing scope, not a public directory or proof of membership.
use super::{
    Kind,
    history::{History, Journal},
};
use crate::jws::{Context, Invalid, PublicPair, Purpose, SigningPair};
use base64ct::{Base64UrlUnpadded as Url, Encoding};
use serde::Serialize;

/// The host pins the subject history and view, checks recipient access and
/// tracks revisions separately per (subject, view). No alias or private fields.
#[derive(Clone, Copy, Debug)]
pub struct View<'a> {
    pub id: [u8; 32],
    pub revision: u64,
    /// None explicitly clears this view's name. No view is needed to enroll.
    pub name: Option<&'a str>,
}

// Closed schema in canonical key order. The subject signs its own view.
#[derive(Serialize)]
struct Body<'a> {
    kind: &'static str,
    name: Option<&'a str>,
    revision: u64,
    subject: String,
    view: String,
}

impl View<'_> {
    fn input<'a>(
        &self,
        subject: &'a History,
        journal: &impl Journal,
    ) -> Result<(Context, &'a PublicPair, Vec<u8>), Invalid> {
        if subject.kind == Kind::Client
            || !(1..=9_007_199_254_740_991).contains(&self.revision)
            || self.name.is_some_and(|s| {
                s.len() > 256 || s.trim().is_empty() || s.chars().any(char::is_control)
            })
        {
            return Err(Invalid);
        }
        let (epoch, public) = subject.active(journal).ok_or(Invalid)?;
        let ctx = Context {
            signer: subject.id(),
            epoch,
            purpose: Purpose::Profile,
        };
        let bytes = serde_json::to_vec(&Body {
            kind: subject.kind.label(),
            name: self.name,
            revision: self.revision,
            subject: Url::encode_string(subject.id().as_bytes()),
            view: Url::encode_string(&self.id),
        })
        .map_err(|_| Invalid)?;
        Ok((ctx, public, bytes))
    }

    pub fn sign(
        &self,
        subject: &History,
        journal: &impl Journal,
        keys: &SigningPair,
    ) -> Result<Vec<u8>, Invalid> {
        let (ctx, public, bytes) = self.input(subject, journal)?;
        let wire = keys.sign(ctx, &bytes)?;
        public.verify(ctx, &bytes, &wire)?;
        Ok(wire)
    }

    /// Check exact expected fields against the current identity key snapshot.
    /// The caller must serialize use with history changes and check freshness.
    pub fn verify(
        &self,
        subject: &History,
        journal: &impl Journal,
        wire: &[u8],
    ) -> Result<(), Invalid> {
        let (ctx, public, bytes) = self.input(subject, journal)?;
        public.verify(ctx, &bytes, wire)
    }
}
