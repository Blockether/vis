//! Disconnected POST adapter. A trusted host selects the origin, login and
//! operation before dispatch. No path, session or role is chosen from the body.
use super::{Bearer, Invalid};
use crate::client_proof::{
    authority::Client,
    session::steering::{Admissions, Desk, executor::actions::Offer, mention::Mention},
};
use crate::store::project_admin::note_share::desk::Desk as Chat;
use hyper::{
    Method, Request,
    header::{AUTHORIZATION, CONTENT_TYPE, HOST, HeaderName, ORIGIN},
};
use vis_codec::id::SharedSpaceId;
use vis_contract::space_agent::SpaceAgentAccepted;
use vis_store_sqlite::spaces::chat::File;

pub(crate) struct Post<'a> {
    pub origin: &'a str,
    pub request: &'a Request<Vec<u8>>,
}
impl Post<'_> {
    fn one(&self, key: HeaderName) -> Result<&str, Invalid> {
        let mut values = self.request.headers().get_all(key).iter();
        let value = values.next().ok_or(Invalid)?;
        if values.next().is_some() {
            return Err(Invalid);
        }
        value.to_str().map_err(|_| Invalid)
    }
    #[cfg(test)]
    pub(crate) fn verify_view<R: Admissions>(&self, client: &Client<'_, R>) -> Result<(), Invalid> {
        self.verify(client)
    }
    fn verify<R: Admissions>(&self, client: &Client<'_, R>) -> Result<(), Invalid> {
        let host = self.origin.strip_prefix("https://").ok_or(Invalid)?;
        if host.is_empty()
            || host.contains(['/', '@', '?', '#'])
            || self.request.method() != Method::POST
            || self.request.uri().query().is_some()
            || self.request.uri().authority().is_some()
            || self.one(HOST)? != host
            || self.one(ORIGIN)? != self.origin
            || self.one(CONTENT_TYPE)? != "application/json"
            || self.request.body().len() > 65536
        {
            return Err(Invalid);
        }
        let bearer = Bearer::parse(self.one(AUTHORIZATION)?).ok_or(Invalid)?;
        if bearer.client != *client.target.client.as_bytes() {
            return Err(Invalid);
        }
        let credential = client
            .authority
            .resume(client.target, client.parties, &bearer.ticket)?;
        if !client.credential.login().matches(&credential) {
            return Err(Invalid);
        }
        client
            .authority
            .interactive(&credential, client.target, client.parties, |_| ())
    }
    pub(crate) fn send<R: Admissions>(
        &self,
        client: &Client<'_, R>,
        desk: &mut Desk<'_, R>,
        chat: &Chat,
        slot: &mut Option<Offer>,
    ) -> Result<(Mention, SpaceAgentAccepted), Invalid> {
        self.verify(client)?;
        slot.take()
            .ok_or(Invalid)?
            .receive(desk, chat, client, self.request.body())
    }
    pub(crate) fn read<R: Admissions, T>(
        &self,
        client: &Client<'_, R>,
        chat: &mut Chat,
        space: &SharedSpaceId,
        agent: &[u8; 32],
        handoff: impl FnOnce(File) -> T,
    ) -> Result<T, Invalid> {
        #[derive(serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Selection {
            message: i64,
            index: usize,
        }
        self.verify(client)?;
        let bytes = self.request.body();
        if bytes.len() > 256 || bytes.iter().find(|b| !b.is_ascii_whitespace()) != Some(&b'{') {
            return Err(Invalid);
        }
        let selection: Selection = serde_json::from_slice(bytes).map_err(|_| Invalid)?;
        if !(1..=9_007_199_254_740_991).contains(&selection.message) || selection.index >= 8 {
            return Err(Invalid);
        }
        chat.result_file(
            client,
            space,
            agent,
            selection.message,
            selection.index,
            handoff,
        )
    }
}
