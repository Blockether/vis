//! One authenticated tab. The host chooses both roots before accepting requests.
use super::{Approved, Client, Requests, browse::Browser, personal::Personal};
use serde::Deserialize;
use serde_json::Value;

pub(crate) struct Files {
    own: String,
    personal: Personal,
    shared: Browser,
}

#[derive(Deserialize)]
struct Destination {
    project: String,
}

impl Files {
    pub(crate) fn new(
        client: &Client<'_, impl Approved>,
        own: &str,
        shared: &str,
        name: &str,
        owner: &str,
    ) -> Self {
        Self {
            own: own.into(),
            personal: Personal::new(client, own),
            shared: Browser::new(client, shared, name, owner),
        }
    }

    /// The destination is only a routing hint. Both handlers validate the
    /// original bytes and recheck the grant before publishing a response.
    pub(crate) fn dispatch(
        &mut self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        body: &[u8],
        send: impl FnOnce(Value),
    ) {
        if matches!(serde_json::from_slice(body), Ok(Destination { project }) if project == self.own)
        {
            self.personal.dispatch(requests, client, body, send);
        } else {
            self.shared.dispatch(requests, client, body, send);
        }
    }
}
