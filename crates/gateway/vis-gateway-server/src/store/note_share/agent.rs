//! One opened delivery. Opening gives the recipient a copy and calls no model.
use super::*;

impl Delivery {
    pub(in crate::store) fn open<'a>(
        &self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        council: Council<'_, impl Fn(&SharedSpaceId, &str) -> Option<Assigned<'a>>>,
        deliver: impl FnOnce(Vec<u8>, Vec<String>, &str, &str, &Descriptor),
    ) -> Result<()> {
        let id = nonce()?;
        self.read_for(requests, client, None, council, |bytes, ids| {
            deliver(bytes, ids, &self.delivery_id, &id, &self.descriptor);
        })
    }
}
