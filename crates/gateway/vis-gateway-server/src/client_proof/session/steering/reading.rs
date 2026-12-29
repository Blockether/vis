//! Disconnected direct Read. Only the host may poll and hand off a safe projection.
use super::{Admissions, Client, Current, Desk, Invalid, Live, Origin, Right};
use crate::client_proof::credentials::Login;
use std::num::NonZeroU64;
use vis_store_sqlite::ownership::session::{HistoryMessage, TurnActivity};

/// One login and one grant revision. Regranting Read never revives a subscription.
pub(crate) struct Subscription {
    session: vis_store_sqlite::steering::SessionEpoch,
    login: Login,
    scope: [u8; 32],
    executor: NonZeroU64,
    revision: u64,
    epoch: NonZeroU64,
}

impl<'a, R: Admissions> Desk<'a, R> {
    pub(crate) fn read_history<T>(
        &mut self,
        client: &Client<'_, R>,
        id: &str,
        deliver: impl FnOnce(&[HistoryMessage]) -> T,
    ) -> Result<T, Invalid> {
        self.read_direct(
            client,
            id,
            |live, _, _| {
                live.owner_binding()
                    .steering_history(live.sessions.store, &live.id, live.personal)
                    .map_err(|_| Invalid)
            },
            |messages| deliver(&messages),
        )
    }

    pub(crate) fn subscribe_activity(
        &mut self,
        client: &Client<'_, R>,
        id: &str,
    ) -> Result<Subscription, Invalid> {
        let scope = self.ledger.scope();
        let executor = self.executor;
        self.read_direct(
            client,
            id,
            |live, revision, policy| {
                Ok(Subscription {
                    session: live.gate.capture(&live.pin),
                    login: client.credential.login(),
                    scope,
                    executor,
                    revision,
                    epoch: policy.epoch,
                })
            },
            std::convert::identity,
        )
    }

    pub(crate) fn read_activity<T>(
        &mut self,
        client: &Client<'_, R>,
        id: &str,
        subscription: &Subscription,
        deliver: impl FnOnce(Option<&TurnActivity>) -> T,
    ) -> Result<T, Invalid> {
        if !subscription.login.matches(client.credential)
            || subscription.scope != self.ledger.scope()
            || subscription.executor != self.executor
        {
            return Err(Invalid);
        }
        self.read_direct(
            client,
            id,
            |live, revision, policy| {
                if !live.gate.current(&live.pin, &subscription.session)
                    || revision != subscription.revision
                    || policy.epoch != subscription.epoch
                {
                    return Err(Invalid);
                }
                live.owner_binding()
                    .steering_activity(live.sessions.store, &live.id, live.personal)
                    .map_err(|_| Invalid)
            },
            |activity| deliver(activity.as_ref()),
        )
    }

    /// Keep the ledger lease through delivery so another connection cannot
    /// revoke Read between the grant check and handoff. The trusted callback
    /// must be synchronous and must not reenter the desk, authority or stores.
    fn read_direct<P, T>(
        &mut self,
        client: &Client<'_, R>,
        id: &str,
        project: impl FnOnce(&Live<'_, 'a, R>, u64, &Current) -> Result<P, Invalid>,
        deliver: impl FnOnce(P) -> T,
    ) -> Result<T, Invalid> {
        self.pinned(
            client,
            || None,
            |live, state, person, leased| {
                let (revision, policy) =
                    live.require(state, person, id, &Origin::Direct, Right::Read)?;
                let output = project(live, revision, &policy)?;
                if live.current(person, &Origin::Direct)?.epoch != policy.epoch || !leased() {
                    return Err(Invalid);
                }
                Ok(deliver(output))
            },
            |result, _, _| Ok(result),
        )
    }
}
