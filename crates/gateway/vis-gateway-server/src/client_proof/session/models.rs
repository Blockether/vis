//! Gateway model use never conveys account or configuration access.
//! The operator replaces grants together with the gateway catalog. A failed
//! reload drops the old grants. No account data or provider options are kept.
use super::{Approved, Credential, Invalid, Parties, Sessions, Target};
use std::{cell::RefCell, future::poll_fn, rc::Rc, task::Poll};
use vis_engine::driver::CallRequest;
use vis_gateway_core::store::ModelPin;
use vis_llm::ModelDriver;
use vis_llm_providers::canonical::FinalResponse;

#[derive(Default)]
pub struct Access(RefCell<Option<Rc<Grants>>>);

struct Grants {
    driver: ModelDriver,
    revision: Rc<()>,
    routes: Vec<(Target, ModelPin)>,
}

impl std::fmt::Debug for Access {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Access(..)")
    }
}

impl Access {
    /// Supply the machine fleet only, never a project overlay or a client snapshot.
    pub fn replace(
        &self,
        driver: &ModelDriver,
        grants: impl IntoIterator<Item = (Target, ModelPin)>,
    ) -> Result<(), Invalid> {
        self.0.replace(None);
        let mut next = Vec::new();
        for (target, pin) in grants {
            let valid =
                |id: &str| !id.is_empty() && id.trim() == id && !id.chars().any(char::is_control);
            if !valid(&pin.provider)
                || !valid(&pin.model)
                || !driver.allows_private_model(&pin.provider, &pin.model)
                || next.contains(&(target, pin.clone()))
            {
                return Err(Invalid);
            }
            next.push((target, pin));
        }
        self.0.replace(Some(Rc::new(Grants {
            driver: driver.clone(),
            revision: driver.fleet_revision(),
            routes: next,
        })));
        Ok(())
    }

    /// Council polls this request only inside an authenticated attachment read.
    /// The caller holds the session locks and checks the exact recipient.
    pub(crate) fn for_attachment(
        &self,
        target: Target,
        pin: &ModelPin,
        call: CallRequest,
    ) -> Result<impl Future<Output = Option<FinalResponse>> + '_, Invalid> {
        let grants = self.live().ok_or(Invalid)?;
        let route = call.route.as_ref().ok_or(Invalid)?;
        if route.provider != pin.provider
            || route.model != pin.model
            || !grants.allowed(target).any(|p| p == pin)
        {
            return Err(Invalid);
        }
        Ok(async move {
            let mut work = Box::pin(grants.driver.private_request(call, &grants.revision));
            poll_fn(|cx| {
                let current = || self.live().is_some_and(|g| Rc::ptr_eq(&g, &grants));
                if !current() {
                    return Poll::Ready(None);
                }
                let result = work.as_mut().poll(cx);
                if current() { result } else { Poll::Ready(None) }
            })
            .await
        })
    }

    fn live(&self) -> Option<Rc<Grants>> {
        self.0
            .borrow()
            .as_ref()
            .filter(|g| Rc::ptr_eq(&g.revision, &g.driver.fleet_revision()))
            .cloned()
    }
}

impl Grants {
    fn allowed(&self, target: Target) -> impl Iterator<Item = &ModelPin> {
        self.routes
            .iter()
            .filter(move |(t, _)| *t == target)
            .map(|(_, pin)| pin)
    }
}

/// Bound to one authenticated request. Never return this handle to a client.
pub struct Models<'a, 's, R> {
    sessions: &'a Sessions<'s, R>,
    credential: &'a Credential,
    target: Target,
    parties: &'a Parties<'a>,
    access: &'a Access,
    id: &'a str,
}

impl<R> std::fmt::Debug for Models<'_, '_, R> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Models(..)")
    }
}

impl<'s, R: Approved> Sessions<'s, R> {
    pub fn models<'a>(
        &'a self,
        credential: &'a Credential,
        target: Target,
        parties: &'a Parties<'a>,
        access: &'a Access,
        id: &'a str,
    ) -> Models<'a, 's, R> {
        Models {
            sessions: self,
            credential,
            target,
            parties,
            access,
            id,
        }
    }
}

impl<R: Approved> Models<'_, '_, R> {
    pub fn list(&self) -> Result<Vec<ModelPin>, Invalid> {
        self.checked(|binding, proof| {
            let session = binding
                .resume(self.sessions.store, self.id)
                .map_err(|_| Invalid)?
                .ok_or(Invalid)?;
            if session.archived_at.is_some() || !proof.current() {
                return Err(Invalid);
            }
            Ok(self
                .access
                .live()
                .map(|g| g.allowed(self.target).cloned().collect())
                .unwrap_or_default())
        })
    }

    pub fn select(&self, requested: &ModelPin) -> Result<(), Invalid> {
        self.checked(|binding, proof| {
            self.allowed(requested)?;
            binding
                .select_model(
                    self.sessions.store,
                    self.id,
                    &requested.provider,
                    &requested.model,
                    || proof.current(),
                )
                .map_err(|_| Invalid)
        })
    }

    fn allowed(&self, requested: &ModelPin) -> Result<Rc<Grants>, Invalid> {
        let grants = self.access.live().ok_or(Invalid)?;
        if !grants.allowed(self.target).any(|p| p == requested) {
            return Err(Invalid);
        }
        Ok(grants)
    }

    /// The caller supplies the host-built transcript. No background work or
    /// credentials survive this request. A regrant cannot resume a stale call.
    pub async fn complete(&self, call: CallRequest) -> Result<FinalResponse, Invalid> {
        if call.run.session_id != self.id {
            return Err(Invalid);
        }
        let route = call.route.as_ref().ok_or(Invalid)?;
        let pin = ModelPin {
            provider: route.provider.clone(),
            model: route.model.clone(),
        };
        // A silent provider may never wake the task after the member is removed.
        let mut membership = self.sessions.authority.watch_member(self.target.human)?;
        let grants = self.checked(|_, _| self.allowed(&pin))?;
        let mut work = Box::pin(grants.driver.private_request(call, &grants.revision));
        let request = poll_fn(|cx| {
            self.checked(|binding, proof| {
                if !Rc::ptr_eq(&grants, &self.allowed(&pin)?) {
                    return Err(Invalid);
                }
                binding
                    .with_active_session(
                        self.sessions.store,
                        self.id,
                        || proof.current(),
                        || {
                            let result = work.as_mut().poll(cx);
                            Ok(
                                if proof.current()
                                    && self
                                        .access
                                        .live()
                                        .is_some_and(|now| Rc::ptr_eq(&grants, &now))
                                {
                                    result
                                } else {
                                    Poll::Ready(None)
                                },
                            )
                        },
                    )
                    .map_err(|_| Invalid)
            })
            .map_or(Poll::Ready(Err(Invalid)), |result| {
                result.map(|reply| reply.ok_or(Invalid))
            })
        });
        tokio::select! {
            biased;
            _ = membership.changed() => Err(Invalid),
            result = request => result,
        }
    }

    fn checked<T>(
        &self,
        commit: impl FnOnce(
            super::Binding,
            &crate::client_proof::authority::Interactive<'_>,
        ) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        self.sessions.authority.interactive(
            self.credential,
            self.target,
            self.parties,
            |proof| commit(self.sessions.binding(proof.target())?, proof),
        )?
    }
}
