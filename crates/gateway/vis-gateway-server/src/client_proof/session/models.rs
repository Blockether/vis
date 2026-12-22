//! Gateway model use never conveys account or configuration access.
//! The operator replaces grants together with the gateway catalog. A failed
//! reload drops the old grants. No account data or provider options are kept.
use super::{Approved, Credential, Invalid, Parties, Sessions, Target};
use vis_gateway_core::store::ModelPin;
use vis_llm::native::ProviderConfig;

#[derive(Default)]
pub struct Access(Vec<(Target, ModelPin)>);

impl std::fmt::Debug for Access {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Access(..)")
    }
}

impl Access {
    /// Supply the machine fleet only, never a project overlay or a client snapshot.
    pub fn replace(
        &mut self,
        fleet: &ProviderConfig,
        grants: impl IntoIterator<Item = (Target, ModelPin)>,
    ) -> Result<(), Invalid> {
        self.0.clear();
        let mut next = Vec::new();
        for (target, pin) in grants {
            let valid =
                |id: &str| !id.is_empty() && id.trim() == id && !id.chars().any(char::is_control);
            let mut providers = fleet.providers.iter().filter(|p| p.id == pin.provider);
            let provider = providers.next().ok_or(Invalid)?;
            if !valid(&pin.provider)
                || !valid(&pin.model)
                || providers.next().is_some()
                || fleet.suppressed.contains(&pin.provider)
                || provider
                    .models
                    .iter()
                    .filter(|m| m.name == pin.model)
                    .count()
                    != 1
                || next.contains(&(target, pin.clone()))
            {
                return Err(Invalid);
            }
            next.push((target, pin));
        }
        self.0 = next;
        Ok(())
    }

    fn allowed(&self, target: Target) -> impl Iterator<Item = &ModelPin> {
        self.0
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
            Ok(self.access.allowed(self.target).cloned().collect())
        })
    }

    pub fn select(&self, requested: &ModelPin) -> Result<(), Invalid> {
        self.checked(|binding, proof| {
            let pin = self.allowed(requested)?;
            binding
                .select_model(
                    self.sessions.store,
                    self.id,
                    &pin.provider,
                    &pin.model,
                    || proof.current(),
                )
                .map_err(|_| Invalid)
        })
    }

    fn allowed(&self, requested: &ModelPin) -> Result<&ModelPin, Invalid> {
        self.access
            .allowed(self.target)
            .find(|p| *p == requested)
            .ok_or(Invalid)
    }

    /// Check each concrete route, including retries and auxiliary requests.
    /// Start one synchronous operation here. Never wait for network I/O under the lock.
    pub fn with_model<T>(
        &self,
        requested: &ModelPin,
        start: impl FnOnce(&ModelPin) -> Result<T, Invalid>,
    ) -> Result<T, Invalid> {
        self.checked(|binding, proof| {
            let pin = self.allowed(requested)?;
            binding
                .with_active_session(
                    self.sessions.store,
                    self.id,
                    || proof.current(),
                    || start(pin).map_err(|_| vis_store::Error::Invalid("model unavailable")),
                )
                .map_err(|_| Invalid)
        })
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
