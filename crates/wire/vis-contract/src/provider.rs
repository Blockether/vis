//! The limits and the models of providers. `vis-gen` writes the types from
//! `contract/schema/provider.json`.

include!("provider_gen.rs");

impl AuthStatus {
    /// False only when a check found that nobody is signed in.
    #[must_use]
    pub fn is_usable(&self) -> bool {
        self.is_authenticated || self.auth_state == AuthState::Unverified
    }
}
