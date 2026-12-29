//! One command on the configured provider fleet, with what its route read from the request.

use serde::Serialize;
use std::fmt;
use vis_contract::{
    provider::{
        CreditReset, ModelsCatalog, ProviderAccount, ProviderAdd, ProviderLimits, ProviderPresets,
        ProviderStatus, ResetResult, RouterFleet, SignInAnswer, SignInConfirm, SignInFlow,
        SignInPurpose,
    },
    settings::RouterEdit,
};

/// The host finds the provider and the account, and answers for them. A key or a code can be in
/// an operation, so its `Debug` has only its name.
#[derive(Clone, Eq, PartialEq)]
pub enum ProviderOp {
    Presets,
    Add(ProviderAdd),
    Remove,
    /// Start a sign-in. No purpose: the sign-in of the provider.
    AuthStart(Option<SignInPurpose>),
    /// Go on with a sign-in that runs.
    AuthStep {
        flow_id: String,
        step: SignInStep,
    },
    Limits,
    Logout(Option<SignInPurpose>),
    ResetCredits(CreditReset),
    Status,
    Catalog,
    Select(RouterEdit),
    /// Add one more account to a provider.
    AddAccount {
        label: String,
    },
}

impl fmt::Debug for ProviderOp {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = match self {
            Self::AuthStep { step, .. } => return write!(out, "AuthStep({step:?})"),
            Self::Presets => "Presets",
            Self::Add(_) => "Add",
            Self::Remove => "Remove",
            Self::AuthStart(_) => "AuthStart",
            Self::Limits => "Limits",
            Self::Logout(_) => "Logout",
            Self::ResetCredits(_) => "ResetCredits",
            Self::Status => "Status",
            Self::Catalog => "Catalog",
            Self::Select(_) => "Select",
            Self::AddAccount { .. } => "AddAccount",
        };
        out.write_str(name)
    }
}

/// The answer of the host to an operation. The route sends it as it is.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(untagged)]
pub enum ProviderAnswer {
    Presets(ProviderPresets),
    /// The fleet after a change of it.
    Fleet(RouterFleet),
    /// A sign-in that starts.
    Flow(SignInFlow),
    /// A step of a sign-in, or a sign-out.
    SignIn(SignInAnswer),
    Limits(ProviderLimits),
    Reset(ResetResult),
    Status(ProviderStatus),
    Catalog(ModelsCatalog),
    Account(ProviderAccount),
}

/// Each answer has its own variant.
macro_rules! answers {
    ($($variant:ident($answer:ty)),+ $(,)?) => {$(
        impl From<$answer> for ProviderAnswer {
            fn from(answer: $answer) -> Self {
                Self::$variant(answer)
            }
        }
    )+};
}
answers! {
    Presets(ProviderPresets),
    Fleet(RouterFleet),
    Flow(SignInFlow),
    SignIn(SignInAnswer),
    Limits(ProviderLimits),
    Reset(ResetResult),
    Status(ProviderStatus),
    Catalog(ModelsCatalog),
    Account(ProviderAccount),
}

/// Where an operation goes.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ProviderTarget {
    /// Absent for an operation on the whole fleet.
    pub provider: Option<String>,
    /// The account that the path names. Absent: the primary.
    pub account: Option<String>,
    /// The session whose project can have this provider.
    pub context_session: Option<String>,
}

impl ProviderTarget {
    /// The primary account of `provider`.
    pub fn primary(provider: impl Into<String>) -> Self {
        Self {
            provider: Some(provider.into()),
            ..Self::default()
        }
    }
}

#[derive(Clone, Eq, PartialEq)]
pub enum SignInStep {
    Complete {
        /// The key, the code or the browser URL that the person gives.
        input: Option<String>,
        confirm: Option<SignInConfirm>,
    },
    Poll,
    Cancel,
}

impl fmt::Debug for SignInStep {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(match self {
            Self::Complete { .. } => "Complete",
            Self::Poll => "Poll",
            Self::Cancel => "Cancel",
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_debug_text_of_an_operation_has_no_secret() {
        let step = SignInStep::Complete {
            input: Some("sk-secret".into()),
            confirm: None,
        };
        let op = ProviderOp::AuthStep {
            flow_id: "flow-secret".into(),
            step,
        };
        assert_eq!(format!("{op:?}"), "AuthStep(Complete)");
        let new = ProviderAdd {
            base_url: Some("https://user:secret@example.org".into()),
            ..ProviderAdd::new("p".into())
        };
        assert_eq!(format!("{:?}", ProviderOp::Add(new)), "Add");
    }
}
