//! The registered devices and the push services. `vis-gen` writes the types from
//! `contract/schema/gateway.json`.

use crate::vocab::vocabulary;

include!("push_gen.rs");

vocabulary! {
    /// The systems that a push service of the gateway reaches. A client can send another word.
    DevicePlatform {
        Ios => "ios",
        Ipados => "ipados",
        Android => "android",
        Web => "web",
    }

    /// The push service of Apple that knows a token: the one for the App Store or the one for
    /// development builds.
    ApnsEnvironment {
        Production => "production",
        Sandbox => "sandbox",
    }
}

impl Default for ApnsEnvironment {
    fn default() -> Self {
        Self::Production
    }
}

impl ApnsEnvironment {
    /// The word of a client or of a settings file. Any word but `sandbox` is production.
    #[must_use]
    pub fn read(word: Option<&str>) -> Self {
        word.and_then(Self::from_wire).unwrap_or_default()
    }

    /// The other one. A token of a development build is unknown to the production service.
    #[must_use]
    pub const fn other(self) -> Self {
        match self {
            Self::Production => Self::Sandbox,
            Self::Sandbox => Self::Production,
        }
    }
}
