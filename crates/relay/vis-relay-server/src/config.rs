//! Relay settings from the environment. Only the variables the core reads are
//! kept: anything else in the environment stays out of the handler's reach.

use std::fmt;
use std::net::SocketAddr;
use vis_relay_core::{Config, Var};

/// Where the relay listens when `RELAY_BIND` says nothing. A loopback default
/// keeps a bare start off the network until an operator opts in.
pub const DEFAULT_BIND: &str = "127.0.0.1:8787";

/// The names the core reads: the Worker's vars and its three secrets.
const RELAY_VARS: [Var; 10] = [
    Var::RelayApnsDefaultEnv,
    Var::RelayApnsKeyId,
    Var::RelayApnsKey,
    Var::RelayApnsTeamId,
    Var::RelayApnsTopic,
    Var::RelayFcmServiceAccount,
    Var::RelayGrantTtlDays,
    Var::RelayMaxRequestBytes,
    Var::RelaySealKey,
    Var::RelaySealKeyPrevious,
];

/// Key material and provider credentials. A name in this list is never printed,
/// which is why [`Config`] itself has no `Debug` here.
const SECRET_VARS: [Var; 4] = [
    Var::RelayApnsKey,
    Var::RelayFcmServiceAccount,
    Var::RelaySealKey,
    Var::RelaySealKeyPrevious,
];

/// What stops a relay from starting. Each variant names the variable to fix,
/// and none of them carries a value.
#[derive(Debug)]
pub enum Setup {
    /// `RELAY_ORIGIN` is absent or empty. The public URL cannot be guessed from
    /// a request: `Host` belongs to the caller.
    MissingOrigin,
    /// `RELAY_ORIGIN` is not a bare `https://host[:port]` origin.
    BadOrigin(String),
    /// `RELAY_BIND` is not a `host:port` socket address.
    BadBind(String),
    /// The HTTPS client could not be built.
    Client(reqwest::Error),
}

impl fmt::Display for Setup {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::MissingOrigin => write!(
                formatter,
                "RELAY_ORIGIN is required, for example RELAY_ORIGIN=https://relay.example.com"
            ),
            Self::BadOrigin(value) => write!(
                formatter,
                "RELAY_ORIGIN {value:?} is not an https origin: no path, query, fragment or credentials, and http only for a loopback host"
            ),
            Self::BadBind(value) => {
                write!(formatter, "RELAY_BIND {value:?} is not a host:port address")
            }
            Self::Client(error) => {
                write!(formatter, "the HTTPS client could not be built: {error}")
            }
        }
    }
}

impl std::error::Error for Setup {}

/// Everything the transport needs, decided once at start: the socket, the public
/// origin, the core's variables and the request cap.
#[derive(Clone)]
pub struct Settings {
    bind: SocketAddr,
    origin: String,
    max_request_bytes: usize,
    config: Config,
}

impl Settings {
    pub fn from_env() -> Result<Self, Setup> {
        let pairs = std::env::vars_os().filter_map(|(name, value)| {
            Some((name.into_string().ok()?, value.into_string().ok()?))
        });
        Self::from_pairs(pairs)
    }

    /// Read the settings from named pairs, as the environment would give them.
    /// A variable that is empty counts as absent, so `APNS_TOPIC=""` is the
    /// unconfigured state rather than an empty topic.
    pub fn from_pairs(pairs: impl IntoIterator<Item = (String, String)>) -> Result<Self, Setup> {
        let (config, bind, origin) = collect(pairs);
        let bind = bind.unwrap_or_else(|| DEFAULT_BIND.to_owned());
        let bind = bind
            .parse::<SocketAddr>()
            .map_err(|_| Setup::BadBind(bind.clone()))?;
        let origin = normalize_origin(&origin)?;
        let max_request_bytes =
            usize::try_from(vis_relay_core::max_request_bytes(&config)).unwrap_or(usize::MAX);
        Ok(Self {
            bind,
            origin,
            max_request_bytes,
            config,
        })
    }

    /// The address to listen on. `RELAY_BIND` takes a socket address, not a name:
    /// a relay that resolves a host name at start would bind somewhere an
    /// operator cannot see from this line.
    pub fn bind(&self) -> SocketAddr {
        self.bind
    }

    /// The public origin grants point at. Explicit, never derived from a header.
    pub fn origin(&self) -> &str {
        &self.origin
    }

    pub fn max_request_bytes(&self) -> usize {
        self.max_request_bytes
    }

    pub fn config(&self) -> &Config {
        &self.config
    }
}

/// Names, never values: an operator sees whether `RELAY_SEAL_KEY` is set without
/// the key reaching a log line.
impl fmt::Debug for Settings {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (secrets, vars): (Vec<&str>, Vec<&str>) = self
            .config
            .keys()
            .map(String::as_str)
            .partition(|name| Var::of(name).is_some_and(|var| SECRET_VARS.contains(&var)));
        formatter
            .debug_struct("Settings")
            .field("bind", &self.bind)
            .field("origin", &self.origin)
            .field("max_request_bytes", &self.max_request_bytes)
            .field("vars", &vars)
            .field("secrets_set", &secrets)
            .finish()
    }
}

/// Split the pairs into the core's variables and the two transport settings.
fn collect(pairs: impl IntoIterator<Item = (String, String)>) -> (Config, Option<String>, String) {
    let mut config = Config::new();
    let (mut bind, mut origin) = (None, String::new());
    for (name, value) in pairs {
        let value = value.trim().to_owned();
        match Var::of(&name) {
            Some(Var::RelayBind) => bind = Some(value),
            Some(Var::RelayOrigin) => origin = value,
            Some(var) if RELAY_VARS.contains(&var) && !value.is_empty() => {
                config.insert(var.into(), value);
            }
            _ => (),
        }
    }
    (config, bind, origin)
}

/// An origin is a scheme, a host and a port: no path, no credentials, no query.
/// `http` is allowed for a loopback host only, so a local run does not need a
/// certificate while a deployment cannot be downgraded by mistake.
fn normalize_origin(value: &str) -> Result<String, Setup> {
    if value.is_empty() {
        return Err(Setup::MissingOrigin);
    }
    let invalid = || Setup::BadOrigin(value.to_owned());
    let url = reqwest::Url::parse(value).map_err(|_| invalid())?;
    let local = matches!(url.host_str(), Some("localhost" | "127.0.0.1" | "[::1]"));
    if !(url.scheme() == "https" || (local && url.scheme() == "http"))
        || url.path() != "/"
        || url.query().is_some()
        || url.fragment().is_some()
        || !url.username().is_empty()
        || url.password().is_some()
    {
        return Err(invalid());
    }
    Ok(url.origin().ascii_serialization())
}

#[cfg(test)]
pub(crate) fn settings(origin: &str) -> Settings {
    let pairs = [(Var::RelayOrigin.into(), origin.to_owned())];
    Settings::from_pairs(pairs).unwrap()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pairs(rows: &[(&str, &str)]) -> Vec<(String, String)> {
        rows.iter()
            .map(|(name, value)| ((*name).to_owned(), (*value).to_owned()))
            .collect()
    }

    #[test]
    fn only_relay_variables_reach_the_core() {
        let settings = Settings::from_pairs(pairs(&[
            ("RELAY_ORIGIN", "https://relay.example"),
            ("RELAY_SEAL_KEY", "sealed"),
            ("MAX_REQUEST_BYTES", "4096"),
            ("PATH", "/usr/bin"),
            ("HOME", "/Users/relay"),
        ]))
        .unwrap();
        assert_eq!(settings.config().len(), 2);
        assert_eq!(
            settings.config().get("RELAY_SEAL_KEY").map(String::as_str),
            Some("sealed")
        );
        assert_eq!(settings.max_request_bytes(), 4096);
    }

    #[test]
    fn an_empty_variable_is_unconfigured() {
        let settings = Settings::from_pairs(pairs(&[
            ("RELAY_ORIGIN", "https://relay.example"),
            ("APNS_TOPIC", "  "),
        ]))
        .unwrap();
        assert!(settings.config().is_empty());
    }

    #[test]
    fn a_missing_origin_is_refused() {
        assert!(matches!(
            Settings::from_pairs(pairs(&[("RELAY_SEAL_KEY", "sealed")])),
            Err(Setup::MissingOrigin)
        ));
    }

    #[test]
    fn an_origin_with_a_path_or_credentials_is_refused() {
        for bad in [
            "https://relay.example.com/v1",
            "https://relay.example.com:not-a-port",
            "https://relay.example.com?x=1",
            "https://relay.example.com#top",
            "https://user@relay.example.com",
            "http://relay.example.com",
            "relay.example.com",
            "https://",
            "https://relay example.com",
        ] {
            assert!(
                matches!(
                    Settings::from_pairs(pairs(&[("RELAY_ORIGIN", bad)])),
                    Err(Setup::BadOrigin(_))
                ),
                "{bad} was accepted"
            );
        }
    }

    #[test]
    fn loopback_may_use_plain_http() {
        for good in [
            "http://127.0.0.1:8787",
            "http://localhost:8080",
            "http://[::1]:8787",
        ] {
            let settings = Settings::from_pairs(pairs(&[("RELAY_ORIGIN", good)])).unwrap();
            assert_eq!(settings.origin(), good);
        }
    }

    #[test]
    fn an_origin_loses_its_trailing_slashes_and_its_case() {
        let settings =
            Settings::from_pairs(pairs(&[("RELAY_ORIGIN", "https://Relay.Example.COM/")])).unwrap();
        assert_eq!(settings.origin(), "https://relay.example.com");
    }

    #[test]
    fn the_bind_defaults_to_loopback() {
        let settings =
            Settings::from_pairs(pairs(&[("RELAY_ORIGIN", "https://relay.example")])).unwrap();
        assert_eq!(settings.bind().to_string(), "127.0.0.1:8787");
    }

    #[test]
    fn a_named_bind_is_refused() {
        let bad = Settings::from_pairs(pairs(&[
            ("RELAY_ORIGIN", "https://relay.example"),
            ("RELAY_BIND", "relay.example.com:8787"),
        ]));
        assert!(matches!(bad, Err(Setup::BadBind(_))));
    }

    #[test]
    fn the_declared_cap_tightens_and_never_loosens() {
        let of = |value: &str| {
            Settings::from_pairs(pairs(&[
                ("RELAY_ORIGIN", "https://relay.example"),
                ("MAX_REQUEST_BYTES", value),
            ]))
            .unwrap()
            .max_request_bytes()
        };
        assert_eq!(of("1024"), 1024);
        assert_eq!(of("1048576"), 16_384);
        assert_eq!(of("0"), 16_384);
        assert_eq!(of("lots"), 16_384);
    }

    #[test]
    fn debug_names_the_variables_and_never_prints_a_secret() {
        let settings = Settings::from_pairs(pairs(&[
            ("RELAY_ORIGIN", "https://relay.example"),
            ("RELAY_SEAL_KEY", "top-secret-key-material"),
        ]))
        .unwrap();
        let printed = format!("{settings:?}");
        assert!(printed.contains("secrets_set"), "{printed}");
        assert!(printed.contains("RELAY_SEAL_KEY"), "{printed}");
        assert!(!printed.contains("top-secret-key-material"), "{printed}");
    }
}
