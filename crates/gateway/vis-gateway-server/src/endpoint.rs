//! Addresses are routing hints, not proof of gateway identity.
use std::net::{Ipv4Addr, Ipv6Addr, SocketAddr};

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Endpoint {
    Ip(SocketAddr),
    Dns { absolute_name: String, port: u16 },
}

// Deliberately not a URL: it cannot carry credentials, a path, a query, or
// a transport selector. No trimming, decoding, or browser URL normalization.
impl Endpoint {
    pub(crate) fn parse(input: &str) -> Option<Self> {
        if input.len() > 260 {
            return None;
        }
        let (host, port) = input.rsplit_once(':')?;
        if !port.bytes().all(|byte| byte.is_ascii_digit()) {
            return None;
        }
        let port = port.parse::<u16>().ok().filter(|&port| port != 0)?;
        if let Ok(ip) = host.parse::<Ipv4Addr>() {
            return Some(Self::Ip(SocketAddr::from((ip, port))));
        }
        if let Some(inner) = host
            .strip_prefix('[')
            .and_then(|host| host.strip_suffix(']'))
        {
            return Some(Self::Ip(SocketAddr::from((
                inner.parse::<Ipv6Addr>().ok()?,
                port,
            ))));
        }
        let name = host.strip_suffix('.').unwrap_or(host);
        // Never reinterpret malformed IPv4 or legacy numeric literals as DNS.
        let last = name.rsplit('.').next()?;
        if name.len() > 253 || !last.starts_with(|c: char| c.is_ascii_alphabetic()) {
            return None;
        }
        for label in name.split('.') {
            if label.is_empty()
                || label.len() > 63
                || label.starts_with('-')
                || label.ends_with('-')
                || !label
                    .bytes()
                    .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
            {
                return None;
            }
        }
        // No resolver search suffixes. The transport must use the absolute name for lookup.
        Some(Self::Dns {
            absolute_name: format!("{}.", name.to_ascii_lowercase()),
            port,
        })
    }
}

#[cfg(any(target_os = "macos", target_os = "linux"))]
mod https {
    use super::Endpoint;
    use std::fmt;

    #[derive(Clone, Debug, Eq, PartialEq)]
    pub(crate) enum RemoteEndpoint {
        Loopback(std::net::SocketAddr),
        Https(HttpsOrigin),
    }

    impl std::str::FromStr for RemoteEndpoint {
        type Err = ();

        fn from_str(input: &str) -> Result<Self, ()> {
            if let Some(origin) = HttpsOrigin::parse(input) {
                return Ok(Self::Https(origin));
            }
            let socket: std::net::SocketAddr = input.parse().map_err(|_| ())?;
            if !socket.ip().is_loopback() || socket.port() == 0 || input != socket.to_string() {
                return Err(());
            }
            Ok(Self::Loopback(socket))
        }
    }

    #[derive(Clone, Debug, Eq, PartialEq)]
    pub(crate) struct HttpsOrigin(Endpoint);

    impl HttpsOrigin {
        pub(crate) fn endpoint(&self) -> &Endpoint {
            &self.0
        }
        pub(crate) fn parse(input: &str) -> Option<Self> {
            let (scheme, address) = input.split_once("://")?;
            if !scheme.eq_ignore_ascii_case("https") {
                return None;
            }
            let address = address.strip_suffix('/').unwrap_or(address);
            let authority = address.parse::<hyper::http::uri::Authority>().ok()?;
            // A trailing dot is significant for browser origin comparison.
            if authority.host().ends_with('.') {
                return None;
            }
            let endpoint = if authority.as_str() == authority.host() {
                Endpoint::parse(&format!("{address}:443"))?
            } else {
                Endpoint::parse(address)?
            };
            // Browsers and Rust serialize IPv4-mapped IPv6 hosts differently.
            if matches!(&endpoint, Endpoint::Ip(std::net::SocketAddr::V6(v6)) if v6.ip().to_ipv4_mapped().is_some())
            {
                return None;
            }
            Some(Self(endpoint))
        }
    }

    impl fmt::Display for HttpsOrigin {
        fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
            out.write_str("https://")?;
            let port = match &self.0 {
                Endpoint::Ip(address) => {
                    match address.ip() {
                        std::net::IpAddr::V4(ip) => write!(out, "{ip}")?,
                        std::net::IpAddr::V6(ip) => write!(out, "[{ip}]")?,
                    }
                    address.port()
                }
                Endpoint::Dns {
                    absolute_name,
                    port,
                } => {
                    out.write_str(absolute_name.trim_end_matches('.'))?;
                    *port
                }
            };
            if port != 443 {
                write!(out, ":{port}")?;
            }
            Ok(())
        }
    }
}
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) use https::{HttpsOrigin, RemoteEndpoint};
