//! The HTTP boundary shared by both identity custody profiles.
use super::{Header, Peer, host_name};
use hyper::{HeaderMap, Method, Request, Uri};
use std::{
    io,
    net::{IpAddr, SocketAddr},
};

pub(super) fn bind_host(host: &str) -> io::Result<IpAddr> {
    if !cfg!(debug_assertions) || crate::release_tag().is_some() {
        return Err(io::Error::other(
            "Identity HTTP serving requires a debug development build.",
        ));
    }
    host_name(host)
        .parse::<IpAddr>()
        .ok()
        .filter(IpAddr::is_loopback)
        .ok_or_else(|| {
            io::Error::other("Identity HTTP serving requires a numeric loopback address.")
        })
}

pub(crate) fn authority(address: SocketAddr) -> String {
    match (address.ip(), address.port()) {
        (IpAddr::V4(ip), 80) => ip.to_string(),
        (IpAddr::V6(ip), 80) => format!("[{ip}]"),
        _ => address.to_string(),
    }
}

#[derive(Clone)]
pub(super) struct Policy {
    origin: String,
    authority: String,
    pub(super) local: bool,
}

impl Policy {
    pub(super) fn new(address: SocketAddr, local: Option<&str>) -> io::Result<Self> {
        let authority = authority(address);
        if !address.ip().is_loopback()
            || address.port() == 0
            || local.is_some_and(|expected| expected != authority)
        {
            return Err(io::Error::other(
                "Invalid identity HTTP listener authority.",
            ));
        }
        Ok(Self {
            origin: format!("http://{authority}"),
            authority,
            local: local.is_some(),
        })
    }

    pub(super) fn advertised(mut self, address: Option<&str>) -> io::Result<Self> {
        if let Some(address) = address {
            let origin = crate::endpoint::HttpsOrigin::parse(address)
                .filter(|_| !self.local)
                .ok_or_else(|| io::Error::other("Expected one REMOTE HTTPS origin."))?
                .to_string();
            self.authority = origin
                .strip_prefix("https://")
                .ok_or_else(|| io::Error::other("Invalid origin"))?
                .to_owned();
            self.origin = origin;
        }
        Ok(self)
    }

    pub(super) fn origin(&self) -> String {
        self.origin.clone()
    }

    pub(super) fn entry<B>(&self, raw: &Request<B>, peer: Peer) -> Entry {
        let headers = raw.headers();
        let uri = raw.uri();
        if peer.jailed
            || !peer.loopback
            || !matches_origin(headers, uri, &self.authority, &self.origin)
        {
            return Entry::Denied;
        }
        let path = uri.path();
        let login = headers.get(Header::Authorization.name());
        if path.starts_with("/v1/identity/") {
            if uri.query().is_some()
                || login.is_some_and(|value| {
                    value
                        .to_str()
                        .ok()
                        .and_then(crate::client_proof::portal::Bearer::parse)
                        .is_none()
                })
            {
                return Entry::Denied;
            }
            return Entry::Identity;
        }
        // These paths issue legacy web launches or keep legacy client leases.
        if matches!(path, "/v1/web/launches" | "/v1/clients")
            || path.starts_with("/v1/web/launches/")
            || path.starts_with("/v1/clients/")
        {
            return Entry::Denied;
        }
        if login.is_some() {
            return Entry::Data;
        }
        if path == "/healthz" && uri.query().is_none() && raw.method() == Method::GET {
            return Entry::Health;
        }
        if !path.starts_with("/v1/")
            && !matches!(path, "/healthz" | "/readyz")
            && uri.query().is_none()
            && matches!(*raw.method(), Method::GET | Method::HEAD)
        {
            return Entry::Asset;
        }
        Entry::Unauthorized
    }
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum Entry {
    Denied,
    Identity,
    Asset,
    Health,
    Data,
    Unauthorized,
}

/// Check the request envelope before serving any bytes or collapsing headers.
/// IPC is independent of the externally advertised origin.
pub(super) fn allows(headers: &HeaderMap, uri: &Uri, local: Option<&str>) -> bool {
    local.is_some_and(|host| matches_origin(headers, uri, host, &format!("http://{host}")))
}

fn matches_origin(headers: &HeaderMap, uri: &Uri, expected: &str, origin: &str) -> bool {
    if uri.scheme().is_some()
        || uri.authority().is_some()
        || !uri.path().starts_with('/')
        || headers
            .keys()
            .any(|name| headers.get_all(name).iter().nth(1).is_some())
        || headers.contains_key(Header::GatewaySecret.name())
        || headers.contains_key(Header::ClientId.name())
        || headers.contains_key(Header::ProxyAuthorization.name())
    {
        return false;
    }
    let Some(host) = headers
        .get(Header::Host.name())
        .and_then(|value| value.to_str().ok())
    else {
        return false;
    };
    host == expected
        && headers
            .get(Header::Origin.name())
            .is_none_or(|value| value.as_bytes() == origin.as_bytes())
}

#[cfg(test)]
mod tests {
    use super::*;

    const HOST: &str = "127.0.0.1:17890";
    const PEER: Peer = Peer {
        loopback: true,
        jailed: false,
    };

    fn request(path: &str) -> Request<()> {
        Request::get(path)
            .header(Header::Host.name(), HOST)
            .body(())
            .unwrap()
    }

    #[test]
    fn identity_ingress_uses_only_the_configured_https_origin() {
        let address = HOST.parse().unwrap();
        let policy = Policy::new(address, None).unwrap();
        let mut raw = Request::get("/v1/identity/status")
            .header(Header::Host.name(), "office.example:8443")
            .header(Header::Origin.name(), "https://office.example:8443")
            .header("x-forwarded-host", "other.example")
            .header("x-forwarded-proto", "http")
            .body(())
            .unwrap();
        assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
        let policy = policy
            .advertised(Some("https://Office.Example:8443/"))
            .unwrap();
        assert_eq!(policy.origin(), "https://office.example:8443");
        assert_eq!(policy.entry(&raw, PEER), Entry::Identity);
        assert_eq!(policy.entry(&request("/"), PEER), Entry::Denied);
        for origin in [
            "http://office.example:8443",
            "https://office.example",
            "https://other.example",
            "null",
        ] {
            raw.headers_mut()
                .insert(Header::Origin.name(), origin.parse().unwrap());
            assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
        }
        raw.headers_mut().remove(Header::Origin.name());
        assert_eq!(policy.entry(&raw, PEER), Entry::Identity);
        raw.headers_mut()
            .insert(Header::Host.name(), "other.example".parse().unwrap());
        assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
        assert!(
            Policy::new(address, Some(HOST))
                .unwrap()
                .advertised(Some("https://office.example"))
                .is_err()
        );
        for url in [
            "http://office.example",
            "office.example",
            "https://office.example/sub",
            "https://[::ffff:c000:201]",
        ] {
            assert!(
                Policy::new(address, None)
                    .unwrap()
                    .advertised(Some(url))
                    .is_err()
            );
        }
    }

    #[test]
    fn identity_ingress_binds_the_exact_http_loopback_origin() {
        assert!(Policy::new("192.0.2.1:17890".parse().unwrap(), None).is_err());
        assert!(Policy::new(HOST.parse().unwrap(), Some("localhost:17890")).is_err());
        assert_eq!(authority("[::1]:80".parse().unwrap()), "[::1]");
        for local in [None, Some(HOST)] {
            let policy = Policy::new(HOST.parse().unwrap(), local).unwrap();
            assert_eq!(policy.origin(), "http://127.0.0.1:17890");
            assert_eq!(policy.entry(&request("/"), PEER), Entry::Asset);
            let mut raw = request("/v1/identity/signer");
            for origin in [
                "https://127.0.0.1:17890",
                "http://localhost:17890",
                "null",
                "http://127.0.0.1:17890/",
            ] {
                raw.headers_mut()
                    .insert(Header::Origin.name(), origin.parse().unwrap());
                assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
            }
            raw.headers_mut()
                .insert(Header::Origin.name(), policy.origin().parse().unwrap());
            assert_eq!(policy.entry(&raw, PEER), Entry::Identity);
            raw.headers_mut()
                .insert(Header::Host.name(), "localhost:17890".parse().unwrap());
            assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
            assert_eq!(
                policy.entry(&request("http://127.0.0.1:17890/"), PEER),
                Entry::Denied
            );
            assert_eq!(
                policy.entry(
                    &request("/"),
                    Peer {
                        loopback: false,
                        jailed: false
                    }
                ),
                Entry::Denied
            );
        }
    }

    #[test]
    fn identity_ingress_never_falls_back_to_public_core_or_legacy_launches() {
        let policy = Policy::new(HOST.parse().unwrap(), None).unwrap();
        let mut raw = request("/v1/events?sids=one:0");
        assert_eq!(policy.entry(&raw, PEER), Entry::Unauthorized);
        raw.headers_mut().insert(
            Header::Authorization.name(),
            format!("Vis-Identity {}.{}", "ab".repeat(32), "cd".repeat(64))
                .parse()
                .unwrap(),
        );
        assert_eq!(policy.entry(&raw, PEER), Entry::Data);
        for path in [
            "/v1/web/launches",
            "/v1/web/launches/redeem",
            "/v1/clients",
            "/v1/clients/1",
        ] {
            *raw.uri_mut() = path.parse().unwrap();
            assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
        }
        *raw.uri_mut() = "/v1/identity/signer".parse().unwrap();
        raw.headers_mut().insert(
            Header::Authorization.name(),
            "Bearer legacy".parse().unwrap(),
        );
        assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
    }

    #[test]
    fn identity_ingress_rejects_duplicate_headers_and_legacy_proof_on_assets() {
        let policy = Policy::new(HOST.parse().unwrap(), Some(HOST)).unwrap();
        for header in [
            Header::Host,
            Header::Origin,
            Header::Authorization,
            Header::ContentType,
        ] {
            let mut raw = request("/");
            raw.headers_mut()
                .append(header.name(), "one".parse().unwrap());
            raw.headers_mut()
                .append(header.name(), "one".parse().unwrap());
            assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
        }
        for header in [
            Header::GatewaySecret,
            Header::ClientId,
            Header::ProxyAuthorization,
        ] {
            let mut raw = request("/");
            raw.headers_mut()
                .insert(header.name(), "legacy".parse().unwrap());
            assert_eq!(policy.entry(&raw, PEER), Entry::Denied);
        }
    }
}
