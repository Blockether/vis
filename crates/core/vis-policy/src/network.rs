//! Pure egress decisions. The proxy supplies resolved IP addresses and dials the selected address.

use regex_lite::Regex;
use std::{fmt, net::IpAddr};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum Egress {
    #[default]
    Off,
    Open,
    Proxy {
        port: u16,
        loopback: bool,
        loopback_deny: Vec<u16>,
    },
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Network {
    pub inbound: Vec<u16>,
    pub allowed_domains: Vec<String>,
    pub denied_domains: Vec<String>,
    pub exclude_domains: Vec<String>,
    pub allow_private: bool,
    pub rules: Vec<NetworkRule>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct NetworkRule {
    pub host: String,
    /// Expand access presets before creating this rule. An empty set with no
    /// path exceptions means that the rule does not constrain methods.
    pub methods: Vec<String>,
    pub ports: Vec<u16>,
    pub allow: Vec<Method>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Method {
    pub method: String,
    pub path: Option<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NetworkRefusal {
    Host,
    Port,
    Method,
    Unresolved,
    DeniedAddress,
    Internal,
    ReservedPort,
    Private,
}

impl fmt::Display for NetworkRefusal {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str(match self {
            Self::Host => "Host not permitted",
            Self::Port => "Port not permitted for host",
            Self::Method => "Method or path not permitted for host",
            Self::Unresolved => "Cannot resolve host",
            Self::DeniedAddress => "Blocked denied-domain address for host",
            Self::Internal => "Blocked internal address for host",
            Self::ReservedPort => "Blocked reserved loopback port",
            Self::Private => "Blocked private address for host",
        })
    }
}
impl std::error::Error for NetworkRefusal {}

fn host_key(host: &str) -> String {
    host.trim().trim_end_matches('.').to_ascii_lowercase()
}

fn host_matches(pattern: &str, host: &str) -> bool {
    let normalized = host_key(pattern);
    let suffix = normalized.strip_prefix("*.").unwrap_or(&normalized);
    !suffix.is_empty()
        && (suffix == "*"
            || host == suffix
            || host.strip_suffix(suffix).is_some_and(|p| p.ends_with('.')))
}

fn method_matches(pattern: &str, method: &str) -> bool {
    pattern == "*" || pattern.eq_ignore_ascii_case(method)
}

fn path_matches(pattern: &str, path: &str) -> bool {
    let mut expression = String::from("\\A");
    for c in pattern.chars() {
        match c {
            '*' => expression.push_str(".*"),
            '?' => expression.push('.'),
            _ => expression.push_str(&regex_lite::escape(&c.to_string())),
        }
    }
    expression.push_str("\\z");
    Regex::new(&expression).is_ok_and(|r| r.is_match(path))
}

impl Network {
    pub(super) fn bounds(&self, desired: &Self) -> bool {
        use super::subset;
        subset(&desired.inbound, &self.inbound)
            && (self.allowed_domains.is_empty()
                || (!desired.allowed_domains.is_empty()
                    && subset(&desired.allowed_domains, &self.allowed_domains)))
            && subset(&self.denied_domains, &desired.denied_domains)
            && subset(&desired.exclude_domains, &self.exclude_domains)
            && (!desired.allow_private || self.allow_private)
            && self.rules == desired.rules
    }

    /// A specific deny wins, a specific allow beats `*`, and a configured
    /// allowlist closes hosts that do not match. CONNECT has no method or path.
    pub fn decide(
        &self,
        host: &str,
        method: Option<&str>,
        path: Option<&str>,
        port: Option<u16>,
    ) -> Result<(), NetworkRefusal> {
        let host = host_key(host);
        let matches = |p: &String| p != "*" && host_matches(p, &host);
        if host.is_empty()
            || self.denied_domains.iter().any(matches)
            || (!self.allowed_domains.iter().any(matches)
                && (self.denied_domains.iter().any(|p| p == "*")
                    || !(self.allowed_domains.is_empty()
                        || self.allowed_domains.iter().any(|p| p == "*"))))
        {
            return Err(NetworkRefusal::Host);
        }
        let Some(best) = self
            .rules
            .iter()
            .filter(|rule| host_matches(&rule.host, &host))
            .filter(|rule| {
                !rule.methods.is_empty() || !rule.ports.is_empty() || !rule.allow.is_empty()
            })
            .rev()
            .max_by_key(|rule| rule.host.len())
        else {
            return Ok(());
        };
        let mut group = self
            .rules
            .iter()
            .filter(|rule| host_key(&rule.host) == host_key(&best.host));
        if let Some(port) = port
            && group.clone().any(|rule| !rule.ports.is_empty())
            && !group.clone().any(|rule| rule.ports.contains(&port))
        {
            return Err(NetworkRefusal::Port);
        }
        if let Some(method) = method
            && group
                .clone()
                .any(|rule| !rule.methods.is_empty() || !rule.allow.is_empty())
            && !group.any(|rule| {
                rule.methods.iter().any(|m| method_matches(m, method))
                    || rule.allow.iter().any(|a| {
                        method_matches(&a.method, method)
                            && a.path
                                .as_ref()
                                .is_none_or(|p| path_matches(p, path.unwrap_or_default()))
                    })
            })
        {
            return Err(NetworkRefusal::Method);
        }
        Ok(())
    }

    /// Enforce the address floor against all answers, not only the first one.
    pub fn upstream(
        &self,
        answers: &[IpAddr],
        denied: &[IpAddr],
        port: u16,
        reserved: &[u16],
    ) -> Result<IpAddr, NetworkRefusal> {
        let addrs: Vec<_> = answers.iter().map(|a| a.to_canonical()).collect();
        if addrs.is_empty() {
            return Err(NetworkRefusal::Unresolved);
        }
        if addrs
            .iter()
            .any(|a| denied.iter().any(|d| d.to_canonical() == *a))
        {
            return Err(NetworkRefusal::DeniedAddress);
        }
        if addrs.iter().any(|a| {
            a.is_unspecified()
                || a.is_multicast()
                || match a {
                    IpAddr::V4(a) => a.is_link_local(),
                    IpAddr::V6(a) => a.is_unicast_link_local(),
                }
        }) {
            return Err(NetworkRefusal::Internal);
        }
        if let Some(addr) = addrs.iter().find(|a| a.is_loopback()) {
            if reserved.contains(&port) {
                return Err(NetworkRefusal::ReservedPort);
            }
            return Ok(*addr);
        }
        if !self.allow_private
            && addrs.iter().any(|a| match a {
                IpAddr::V4(a) => {
                    a.is_private() || (a.octets()[0] == 100 && (64..=127).contains(&a.octets()[1]))
                }
                IpAddr::V6(a) => a.is_unique_local() || a.segments()[0] & 0xffc0 == 0xfec0,
            })
        {
            return Err(NetworkRefusal::Private);
        }
        Ok(addrs[0])
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn domain_specificity_and_ports_apply_before_methods() {
        let policy = Network {
            allowed_domains: vec!["example.org".into()],
            denied_domains: vec!["*".into(), "x.example.org".into()],
            rules: vec![NetworkRule {
                host: "example.org".into(),
                methods: vec!["GET".into()],
                ports: vec![443],
                allow: vec![Method {
                    method: "POST".into(),
                    path: Some("/api/search/*".into()),
                }],
            }],
            ..Network::default()
        };
        for (host, method, path, port, expected) in [
            ("x.example.org", None, None, None, Err(NetworkRefusal::Host)),
            (
                "notexample.org",
                None,
                None,
                None,
                Err(NetworkRefusal::Host),
            ),
            (
                "Example.ORG.",
                None,
                None,
                Some(9000),
                Err(NetworkRefusal::Port),
            ),
            (
                "api.example.org",
                Some("POST"),
                Some("/api/search/v1/items"),
                Some(443),
                Ok(()),
            ),
            (
                "api.example.org",
                Some("POST"),
                Some("/api/delete/x"),
                Some(443),
                Err(NetworkRefusal::Method),
            ),
        ] {
            assert_eq!(
                policy.decide(host, method, path, port),
                expected,
                "{host} {method:?} {path:?} {port:?}"
            );
        }
    }

    #[test]
    fn address_floor_checks_mixed_answers_and_reserved_ports() {
        let network = Network {
            allow_private: true,
            ..Network::default()
        };
        let public = "8.8.8.8".parse().unwrap();
        let local = "::ffff:127.0.0.1".parse().unwrap();
        assert_eq!(
            network.upstream(&[public, "169.254.169.254".parse().unwrap()], &[], 443, &[]),
            Err(NetworkRefusal::Internal)
        );
        assert_eq!(
            network.upstream(&[public, local], &[], 7890, &[7890]),
            Err(NetworkRefusal::ReservedPort)
        );
        assert_eq!(
            Network::default().upstream(&["100.64.1.1".parse().unwrap()], &[], 443, &[]),
            Err(NetworkRefusal::Private)
        );
    }
}
