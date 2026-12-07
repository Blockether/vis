//! Test the configured host gate with synthetic input. Do not resolve a name.

use super::*;
use hyper::Uri;
use std::net::IpAddr;
use vis_config::{Config, ConfigSources, SESSION_SOURCES};
use vis_core::store::SettingOwner;
use vis_policy::Network;

const USAGE: &str = "Usage: /net-probe [METHOD] <url | host[:port]>";
const METHOD_NAMES: [&str; 9] = [
    "GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS", "TRACE", "CONNECT",
];

#[derive(Debug)]
struct Target {
    scheme: &'static str,
    method: Option<String>,
    host: String,
    port: u16,
    path: Option<String>,
}

impl Target {
    fn parse(args: &str) -> Result<Self, String> {
        let mut words = args.split_whitespace();
        let first = words.next().ok_or(USAGE)?;
        let method = first.to_ascii_uppercase();
        let (method, target) = match words.next() {
            Some(second) if METHOD_NAMES.contains(&method.as_str()) => (method, second),
            _ => ("GET".into(), first),
        };
        let no_host = || format!("Can't parse a host out of {target}");
        if let Some((scheme, _)) = target.split_once("://") {
            let (scheme, port) = match scheme.to_ascii_lowercase().as_str() {
                "https" => ("HTTPS", 443),
                "http" => ("HTTP", 80),
                _ => return Err("Use an HTTP or HTTPS URL, or a host and port.".into()),
            };
            let uri: Uri = target
                .parse()
                .map_err(|error| format!("Bad URL: {error}"))?;
            let host = uri.host().filter(|h| !h.is_empty()).ok_or_else(no_host)?;
            return Ok(Self {
                scheme,
                method: Some(method),
                host: host.into(),
                port: uri.port_u16().filter(|n| *n != 0).unwrap_or(port),
                path: Some(uri.path_and_query().map_or("/", |p| p.as_str()).into()),
            });
        }
        let (host, port) = target.split_once(':').unwrap_or((target, ""));
        if host.is_empty() {
            return Err(no_host());
        }
        Ok(Self {
            scheme: "SOCKS",
            method: None,
            host: host.into(),
            port: port.parse().unwrap_or(0),
            path: None,
        })
    }

    fn report(self, network: &Network) -> String {
        let [method, path] = [self.method.as_deref(), self.path.as_deref()];
        let port = self.port;
        let result = network
            .decide(&self.host, method, path, Some(port))
            .and_then(|()| {
                let host = self.host.trim_matches(['[', ']']);
                if let Ok(addr) = host.parse::<IpAddr>() {
                    network
                        .upstream(&[addr], &[], port, &[vis_core::DEFAULT_PORT])
                        .map(|_| ())
                } else {
                    Ok(())
                }
            });
        let verdict = match result {
            Ok(()) => "ALLOW (host gate only)".into(),
            Err(refusal) => format!("DENY — {refusal}"),
        };
        format!(
            "**Net probe**\n\nTarget: {} {}{}:{}{}\n\nHost gate: {verdict}\n\nDNS and extension filters were not run. No request was sent.",
            self.scheme,
            method.map(|m| format!("{m} ")).unwrap_or_default(),
            self.host,
            port,
            path.unwrap_or_default()
        )
    }
}

pub(super) async fn run(
    host: &NativeTurns,
    run: &Run,
    turn: &Turn,
    args: &str,
) -> Result<Option<Outcome>, RunError> {
    let Some(gateway) = host.gateway() else {
        return Ok(None);
    };
    progress(host, run, turn, "/net-probe").await?;
    let markdown = match Target::parse(args) {
        Err(error) => format!("**Net probe**\n\n{error}"),
        Ok(target) => {
            let services = gateway.services();
            let store = &services.store;
            let facts = store
                .session_get(run.session_id.clone())
                .await
                .map_err(|error| RunError::Store(format!("{error:?}")))?
                .ok_or(RunError::StaleRun)?;
            let config = &services.configuration;
            let mut paths = config.paths.clone();
            paths.root = facts.workspace.map(|w| w.root);
            let settings = store
                .settings_read(SettingOwner::Session(run.session_id.clone()))
                .await
                .map_err(|error| RunError::Store(format!("{error:?}")))?;
            let sources = ConfigSources::from_saved(settings.get(SESSION_SOURCES));
            match Config::read(config.files.clone(), paths, sources).await {
                Ok(config) => target.report(&crate::policy_settings::network(&config.raw())),
                Err(_) => {
                    "**Net probe**\n\nCannot read the network policy. No request was sent.".into()
                }
            }
        }
    };
    audit(host, run, turn, markdown).await.map(Some)
}

#[test]
fn probe_uses_configured_host_rules_and_literal_ip_floor() {
    let network = Network {
        denied_domains: vec!["blocked.example".into()],
        ..Network::default()
    };
    let target = Target::parse("post https://blocked.example:8443/path?q=1").unwrap();
    let report = target.report(&network);
    assert!(report.contains("Target: HTTPS POST blocked.example:8443/path?q=1"));
    assert!(report.contains("DENY — Host not permitted"));
    let report = Target::parse("https://169.254.169.254/")
        .unwrap()
        .report(&network);
    assert!(report.contains("DENY — Blocked internal address"));
    let report = Target::parse("unresolved.invalid:90")
        .unwrap()
        .report(&network);
    assert!(report.contains("Target: SOCKS unresolved.invalid:90"));
    assert!(report.contains("ALLOW (host gate only)"));
    assert!(report.contains("DNS and extension filters were not run"));
    assert!(Target::parse("").is_err());
}
