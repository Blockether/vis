//! Companion pairing text: the `vis://` link, the reachable hosts, a router
//! hint and a terminal QR code.

use std::{
    io::{self, Read},
    process::{Command, Stdio},
    time::{Duration, Instant},
};

const START: &str = "vis-agent gateway start --host 0.0.0.0 --require-token --pair";
const TAILNET: &str = "   # your Tailscale IP — reachable from the phone on your tailnet";

/// The restart command for a phone-reachable gateway: the Tailscale address
/// when there is one, else every interface.
fn restart(tailscale: Option<&str>) -> String {
    match tailscale {
        Some(ts) => {
            format!("  vis-agent gateway start --host {ts} --require-token --pair{TAILNET}")
        }
        None => format!("  {START}"),
    }
}

/// Error of `vis-agent gateway pair` when the running gateway is bound to loopback.
pub(crate) fn loopback_error(host: &str, tailscale: Option<&str>) -> String {
    format!(
        "the running gateway is bound to {host} (loopback) — a phone cannot reach it.\nRestart it on a reachable host:\n  vis-agent gateway stop\n{}",
        restart(tailscale)
    )
}

/// Error of `vis-agent gateway pair` when no gateway runs for this DB.
pub(crate) fn not_running_error() -> String {
    format!("no gateway is running for this DB. Start one reachable first:\n  {START}")
}

/// What the pairing block shows. The caller finds the hosts and the router.
pub(crate) struct View<'a> {
    pub(crate) host: &'a str,
    pub(crate) port: u16,
    /// A remote gateway address that replaces the interface scan.
    pub(crate) target: Option<&'a str>,
    /// The normalized `--advertise` address.
    pub(crate) pinned: Option<&'a str>,
    /// True when only this machine can reach the bind host.
    pub(crate) loopback: bool,
    pub(crate) hosts: &'a [String],
    pub(crate) router: Option<&'a str>,
    pub(crate) tailscale: Option<&'a str>,
    pub(crate) secret: Option<&'a str>,
}

fn link(view: &View<'_>) -> String {
    let url = |h: &str| crate::server::url(h, view.port);
    let primary = view
        .pinned
        .or(view.target)
        .map(str::to_owned)
        .unwrap_or_else(|| url(view.hosts.first().map_or(view.host, String::as_str)));
    let rest = if view.loopback || view.pinned.is_none() {
        view.hosts.get(1..).unwrap_or_default()
    } else {
        view.hosts
    };
    let alts: Vec<String> = rest
        .iter()
        .filter(|h| !view.loopback && !h.starts_with("169.254."))
        .map(|h| url(h))
        .filter(|u| *u != primary)
        .collect();
    let escape = super::history::escaped;
    let mut link = format!("vis://gateway?url={}", escape(&primary));
    if !alts.is_empty() {
        link.push_str("&alt=");
        link.push_str(&escape(&alts.join(",")));
    }
    if let Some(secret) = view.secret.filter(|s| !s.trim().is_empty()) {
        link.push_str("&token=");
        link.push_str(&escape(secret));
    }
    link
}

/// The pairing block, one leading empty line and one line per entry.
pub(crate) fn render(view: &View<'_>) -> io::Result<String> {
    let mut lines = vec![String::new(), "VIS companion pairing".to_owned()];
    if view.loopback && view.pinned.is_none() {
        lines.push(format!(
            "not pairable: vis is bound to {} — only this machine can reach it.",
            view.host
        ));
        lines.push("No QR printed: it would encode a URL your phone cannot open.".to_owned());
        lines.push("Restart on a host the phone can reach:".to_owned());
        lines.push(restart(view.tailscale));
    } else {
        lines.push(
            "in the companion app open Machines → Add a machine, then scan this or paste the link below"
                .to_owned(),
        );
        if let Some(pinned) = view.pinned {
            lines.push(format!("advertising: {pinned}"));
        }
        if !view.hosts.is_empty() {
            lines.push(format!("reachable hosts: {}", view.hosts.join(", ")));
        }
        if let Some(router) = view.router {
            lines.push(format!(
                "from outside this network: forward port {} on your router ({router})",
                view.port
            ));
            lines.push(
                "  then restart with --advertise <public host or domain> so the link points there"
                    .to_owned(),
            );
        }
        let link = link(view);
        let qr = terminal_qr(&link)?;
        lines.push(link);
        lines.push(qr);
    }
    let mut text = lines.join("\n");
    text.push('\n');
    Ok(text)
}

/// Encode `text` the way ZXing `QRCodeWriter` does with no hints: byte mode,
/// error correction L, the smallest version that holds it.
fn encode(text: &str) -> io::Result<qrcode::QrCode> {
    use qrcode::{EcLevel, Version, bits::Bits};
    let bad = || io::Error::other("The pairing link is too long for a QR code.");
    for n in 1..=40 {
        let mut bits = Bits::new(Version::Normal(n));
        if bits.push_byte_data(text.as_bytes()).is_ok() && bits.push_terminator(EcLevel::L).is_ok()
        {
            return qrcode::QrCode::with_bits(bits, EcLevel::L).map_err(|_| bad());
        }
    }
    Err(bad())
}

/// A terminal QR code of `text` in Unicode half blocks. The glyphs paint the
/// light modules (like `qrencode -t UTF8`), with a 4-module quiet zone and an
/// even row count, so dark terminal themes scan correctly.
pub(crate) fn terminal_qr(text: &str) -> io::Result<String> {
    const QUIET: usize = 4;
    let code = encode(text)?;
    let width = code.width();
    let full = width.saturating_add(QUIET.saturating_mul(2));
    let blank = vec![false; full];
    let mut rows = vec![blank.clone(); QUIET];
    let dark: Vec<bool> = code
        .to_colors()
        .into_iter()
        .map(|c| c == qrcode::Color::Dark)
        .collect();
    for row in dark.chunks(width.max(1)) {
        let mut line = vec![false; QUIET];
        line.extend_from_slice(row);
        line.resize(full, false);
        rows.push(line);
    }
    rows.extend(std::iter::repeat_n(blank.clone(), QUIET));
    if !rows.len().is_multiple_of(2) {
        rows.push(blank.clone());
    }
    let lines: Vec<String> = rows
        .chunks(2)
        .map(|pair| {
            let top = pair.first().unwrap_or(&blank);
            let bottom = pair.get(1).unwrap_or(&blank);
            top.iter()
                .zip(bottom)
                .map(|(top_dark, bottom_dark)| match (!top_dark, !bottom_dark) {
                    (true, true) => '█',
                    (true, false) => '▀',
                    (false, true) => '▄',
                    (false, false) => ' ',
                })
                .collect()
        })
        .collect();
    Ok(lines.join("\n"))
}

fn site_local(ip: &str) -> bool {
    ip.parse::<std::net::Ipv4Addr>()
        .is_ok_and(|ip| ip.is_private())
}

/// IPv4 default gateway from a Linux `/proc/net/route` table. The gateway
/// column is little-endian hex, so `0100A8C0` reads 192.168.0.1.
fn parse_proc_route(table: &str) -> Option<String> {
    table.lines().skip(1).find_map(|line| {
        let mut cols = line.split_whitespace().skip(1);
        let (destination, gateway) = (cols.next()?, cols.next()?);
        if destination != "00000000" || gateway == "00000000" || gateway.len() != 8 {
            return None;
        }
        let n = u32::from_str_radix(gateway, 16).ok()?;
        Some(std::net::Ipv4Addr::from(n.to_le_bytes()).to_string())
    })
}

/// IPv4 default gateway from BSD or macOS `route -n get default` output.
fn parse_route_get(output: &str) -> Option<String> {
    output.lines().find_map(|line| {
        let value = line.trim().strip_prefix("gateway:")?.trim();
        value
            .parse::<std::net::Ipv4Addr>()
            .ok()
            .map(|ip| ip.to_string())
    })
}

/// The stdout of a short command, or none when it is missing, fails or hangs.
fn command_stdout(program: &str) -> Option<String> {
    let mut child = Command::new(program)
        .args(["-n", "get", "default"])
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .ok()?;
    let start = Instant::now();
    loop {
        match child.try_wait() {
            Ok(Some(_)) => break,
            Ok(None) if start.elapsed() < Duration::from_secs(2) => {
                std::thread::sleep(Duration::from_millis(20));
            }
            _ => {
                let _ = child.kill();
                let _ = child.wait();
                return None;
            }
        }
    }
    let mut out = String::new();
    child.stdout.take()?.read_to_string(&mut out).ok()?;
    Some(out)
}

/// The router of this machine when it has a site-local address. It is only a
/// hint for a port forward, never a link candidate.
pub(crate) fn default_route_host() -> Option<String> {
    let found = std::fs::read_to_string("/proc/net/route").map_or_else(
        |_| {
            ["/sbin/route", "route"]
                .into_iter()
                .find_map(|p| command_stdout(p).as_deref().and_then(parse_route_get))
        },
        |table| parse_proc_route(&table),
    );
    found.filter(|ip| site_local(ip))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn view<'a>(hosts: &'a [String]) -> View<'a> {
        View {
            host: "0.0.0.0",
            port: 7890,
            target: None,
            pinned: None,
            loopback: false,
            hosts,
            router: Some("192.168.1.1"),
            tailscale: None,
            secret: Some("fixture+1"),
        }
    }

    #[test]
    fn pairing_prints_hosts_router_hint_and_qr() {
        let hosts = vec![
            "100.70.1.2".to_owned(),
            "192.168.1.20".to_owned(),
            "169.254.3.4".to_owned(),
        ];
        let text = render(&view(&hosts)).unwrap();
        let lines: Vec<&str> = text.lines().collect();
        let link = "vis://gateway?url=http%3A%2F%2F100.70.1.2%3A7890&alt=http%3A%2F%2F192.168.1.20%3A7890&token=fixture%2B1";
        assert_eq!(
            &lines[..7],
            &[
                "",
                "VIS companion pairing",
                "in the companion app open Machines → Add a machine, then scan this or paste the link below",
                "reachable hosts: 100.70.1.2, 192.168.1.20, 169.254.3.4",
                "from outside this network: forward port 7890 on your router (192.168.1.1)",
                "  then restart with --advertise <public host or domain> so the link points there",
                link,
            ]
        );
        let qr = &lines[7..];
        let code = encode(link).unwrap();
        let side = code.width() + 8;
        assert_eq!(qr.len(), side.div_ceil(2));
        assert!(qr.iter().all(|l| l.chars().count() == side));
        assert!(qr[..2].iter().all(|l| l.chars().all(|c| c == '█')));
        assert!(qr[2].contains('▄') || qr[2].contains(' '));
        assert!(
            qr.iter()
                .all(|l| l.chars().all(|c| matches!(c, '█' | '▀' | '▄' | ' ')))
        );
    }

    #[test]
    fn terminal_qr_matches_zxing() {
        // Written by ZXing 3.5.4 `QRCodeWriter` with a 4-module margin and the
        // half-block rows of the terminal QR code.
        let link = "vis://gateway?url=http%3A%2F%2F100.70.1.2%3A7890&alt=http%3A%2F%2F192.168.1.20%3A7890&token=fixture%2B1";
        assert_eq!(
            terminal_qr(link).unwrap(),
            include_str!("zxing-pairing-qr.txt")
        );
    }

    #[test]
    fn pairing_advertise_pins_url_and_demotes_hosts() {
        let hosts = vec!["192.168.1.20".to_owned()];
        let mut v = view(&hosts);
        v.pinned = Some("https://vis.example.test");
        v.router = None;
        let text = render(&v).unwrap();
        assert!(text.contains("\nadvertising: https://vis.example.test\nreachable hosts: 192.168.1.20\nvis://gateway?url=https%3A%2F%2Fvis.example.test&alt=http%3A%2F%2F192.168.1.20%3A7890&token=fixture%2B1\n"));
        assert!(!text.contains("router"));
    }

    #[test]
    fn pairing_on_loopback_refuses_and_suggests_tailscale() {
        let mut v = view(&[]);
        v.host = "127.0.0.1";
        v.loopback = true;
        v.tailscale = Some("100.70.1.2");
        assert_eq!(
            render(&v).unwrap(),
            "\nVIS companion pairing\nnot pairable: vis is bound to 127.0.0.1 — only this machine can reach it.\nNo QR printed: it would encode a URL your phone cannot open.\nRestart on a host the phone can reach:\n  vis-agent gateway start --host 100.70.1.2 --require-token --pair   # your Tailscale IP — reachable from the phone on your tailnet\n"
        );
        v.tailscale = None;
        assert!(render(&v).unwrap().ends_with(
            "reach:\n  vis-agent gateway start --host 0.0.0.0 --require-token --pair\n"
        ));
        assert_eq!(
            loopback_error("127.0.0.1", None),
            "the running gateway is bound to 127.0.0.1 (loopback) — a phone cannot reach it.\nRestart it on a reachable host:\n  vis-agent gateway stop\n  vis-agent gateway start --host 0.0.0.0 --require-token --pair"
        );
    }

    #[test]
    fn default_route_parsers_read_linux_and_bsd_tables() {
        let table = "Iface\tDestination\tGateway\tFlags\neth0\t0000A8C0\t00000000\t0001\neth0\t00000000\t0100A8C0\t0003\n";
        assert_eq!(parse_proc_route(table).as_deref(), Some("192.168.0.1"));
        assert_eq!(
            parse_route_get("   route to: default\n    gateway: 10.0.0.1\n").as_deref(),
            Some("10.0.0.1")
        );
        assert!(!site_local("8.8.8.8") && site_local("172.16.0.1"));
    }
}
