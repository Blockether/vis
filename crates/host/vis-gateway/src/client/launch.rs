use super::*;

mod pairing;

pub(crate) fn advertise(args: &Arguments) -> Option<String> {
    args.value("advertise")
        .map(str::to_owned)
        .or_else(|| nonblank("VIS_GATEWAY_ADVERTISE"))
        .filter(|s| !s.trim().is_empty())
}

fn loopback(host: &str) -> bool {
    host == "localhost"
        || crate::server::host_name(host)
            .parse::<std::net::IpAddr>()
            .is_ok_and(|ip| ip.is_loopback())
}

pub(crate) fn advertised_url(text: &str, port: u16) -> io::Result<String> {
    let bad = || argument("Enter an HTTP or HTTPS gateway address for --advertise.");
    let text = text.trim().trim_end_matches('/');
    let mut url = if text.contains("://") {
        text.to_owned()
    } else {
        let authority = if text.parse::<std::net::Ipv6Addr>().is_ok() {
            format!("[{text}]")
        } else {
            text.to_owned()
        };
        let host: hyper::http::uri::Authority = authority.parse().map_err(|_| bad())?;
        if host.port().is_some() {
            format!("http://{host}")
        } else {
            format!("http://{host}:{port}")
        }
    };
    url.truncate(url.trim_end_matches('/').len());
    let uri: Uri = url.parse().map_err(|_| bad())?;
    if !matches!(uri.scheme_str(), Some("http" | "https"))
        || uri
            .authority()
            .is_none_or(|a| a.as_str().contains('@') || a.host().is_empty())
        || uri.query().is_some()
        || url.contains('#')
    {
        return Err(bad());
    }
    Ok(url)
}

pub(crate) fn pairing(
    host: &str,
    port: u16,
    target: Option<&str>,
    override_address: Option<&str>,
    secret: Option<&str>,
) -> io::Result<String> {
    let loopback = target.is_none() && loopback(host);
    let pinned = override_address
        .filter(|s| !s.trim().is_empty())
        .map(|s| advertised_url(s, port))
        .transpose()?;
    let hosts = if target.is_some() || loopback {
        Vec::new()
    } else {
        crate::server::candidate_hosts(host)
    };
    let router = if hosts.is_empty() || pinned.is_some() {
        None
    } else {
        pairing::default_route_host()
    };
    let tailscale = if loopback && pinned.is_none() {
        crate::server::tailscale_hosts().into_iter().next()
    } else {
        None
    };
    pairing::render(&pairing::View {
        host,
        port,
        target,
        pinned: pinned.as_deref(),
        loopback,
        hosts: &hosts,
        router: router.as_deref(),
        tailscale: tailscale.as_deref(),
        secret,
    })
}

fn pair_endpoint(
    endpoint: &Endpoint,
    advertised: Option<&str>,
    strict: bool,
) -> io::Result<String> {
    let status = endpoint.request(Method::GET, "/v1/admin/status", None)?;
    let host = status["host"].as_str().unwrap_or("localhost");
    let port = status["port"]
        .as_u64()
        .and_then(|n| u16::try_from(n).ok())
        .unwrap_or(vis_core::DEFAULT_PORT);
    let target = endpoint.local_pid.is_none().then(|| endpoint.url());
    if strict && target.is_none() && loopback(host) && advertised.is_none() {
        let tailscale = crate::server::tailscale_hosts().into_iter().next();
        return Err(io::Error::other(pairing::loopback_error(
            host,
            tailscale.as_deref(),
        )));
    }
    let token = if status["require_token"] == true {
        Some(
            endpoint
                .token
                .as_deref()
                .ok_or_else(|| argument("Pairing needs the gateway token."))?,
        )
    } else {
        None
    };
    pairing(host, port, target.as_deref(), advertised, token)
}

pub(super) fn pair(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let endpoint = if let Some(endpoint) = Endpoint::remote(globals)? {
        endpoint.health()?;
        endpoint
    } else {
        let opt = Options::new(globals, args)?;
        let target = Target::new(&opt)?;
        let Some((endpoint, _)) = target.discover()? else {
            return Err(io::Error::other(pairing::not_running_error()));
        };
        endpoint
    };
    Ok(Output::stdout(pair_endpoint(
        &endpoint,
        advertise(args).as_deref(),
        true,
    )?))
}

fn has_web(endpoint: &Endpoint) -> io::Result<bool> {
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    rt.block_on(async {
        tokio::time::timeout(Duration::from_secs(3), async {
            let (response, driver) = endpoint.send(Method::GET, "/", None, "text/html").await?;
            driver.abort();
            Ok(response.status().is_success()
                && response
                    .headers()
                    .get("content-type")
                    .and_then(|v| v.to_str().ok())
                    .is_some_and(|v| v.starts_with("text/html")))
        })
        .await
        .map_err(|_| io::Error::other("Gateway web request timed out."))?
    })
}

pub(super) fn web(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let missing = || {
        io::Error::other(
            "The Vis web app is not installed with this runtime. Install the Companion web bundle and set VIS_WEB_DIR to its directory.",
        )
    };
    let endpoint = if let Some(endpoint) = Endpoint::remote(globals)? {
        endpoint.health()?;
        endpoint
    } else {
        let opt = Options::new(globals, args)?;
        let target = Target::new(&opt)?;
        if let Some((endpoint, _)) = target.discover()? {
            endpoint
        } else if let Some(host) = args
            .value("host")
            .filter(|h| !loopback(h) && *h != "0.0.0.0")
        {
            let remote = Globals {
                gateway: Some(crate::server::url(host, opt.port)),
                gateway_token: globals.gateway_token.clone(),
                ..Default::default()
            };
            let endpoint = Endpoint::remote(&remote)?.ok_or_else(missing)?;
            endpoint.health()?;
            endpoint
        } else {
            if crate::site::web_root().is_none() {
                return Err(missing());
            }
            target.start(globals)?.0
        }
    };
    if !has_web(&endpoint)? {
        return Err(missing());
    }
    let launch = endpoint.request(Method::POST, "/v1/web/launches", None)?;
    let bad = || io::Error::other("The gateway did not return a web launch link.");
    let code = launch["code"].as_str().ok_or_else(bad)?;
    let id = launch["gateway_id"].as_str().ok_or_else(bad)?;
    let base = endpoint.url();
    let link = format!(
        "{base}/#launch={}&gw={}",
        history::escaped(code),
        history::escaped(id)
    );
    let mut output = if args.flag("pair") {
        pair_endpoint(&endpoint, advertise(args).as_deref(), false)?
    } else {
        String::new()
    };
    if args.flag("no-open") {
        output.push_str(&link);
        output.push('\n');
    } else {
        #[cfg(target_os = "macos")]
        let mut open = Command::new("open");
        #[cfg(windows)]
        let mut open = Command::new("rundll32");
        #[cfg(windows)]
        open.arg("url.dll,FileProtocolHandler");
        #[cfg(all(not(windows), not(target_os = "macos")))]
        let mut open = Command::new("xdg-open");
        if open.arg(&link).status().is_ok_and(|s| s.success()) {
            output.push_str(&format!("Vis web app: {base}/\n"));
        } else {
            output.push_str(&format!("Open this link in a browser: {link}\n"));
        }
    }
    Ok(Output::stdout(output))
}

pub(super) fn doctor(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let days = args
        .value("days")
        .map(|value| {
            value
                .parse::<u64>()
                .ok()
                .filter(|days| *days > 0)
                .ok_or_else(|| io::Error::other("Use a positive whole number of days."))
        })
        .transpose()?;
    let opt = Options::new(globals, args)?;
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    {
        use crate::host::runtime::doctor;
        use std::io::IsTerminal;
        if args.flag("purge") {
            return Ok(
                match doctor::purge(&opt.home, &opt.db, days, args.flag("dry-run")) {
                    Ok(text) => Output::stdout(format!("{text}\n")),
                    Err(text) => Output {
                        stderr: format!("{text}\n"),
                        code: 1,
                        ..Output::default()
                    },
                },
            );
        }
        let endpoint = match Endpoint::remote(globals)? {
            Some(endpoint) => endpoint.health().ok().map(|_| endpoint),
            None => Target::new(&opt)
                .ok()
                .and_then(|target| target.discover().ok().flatten())
                .map(|(endpoint, _)| endpoint),
        };
        // The doctor checks run in a runtime. A request makes its own runtime,
        // so it runs on a different thread.
        let get = |path: &str| match &endpoint {
            Some(endpoint) => std::thread::scope(|scope| {
                scope
                    .spawn(|| endpoint.request(hyper::Method::GET, path, None))
                    .join()
                    .unwrap_or_else(|_| Err(io::Error::other("The gateway request failed.")))
            }),
            None => Err(io::Error::other("The gateway is not running.")),
        };
        let gateway: Option<&doctor::Get<'_>> = endpoint.is_some().then_some(&get);
        let root = std::env::current_dir().and_then(std::fs::canonicalize)?;
        let messages = doctor::run(&doctor::Inputs {
            home: &opt.home,
            db: &opt.db,
            root: &root,
            days,
            gateway,
        });
        let ansi = io::stdout().is_terminal();
        let mut output = Output::stdout(format!("{}\n", doctor::format_output(&messages, ansi)));
        output.code = doctor::exit_code(&messages);
        Ok(output)
    }
    #[cfg(not(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    )))]
    {
        let _ = (days, opt);
        Ok(Output::unimplemented())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn pairing_uses_explicit_base_and_rejects_embedded_user_info() {
        assert_eq!(
            advertised_url("[fd00::2]", 12).unwrap(),
            "http://[fd00::2]:12"
        );
        assert_eq!(
            advertised_url("https://example.test/vis/", 12).unwrap(),
            "https://example.test/vis"
        );
        assert!(advertised_url("http://bad@example.test", 12).is_err());
        assert!(advertised_url("https://example.test/#bad", 12).is_err());
        assert!(advertised_url("ssh://example.test", 12).is_err());
        let link = pairing(
            "127.0.0.1",
            12,
            None,
            Some("phone.test:80"),
            Some("fixture+1"),
        )
        .unwrap();
        assert!(link.contains("vis://gateway?url=http%3A%2F%2Fphone.test%3A80&token=fixture%2B1"));
        assert!(
            pairing("127.0.0.1", 12, None, None, None)
                .unwrap()
                .contains("not pairable")
        );
    }
}
