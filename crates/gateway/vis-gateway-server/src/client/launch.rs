use super::*;
use vis_contract::{env::Var, foreign, web::WebLaunch};

mod pairing;

pub(crate) fn advertise(args: &Arguments) -> Option<String> {
    args.value(Name::Advertise)
        .map(str::to_owned)
        .or_else(|| Var::GatewayAdvertise.text())
}

/// The part of `config.yml` about this gateway.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Global {
    #[serde(deserialize_with = "foreign::object")]
    gateway: GatewayConfig,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct GatewayConfig {
    #[serde(deserialize_with = "foreign::given")]
    advertise: Option<Value>,
}

// A checkout must never select the recipient of a pairing link.
pub(crate) fn host_address(home: &Path) -> io::Result<Option<String>> {
    let (_, config) = set::read_at(home, None)?;
    let global: Global = foreign::view(config.layer(vis_config::Tier::GlobalYaml));
    let Some(value) = global.gateway.advertise else {
        return Ok(None);
    };
    let address = value
        .as_str()
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .ok_or_else(|| argument("Set gateway.advertise to a non-empty gateway address."))?;
    Ok(Some(address.to_owned()))
}

pub(crate) fn loopback(host: &str) -> bool {
    host == "localhost"
        || crate::server::host_name(host)
            .parse::<std::net::IpAddr>()
            .is_ok_and(|ip| ip.is_loopback())
}

fn valid_port(authority: &hyper::http::uri::Authority) -> bool {
    authority.as_str() == authority.host() || authority.port_u16().is_some_and(|port| port != 0)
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
        if !valid_port(&host) {
            return Err(bad());
        }
        if host.port().is_some() {
            format!("http://{host}")
        } else {
            format!("http://{host}:{port}")
        }
    };
    url.truncate(url.trim_end_matches('/').len());
    let uri: Uri = url.parse().map_err(|_| bad())?;
    if !matches!(uri.scheme_str(), Some("http" | "https"))
        || uri.authority().is_none_or(|a| {
            a.as_str().contains('@')
                || a.host().is_empty()
                || (text.contains("://") && !valid_port(a))
        })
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
    let status = endpoint.status()?;
    let host = status.host.as_str();
    let target = endpoint.local_pid.is_none().then(|| endpoint.url());
    if strict && target.is_none() && loopback(host) && advertised.is_none() {
        let tailscale = crate::server::tailscale_hosts().into_iter().next();
        return Err(io::Error::other(pairing::loopback_error(
            host,
            tailscale.as_deref(),
        )));
    }
    let token = if status.require_token {
        Some(
            endpoint
                .token
                .as_deref()
                .ok_or_else(|| argument("Pairing needs the gateway token."))?,
        )
    } else {
        None
    };
    pairing(host, status.port, target.as_deref(), advertised, token)
}

pub(super) fn pair(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let (endpoint, address) = if let Some(endpoint) = Endpoint::remote(globals)? {
        endpoint.health()?;
        (endpoint, advertise(args))
    } else {
        let mut opt = Options::new(globals, args)?;
        opt.use_host_address()?;
        let target = Target::new(&opt)?;
        let Some((endpoint, _)) = target.discover()? else {
            return Err(io::Error::other(pairing::not_running_error()));
        };
        (endpoint, opt.advertise)
    };
    Ok(Output::stdout(pair_endpoint(
        &endpoint,
        address.as_deref(),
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
                    .get(Header::ContentType.name())
                    .and_then(|v| v.to_str().ok())
                    .is_some_and(|v| v.starts_with("text/html")))
        })
        .await
        .map_err(|_| io::Error::other("Gateway web request timed out."))?
    })
}

fn local_web(
    opt: &mut Options,
    start: impl FnOnce(&Options) -> io::Result<Endpoint>,
) -> io::Result<Endpoint> {
    if opt.pair {
        opt.use_host_address()?;
    }
    start(opt)
}

pub(super) fn web(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let missing = || {
        io::Error::other(
            "The Vis web app is not installed with this runtime. Install the Companion web bundle and set VIS_WEB_DIR to its directory.",
        )
    };
    let (endpoint, address) = if let Some(endpoint) = Endpoint::remote(globals)? {
        endpoint.health()?;
        (endpoint, advertise(args))
    } else {
        let mut opt = Options::new(globals, args)?;
        let endpoint = if let Some((endpoint, _)) = Target::new(&opt)?.discover()? {
            if opt.pair {
                opt.use_host_address()?;
            }
            endpoint
        } else if let Some(host) = args
            .value(Name::Host)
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
            local_web(&mut opt, |opt| Ok(Target::new(opt)?.start(globals)?.0))?
        };
        (endpoint, opt.advertise)
    };
    if !has_web(&endpoint)? {
        return Err(missing());
    }
    let launch: WebLaunch = endpoint.request(Method::POST, "/v1/web/launches", None)?;
    let base = endpoint.url();
    let link = format!(
        "{base}/#launch={}&gw={}",
        escaped(&launch.code),
        escaped(&launch.gateway_id)
    );
    let mut output = if args.flag(Name::Pair) {
        pair_endpoint(&endpoint, address.as_deref(), false)?
    } else {
        String::new()
    };
    if args.flag(Name::NoOpen) {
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
        .value(Name::Days)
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
        use crate::host::runtime::doctor::{self, Served};
        use vis_contract::{provider::RouterFleet, voice::VoiceModel};

        /// The doctor checks run in a runtime. A request makes its own runtime,
        /// so it runs on a different thread.
        struct Apart<'a>(&'a Endpoint);
        impl Apart<'_> {
            fn get<T: DeserializeOwned + Send>(&self, path: &str) -> io::Result<T> {
                thread::scope(|scope| {
                    let read = scope.spawn(|| self.0.get(path));
                    let failed = |_| Err(io::Error::other("The gateway request failed."));
                    read.join().unwrap_or_else(failed)
                })
            }
        }
        impl Served for Apart<'_> {
            fn fleet(&self, path: &str) -> io::Result<RouterFleet> {
                self.get(path)
            }
            fn model(&self, path: &str) -> io::Result<VoiceModel> {
                self.get(path)
            }
        }
        use std::io::IsTerminal;
        if args.flag(Name::Purge) {
            return Ok(
                match doctor::purge(&opt.home, &opt.db, days, args.flag(Name::DryRun)) {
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
        let gateway = endpoint.as_ref().map(Apart);
        let root = env::current_dir().and_then(fs::canonicalize)?;
        let messages = doctor::run(&doctor::Inputs {
            home: &opt.home,
            db: &opt.db,
            root: &root,
            days,
            gateway: gateway.as_ref().map(|gateway| gateway as &dyn Served),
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
    fn pairing_address_uses_only_the_host_config() {
        const CHILD: &str = "VIS_TEST_PAIR_ADDRESS";
        if let Ok(expected) = env::var(CHILD) {
            let mut args = Arguments::default();
            args.give(Name::Pair, Some("true".into()));
            if expected == "invalid" {
                let mut opt = Options::new(&Globals::default(), &args).unwrap();
                assert!(local_web(&mut opt, |_| panic!("started before validation")).is_err());
                assert!(Options::for_start(&Globals::default(), &args).is_err());
                return;
            }
            let read = |args: &Arguments| {
                Options::for_start(&Globals::default(), args)
                    .unwrap()
                    .advertise
            };
            assert_eq!(read(&args).unwrap_or_default(), expected);
            args.give(Name::Advertise, Some(" ".into()));
            assert!(Options::for_start(&Globals::default(), &args).is_err());
            args.give(Name::Advertise, Some("cli.test".into()));
            assert_eq!(read(&args).as_deref(), Some("cli.test"));
            return;
        }
        let root = env::temp_dir().join(format!("vis-pair-address-{}", process::id()));
        fs::create_dir(&root).unwrap();
        let home = root.join("home");
        fs::create_dir(&home).unwrap();
        fs::create_dir(root.join(".vis")).unwrap();
        for path in ["vis.yml", ".vis/config.yml"] {
            fs::write(root.join(path), "gateway: {advertise: project.test}\n").unwrap();
        }
        let run = |expected: &str, address: &str| {
            let result = Command::new(env::current_exe().unwrap())
                .arg("client::launch::tests::pairing_address_uses_only_the_host_config")
                .arg("--exact")
                .current_dir(&root)
                .env_clear()
                .env("VIS_HOME", &home)
                .env("VIS_GATEWAY_ADVERTISE", address)
                .env(CHILD, expected)
                .output()
                .unwrap();
            assert!(
                result.status.success()
                    && String::from_utf8_lossy(&result.stdout).contains("1 passed"),
                "{}",
                String::from_utf8_lossy(&result.stdout)
            );
        };
        run("", "");
        fs::write(home.join("config.yml"), "gateway: {advertise: host.test}\n").unwrap();
        run("env.test", "env.test");
        run("host.test", "");
        fs::write(
            home.join("config.yml"),
            "gateway: {advertise: 'ftp://invalid.test'}\n",
        )
        .unwrap();
        run("invalid", "");
        for value in [
            "false",
            "' '",
            "null",
            "'https://host.test:65536'",
            "'host.test:0'",
        ] {
            fs::write(
                home.join("config.yml"),
                format!("gateway: {{advertise: {value}}}\n"),
            )
            .unwrap();
            run("invalid", "");
        }
        fs::remove_dir_all(root).unwrap();
    }

    #[test]
    fn remote_pairing_rejects_blank_address() {
        assert!(
            pairing(
                "localhost",
                7890,
                Some("https://remote.test"),
                Some(" "),
                Some("fixture")
            )
            .is_err()
        );
    }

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
        for url in [
            "http://bad@example.test",
            "https://example.test/#bad",
            "ssh://example.test",
        ] {
            assert!(advertised_url(url, 12).is_err(), "{url}");
        }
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
