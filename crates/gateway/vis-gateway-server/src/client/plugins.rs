//! Panel packages use the same owner API and digest checks as Companion.
use super::{SLOW, attached, table, wire};
use crate::{argument, plugin_download::Download};
use hyper::{Method, Uri, http::uri::Scheme};
use std::{
    fs::File,
    io::{self, Read},
};
use vis_cli::{Arguments, Globals, Name, Output, Plugin};
use vis_contract::extensions::{
    PluginCatalog, PluginCommand, PluginCommandOperation as Operation, PluginPackage,
    PluginSnapshot,
};
use vis_contract::package::Sha256;

const LIMIT: usize = 16 * 1024 * 1024;

pub(crate) fn command(globals: &Globals, op: Plugin, args: &Arguments) -> Option<Output> {
    let source = args
        .value(Name::Source)
        .filter(|path| args.flag(Name::Panel) || (!args.flag(Name::Revision) && is_panel(path)));
    if !args.flag(Name::Panel) && source.is_none() {
        return None;
    }
    Some(execute(globals, op, args, source).unwrap_or_else(Output::user_error))
}

fn is_panel(source: &str) -> bool {
    if !source.contains("://") {
        return source.ends_with(".visplugin")
            && !source.starts_with("github:")
            && !source.starts_with("gitlab:");
    }
    let Ok(url) = source.parse::<Uri>() else {
        return source.starts_with("https://") || source.ends_with(".visplugin");
    };
    if url.path().ends_with(".visplugin") {
        return url.scheme_str() != Some("s3");
    }
    url.scheme() == Some(&Scheme::HTTPS)
        && !url
            .host()
            .is_some_and(|host| host.eq_ignore_ascii_case("github.com"))
        && ![".git", ".tar", ".zip", ".tgz", ".tar.gz", ".json"]
            .iter()
            .any(|ext| url.path().ends_with(ext))
}

fn download(source: &str) -> io::Result<Vec<u8>> {
    let invalid = || argument("Use a direct HTTPS panel URL without credentials or a fragment.");
    let url = source.parse::<Uri>().map_err(|_| invalid())?;
    let authority = url.authority().ok_or_else(invalid)?;
    if url.scheme() != Some(&Scheme::HTTPS)
        || source.contains(['#', '\\'])
        || authority.as_str().contains(['@', '%'])
        || authority.host().is_empty()
        || (authority.port_u16().is_none() && authority.as_str() != authority.host())
    {
        return Err(invalid());
    }
    let fetch = Download {
        accept: "application/json, application/octet-stream",
        limit: LIMIT,
        unavailable: "Could not download the panel plugin over HTTPS.",
        not_found: "The panel plugin was not found.",
        too_large: "Plugin package exceeds 16 MiB.",
    };
    let http = vis_llm::native::NativeHttp::from_env()?;
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?
        .block_on(fetch.read(&http, source.to_owned()))
}

fn read_local(path: &str) -> io::Result<Vec<u8>> {
    let file = File::open(path)?;
    let meta = file.metadata()?;
    let limit = u64::try_from(LIMIT).unwrap_or(u64::MAX);
    if !meta.is_file() || meta.len() > limit {
        return Err(argument("Choose a local .visplugin file up to 16 MiB."));
    }
    let mut buffer = Vec::new();
    file.take(limit.saturating_add(1))
        .read_to_end(&mut buffer)?;
    if buffer.len() > LIMIT {
        return Err(argument("Plugin package exceeds 16 MiB."));
    }
    Ok(buffer)
}

fn package(buffer: &[u8], expected: Option<Sha256>) -> io::Result<PluginPackage> {
    if expected.is_some_and(|pin| pin.0 != vis_codec::etag::sha256(buffer)) {
        return Err(argument("The plugin does not match --sha256."));
    }
    let package: PluginPackage =
        serde_json::from_slice(buffer).map_err(|_| argument("Invalid .visplugin package."))?;
    let manifest = &package.manifest;
    if manifest.grants.is_some() || manifest.disabled.is_some() || manifest.digest.is_some() {
        return Err(argument(
            "A package cannot supply gateway permissions or installation state.",
        ));
    }
    Ok(package)
}

fn validate(
    op: Plugin,
    args: &Arguments,
    source: Option<&str>,
) -> io::Result<Option<PluginPackage>> {
    if [
        Name::Project,
        Name::Global,
        Name::Save,
        Name::Revision,
        Name::Subdirectory,
        Name::AllowHttp,
    ]
    .iter()
    .any(|name| args.flag(*name))
    {
        return Err(argument(
            "Panel plugins apply to the selected gateway. Omit runtime, archive and scope flags.",
        ));
    }
    match (op, source) {
        (Plugin::Install | Plugin::Update, Some(path)) => {
            if !args.flag(Name::Trust) {
                return Err(argument(
                    "Review this plugin and pass --trust to vis-agent plugin install or update.",
                ));
            }
            let expected = args
                .value(Name::Sha256)
                .map(str::parse)
                .transpose()
                .map_err(argument)?;
            let bytes = if path.contains("://") || path.starts_with("//") || path.starts_with(r"\\")
            {
                download(path)?
            } else {
                read_local(path)?
            };
            package(&bytes, expected).map(Some)
        }
        (Plugin::List | Plugin::Remove, None) => Ok(None),
        _ => Err(argument("Invalid panel command.")),
    }
}

fn list(catalog: PluginCatalog) -> Output {
    let mut text = String::new();
    let columns = [
        table::Column::left("PLUGIN", 20).grow(),
        table::Column::left("VERSION", 14),
        table::Column::left("STATE", 10),
    ];
    let rows = catalog
        .plugins
        .into_iter()
        .map(|p| {
            let state = if p.disabled == Some(true) {
                "disabled"
            } else {
                "enabled"
            };
            vec![p.id, p.version.escape_default().to_string(), state.into()]
        })
        .collect::<Vec<_>>();
    table::render(&mut text, &columns, &rows);
    Output::stdout(text)
}

fn execute(
    globals: &Globals,
    op: Plugin,
    args: &Arguments,
    source: Option<&str>,
) -> io::Result<Output> {
    let package = validate(op, args, source)?;
    let endpoint = attached(globals, args)?;
    let catalog: PluginCatalog = endpoint.get("/v1/plugins")?;
    if op == Plugin::List {
        return Ok(list(catalog));
    }
    let id = package
        .as_ref()
        .map(|p| p.manifest.id.as_str())
        .or_else(|| args.value(Name::Name))
        .ok_or_else(|| argument("Missing plugin id."))?;
    let active = catalog.plugins.iter().find(|p| p.id == id);
    let (operation, message) = match op {
        Plugin::Install if active.is_some() => {
            return Err(argument(
                "Plugin already installed. Use vis-agent plugin update SOURCE --trust.",
            ));
        }
        Plugin::Install => (Operation::Install, "Installed"),
        Plugin::Update | Plugin::Remove if active.is_none() => {
            return Err(argument("No matching panel on this gateway."));
        }
        Plugin::Update => (Operation::Install, "Updated"),
        Plugin::Remove => (Operation::Uninstall, "Removed"),
        Plugin::List | Plugin::Sync => return Err(argument("Invalid panel command.")),
    };
    let mut command = PluginCommand::new(id.to_owned(), operation);
    command.digest = active
        .map(|p| {
            p.digest
                .clone()
                .ok_or_else(|| argument("Missing installed plugin digest."))
        })
        .transpose()?;
    command.package = package;
    let snapshot: PluginSnapshot = endpoint.request_for(
        SLOW,
        Method::POST,
        "/v1/plugins/actions/run",
        Some(wire(&command)),
    )?;
    if snapshot.installed == (op == Plugin::Remove) {
        return Err(argument(
            "Unexpected gateway response. Check vis-agent plugin list --panel.",
        ));
    }
    Ok(Output::stdout(format!(
        "{message} {}.\n",
        command.id.escape_default()
    )))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn https_panel_sources_require_trust_before_any_request() {
        for op in [Plugin::Install, Plugin::Update] {
            for url in [
                "https://example.invalid/demo.visplugin",
                "https://example.invalid/demo.visplugin?signature=secret",
                "https://example.invalid/download?item=secret",
                "https://example.invalid/download",
                "https://example.invalid/download?filename=plugin.zip",
                "https://github.com/me/app/raw/file.visplugin",
            ] {
                let mut args = Arguments::default();
                args.give(Name::Source, Some(url.into()));
                let output = command(&Globals::default(), op, &args).expect("panel source");
                assert!(output.stderr.contains("--trust"), "{}", output.stderr);
                assert!(!output.stderr.contains("secret"));
            }
        }
    }

    #[test]
    fn git_archives_and_indexes_stay_with_their_installers_unless_explicit() {
        for source in [
            "owner/tool",
            "https://github.com/owner/tool",
            "https://example.invalid/tool.git",
            "https://example.invalid/tool.tar",
            "https://example.invalid/tool.zip?token=secret",
            "https://example.invalid/tool.tar.gz",
            "https://example.invalid/tool.tgz",
            "https://example.invalid/vis-extension-release.json",
            "https://example.invalid/tool.json?key=secret",
            "s3://bucket/asset",
            "github:owner/tool",
            "gitlab:owner/tool",
        ] {
            let mut args = Arguments::default();
            args.give(Name::Source, Some(source.into()));
            let install = |args: &Arguments| command(&Globals::default(), Plugin::Install, args);
            assert!(install(&args).is_none(), "{source}");
            args.give(Name::Panel, None);
            assert!(install(&args).unwrap().stderr.contains("--trust"));
        }
        let mut args = Arguments::default();
        args.give(Name::Source, Some("owner/tool.visplugin".into()));
        args.give(Name::Revision, Some("a".repeat(40)));
        assert!(command(&Globals::default(), Plugin::Install, &args).is_none());
    }

    #[test]
    fn reject_unsafe_panel_links_without_echoing_secrets() {
        for source in [
            "http://example.invalid/tool.visplugin?key=secret",
            "https://user:secret@example.invalid/tool.visplugin",
            "https://user%40secret.example.invalid/tool.visplugin",
            "https://example.invalid/tool.visplugin#secret",
            "https://example.invalid:bad/tool.visplugin?key=secret",
            r"\\secret\share\tool.visplugin",
        ] {
            let mut args = Arguments::default();
            args.give(Name::Source, Some(source.into()));
            args.give(Name::Trust, None);
            let output = command(&Globals::default(), Plugin::Install, &args).unwrap();
            assert!(output.stderr.contains("HTTPS"), "{}", output.stderr);
            assert!(!output.stderr.contains("secret"));
        }
    }

    #[test]
    fn verify_original_panel_bytes_before_decoding() {
        let manifest = vis_contract::extensions::PluginManifest::new(
            "fixture".into(),
            "Fixture".into(),
            "Example".into(),
            "1".into(),
            "list".into(),
            vec!["sidebar".into()],
            vec![],
        );
        let mut fixture = PluginPackage::new(manifest, "backend".into(), "web".into());
        let bytes = wire(&fixture);
        let pin = Some(Sha256(vis_codec::etag::sha256(&bytes)));
        assert_eq!(package(&bytes, pin).unwrap().manifest.id, "fixture");
        let changed = [bytes.as_ref(), b"\n"].concat();
        assert!(package(&changed, None).is_ok());
        for body in [changed.as_slice(), b"invalid"] {
            let error = package(body, pin).unwrap_err();
            assert!(error.to_string().contains("--sha256"));
        }
        fixture.manifest.grants = Some(vec!["network".into()]);
        assert!(package(&wire(&fixture), None).is_err());
    }

    #[test]
    fn panel_install_checks_trust_and_scope_before_opening_a_file_or_gateway() {
        let mut args = Arguments::default();
        args.give(Name::Source, Some("example.visplugin".into()));
        let install =
            |args: &Arguments| command(&Globals::default(), Plugin::Install, args).unwrap();
        assert!(install(&args).stderr.contains("--trust"));
        args.give(Name::Trust, None);
        args.give(Name::Project, None);
        assert!(install(&args).stderr.contains("scope"));
        assert!(command(&Globals::default(), Plugin::Install, &Arguments::default()).is_none());
    }
}
