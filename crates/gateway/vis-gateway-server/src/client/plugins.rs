//! Panel packages use the same owner API and digest checks as Companion.
use super::{SLOW, attached, table, wire};
use crate::{
    argument,
    plugin_download::{self, PANEL_LIMIT},
};
use hyper::Method;
use std::io;
use vis_cli::{Arguments, Globals, Name, Output, Plugin};
use vis_contract::extensions::{
    PluginCatalog, PluginCommand, PluginCommandOperation as Operation, PluginPackage,
    PluginSnapshot,
};
use vis_contract::package::Sha256;

pub(crate) fn command(globals: &Globals, op: Plugin, args: &Arguments) -> Option<Output> {
    let run = || -> io::Result<Output> {
        if let Some(input) = args.value(Name::Source) {
            let bytes = plugin_download::read_plugin(input, args, None)?.ok_or_else(|| {
                argument("Install a native archive with vis-agent plugin install.")
            })?;
            return install_document(globals, op, args, &bytes);
        }
        check_scope(args)?;
        execute(globals, op, args, None)
    };
    if args.flag(Name::Panel)
        || !args.flag(Name::Revision)
            && args
                .value(Name::Source)
                .is_some_and(plugin_download::direct_source)
    {
        return Some(run().unwrap_or_else(Output::user_error));
    }
    None
}

/// Use the bytes already read by either CLI. Never fetch the URL a second time.
pub fn install_document(
    globals: &Globals,
    op: Plugin,
    args: &Arguments,
    bytes: &[u8],
) -> io::Result<Output> {
    if !matches!(op, Plugin::Install | Plugin::Update) {
        return Err(argument("Invalid panel command."));
    }
    let expected = plugin_download::review(args)?;
    if plugin_download::is_ustar(bytes) {
        if expected.is_none() {
            return Err(argument("A runtime archive needs --sha256 DIGEST."));
        }
        return Ok(crate::plugin_command(globals, op, args, Some(bytes)));
    }
    check_scope(args)?;
    execute(globals, op, args, Some(package(bytes, expected)?))
}

fn package(buffer: &[u8], expected: Option<Sha256>) -> io::Result<PluginPackage> {
    if buffer.len() > PANEL_LIMIT {
        return Err(argument("Plugin package exceeds 16 MiB."));
    }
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

fn check_scope(args: &Arguments) -> io::Result<()> {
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
    Ok(())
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
    package: Option<PluginPackage>,
) -> io::Result<Output> {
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
                "https://example.invalid/demo.json?signature=secret",
                "https://example.invalid/demo.zip?signature=secret",
                "https://example.invalid/demo.tar",
                "https://example.invalid/download.tar.gz",
                "https://example.invalid/download.tgz",
                "https://example.invalid/vis-extension-release.json",
                "https://example.invalid/demo.git",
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
    fn git_and_forge_releases_keep_their_resolvers() {
        for source in [
            "owner/tool",
            "s3://bucket/asset",
            "github:owner/tool",
            "gitlab:owner/tool",
        ] {
            let mut args = Arguments::default();
            args.give(Name::Source, Some(source.into()));
            assert!(command(&Globals::default(), Plugin::Install, &args).is_none());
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
        assert!(
            check_scope(&args)
                .unwrap_err()
                .to_string()
                .contains("scope")
        );
        assert!(command(&Globals::default(), Plugin::Install, &Arguments::default()).is_none());
    }
}
