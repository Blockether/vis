//! `set runtime [ID]`: read or change the runtime for new sessions in `state.yml`.

use crate::config::NativeConfigFiles;
use crate::{Options, argument};
use std::{io, sync::Arc};
use vis_cli::{Arguments, Globals, Name, Output};
use vis_config::{
    Config, ConfigPaths, ConfigSources, Tier,
    document::{self, Key},
};

fn checked(id: &str) -> io::Result<&str> {
    if vis_config::validate_at(&[Key::Runtime.wire()], id).is_err() {
        return Err(argument(&format!(
            "Invalid runtime ID: {id:?}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter."
        )));
    }
    Ok(id)
}

/// The configuration of the current folder.
fn read_config(home: &std::path::Path) -> io::Result<(tokio::runtime::Runtime, Config)> {
    let root = std::env::current_dir()?.canonicalize()?;
    read_at(home, Some(&root))
}

pub(super) fn read_at(
    home: &std::path::Path,
    root: Option<&std::path::Path>,
) -> io::Result<(tokio::runtime::Runtime, Config)> {
    let text = |path: &std::path::Path| {
        path.to_str()
            .map(str::to_owned)
            .ok_or_else(|| argument("Use a UTF-8 path."))
    };
    let paths = ConfigPaths {
        home: text(home)?,
        root: root.map(text).transpose()?,
    };
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    let config = rt
        .block_on(Config::read(
            Arc::new(NativeConfigFiles::default()),
            paths,
            ConfigSources::default(),
        ))
        .map_err(|error| io::Error::other(error.to_string()))?;
    Ok((rt, config))
}

/// The runtime for new sessions and where it comes from: `flag`, `config` or `default`.
pub(super) fn selected(globals: &Globals, args: &Arguments) -> io::Result<(String, &'static str)> {
    let flag = globals.runtime.clone().or_else(|| {
        std::env::var("VIS_RUNTIME")
            .ok()
            .filter(|id| !id.trim().is_empty())
    });
    if let Some(id) = flag {
        return Ok((checked(&id)?.to_owned(), "flag"));
    }
    let (_, config) = read_config(&Options::new(globals, args)?.home)?;
    let source = if config.provenance(&[Key::Runtime]).is_some() {
        "config"
    } else {
        "default"
    };
    let id = config
        .runtime()
        .map_err(|_| argument("Invalid runtime ID in the configuration."))?;
    Ok((id, source))
}

pub(super) fn runtime(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let Some(id) = args.value(Name::Id) else {
        let (id, source) = selected(globals, args)?;
        return Ok(Output::stdout(format!("{id} ({source})\n")));
    };
    let id = checked(id)?.to_owned();
    let (rt, config) = read_config(&Options::new(globals, args)?.home)?;
    rt.block_on(config.update(Tier::State, |raw| {
        document::set(raw, &[Key::Runtime.into()], &id);
    }))
    .map_err(|error| io::Error::other(error.to_string()))?;
    Ok(Output::stdout(format!("{id}\n")))
}
