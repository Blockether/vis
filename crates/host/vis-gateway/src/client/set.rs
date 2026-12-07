//! `set runtime [ID]`: read or change the runtime for new sessions in `state.yml`.

use crate::config::NativeConfigFiles;
use crate::{Options, argument};
use serde_json::{Value, json};
use std::{io, rc::Rc};
use vis_cli::{Arguments, Globals, Output};
use vis_config::{Config, ConfigPaths, ConfigSources, Tier};

fn checked(id: &str) -> io::Result<&str> {
    if vis_config::validate(&json!({"runtime": id})).is_err() {
        return Err(argument(&format!(
            "Invalid runtime ID: {}. Use 1 to 40 lowercase letters, digits or hyphens. Start with a letter.",
            Value::from(id)
        )));
    }
    Ok(id)
}

pub(super) fn runtime(globals: &Globals, args: &Arguments) -> io::Result<Output> {
    let home = Options::new(globals, args)?.home;
    let root = std::env::current_dir()?.canonicalize()?;
    let text = |path: &std::path::Path| {
        path.to_str()
            .map(str::to_owned)
            .ok_or_else(|| argument("Use a UTF-8 path."))
    };
    let paths = ConfigPaths {
        home: text(&home)?,
        root: Some(text(&root)?),
    };
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    let config = rt
        .block_on(Config::read(
            Rc::new(NativeConfigFiles::default()),
            paths,
            ConfigSources::default(),
        ))
        .map_err(|error| io::Error::other(error.to_string()))?;
    if let Some(id) = args.value("id") {
        let id = checked(id)?.to_owned();
        rt.block_on(config.update(Tier::State, |raw| {
            if !raw.is_object() {
                *raw = json!({});
            }
            if let Some(map) = raw.as_object_mut() {
                map.insert("runtime".into(), json!(id));
            }
        }))
        .map_err(|error| io::Error::other(error.to_string()))?;
        return Ok(Output::stdout(format!("{id}\n")));
    }
    let flag = globals.runtime.clone().or_else(|| {
        std::env::var("VIS_RUNTIME")
            .ok()
            .filter(|id| !id.trim().is_empty())
    });
    let (id, source) = if let Some(id) = flag {
        (checked(&id)?.to_owned(), "flag")
    } else {
        let source = if config.raw().get("runtime").is_some() {
            "config"
        } else {
            "default"
        };
        let id = config
            .runtime()
            .map_err(|_| argument("Invalid runtime ID in the configuration."))?;
        (id, source)
    };
    Ok(Output::stdout(format!("{id} ({source})\n")))
}
