//! The schema files of the contract and their compiled rules.
//!
//! The files are part of the build: a test can change its current folder, or run on another
//! machine. All rules share one copy of the files.
use jsonschema::{Draft, Registry, Retrieve, Uri, Validator};
use serde_json::{Value, json};
use std::{
    collections::HashMap,
    error::Error,
    sync::{Arc, LazyLock, Mutex, PoisonError},
};

pub(crate) const BASE: &str = "https://vis.blockether.com/schema/";

macro_rules! schemas {
    ($($name:literal)*) => {
        const FILES: &[(&str, &str)] =
            &[$(($name, include_str!(concat!("../../../contract/schema/", $name))),)*];
    };
}

schemas! {
    "activity.json"
    "agents.json"
    "apropos-resource.json"
    "automations.json"
    "built-in-manifest.json"
    "common.json"
    "config.json"
    "content.json"
    "council.json"
    "docs-site.json"
    "extension-host.json"
    "extension-release.json"
    "extension.json"
    "gateway.json"
    "jail-release.json"
    "keymap.json"
    "language-result.json"
    "media.json"
    "native-preload.json"
    "provider.json"
    "runtime-package.json"
    "runtime-protocol.json"
    "runtime-release.json"
    "runtime-session.json"
    "runtime.json"
    "sdk.json"
    "session-services.json"
    "shell-result.json"
    "speech-assets.json"
    "state.json"
    "symbol.json"
    "task.json"
    "toggle.json"
    "transcription.json"
    "view.json"
    "voice.json"
}

/// Each file by its name.
static DOCUMENTS: LazyLock<Result<HashMap<&str, Value>, String>> = LazyLock::new(|| {
    let read = |&(name, text): &(&'static str, &str)| {
        let schema = serde_json::from_str(text).map_err(|error| format!("{name}: {error}"))?;
        Ok((name, schema))
    };
    FILES.iter().map(read).collect()
});

static REGISTRY: LazyLock<Result<Registry<'static>, String>> = LazyLock::new(|| {
    let documents = DOCUMENTS.as_ref()?;
    let mut registry = Registry::new().draft(Draft::Draft202012).retriever(NoOther);
    for (name, schema) in documents {
        let add = registry.add(format!("{BASE}{name}"), schema);
        registry = add.map_err(|error| error.to_string())?;
    }
    registry.prepare().map_err(|error| error.to_string())
});

/// Refuses a schema that is not a file of the contract.
struct NoOther;

impl Retrieve for NoOther {
    fn retrieve(&self, uri: &Uri<String>) -> Result<Value, Box<dyn Error + Send + Sync>> {
        Err(format!("A Vis schema cannot refer to {uri}").into())
    }
}

pub(crate) fn document(name: &str) -> Result<&'static Value, String> {
    let schema = DOCUMENTS.as_ref()?.get(name);
    schema.ok_or_else(|| format!("The contract has no schema file {name:?}"))
}

/// The rules of a reference. Each reference is compiled once.
pub(crate) fn validator(reference: &str) -> Result<Arc<Validator>, String> {
    static BUILT: LazyLock<Mutex<HashMap<String, Arc<Validator>>>> = LazyLock::new(Mutex::default);
    let built = || BUILT.lock().unwrap_or_else(PoisonError::into_inner);
    if let Some(validator) = built().get(reference) {
        return Ok(validator.clone());
    }
    let validator = jsonschema::options()
        .with_draft(Draft::Draft202012)
        .with_registry(REGISTRY.as_ref()?)
        .with_retriever(NoOther)
        .build(&json!({"$ref": reference}))
        .map_err(|error| format!("Cannot load {reference}: {error}"))?;
    let validator = Arc::new(validator);
    built().insert(reference.to_owned(), validator.clone());
    Ok(validator)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_build_has_each_schema_file() {
        let folder = concat!(env!("CARGO_MANIFEST_DIR"), "/../../contract/schema");
        let mut names: Vec<_> = std::fs::read_dir(folder)
            .unwrap()
            .map(|file| file.unwrap().file_name().into_string().unwrap())
            .filter(|name| name.ends_with(".json"))
            .collect();
        names.sort();
        assert_eq!(names, FILES.iter().map(|file| file.0).collect::<Vec<_>>());
    }

    #[test]
    fn a_schema_refers_only_to_files_of_the_contract() {
        assert!(document("gateway.json").is_ok());
        assert!(document("no-such-file.json").is_err());
        assert!(validator("https://example.com/gateway.json").is_err());
    }
}
