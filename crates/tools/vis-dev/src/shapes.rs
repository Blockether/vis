//! The shapes of the contract as types: Rust types for `vis-contract`, TypeScript types for the
//! Companion and those of the SDK.
//!
//! `model` reads the schemas. `list` names the shapes that Rust code uses. `types` reads them and
//! each shape that they lead to, and refuses a form that it cannot say without a loss. `rust`
//! prints these types, and `events` the enum of the session events. `typescript` prints every
//! definition of the wire schemas, and the types of the speech package. `schema` joins the parts of an object, and `sdk` prints the
//! answers of the routes and the events.
use std::{
    io,
    path::{Path, PathBuf},
};

mod events;
mod list;
mod model;
mod rust;
mod schema;
mod sdk;
mod types;
mod typescript;

use model::Documents;

/// One place of the contract and its Rust name. The choices here belong to Rust, not to the
/// contract.
struct Shape {
    name: &'static str,
    /// The module of `vis-contract` that includes the generated file.
    module: &'static str,
    file: &'static str,
    pointer: &'static str,
    /// Derives beside those that each type has.
    derives: &'static [&'static str],
    /// The id type of a text field, or of the texts in a list field, that its name does not tell.
    ids: &'static [(&'static str, &'static str)],
}

/// The path and the source of each file with the types of the contract.
pub(crate) fn generate(root: &Path) -> io::Result<Vec<(PathBuf, String)>> {
    let documents = Documents::read(root)?;
    let module = Path::new("crates/wire/vis-contract/src");
    let mut files = Vec::new();
    for (name, source) in render(&documents, list::SHAPES).map_err(io::Error::other)? {
        let own = name.replace("_gen.rs", ".rs");
        let text = std::fs::read_to_string(root.join(module).join(&own)).unwrap_or_default();
        if !text.contains(&format!("include!(\"{name}\");")) {
            return Err(io::Error::other(format!(
                "vis-contract/src/{own} must have `include!(\"{name}\");`."
            )));
        }
        files.push((module.join(name), source));
    }
    let types = typescript::print(&documents).map_err(io::Error::other)?;
    files.push(("apps/vis-companion/src/lib/wire.generated.ts".into(), types));
    let types = typescript::print_file(&documents, "transcription").map_err(io::Error::other)?;
    let path = "packages/vis-speech/src/transcription.generated.ts";
    files.push((path.into(), types));
    let types = sdk::print(&documents).map_err(io::Error::other)?;
    files.push((Path::new(SDK_DIR).join("_types_generated.py"), types));
    Ok(files)
}

pub(super) const SDK_DIR: &str = "crates/gateway/vis-python-runtime/sdk/src/blockether/vis";

fn render(documents: &Documents, shapes: &[Shape]) -> Result<Vec<(String, String)>, String> {
    let items = types::Types::read(documents, shapes, list::SAME, list::PLAIN)?;
    let files = list::STRICT.iter();
    let shapes = list::STRICT_SHAPES.iter();
    let strict = files
        .flat_map(|file| documents.definitions(file))
        .chain(shapes.map(|(file, pointer)| model::At::new(file, pointer)))
        .collect();
    let mut files = rust::print(
        &items,
        &documents.requests(),
        strict,
        &documents.patch_targets(),
    );
    events::add(documents, &items, &mut files)?;
    Ok(files)
}

#[cfg(test)]
mod tests;
