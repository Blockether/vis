//! The shapes of the contract as types: Rust structs for `vis-contract` and TypeScript types for
//! the Companion.
//!
//! `model` reads the schema and refuses each form that it does not know. `rust` prints the model.
//! `list` names the shapes for Rust. Add a shape there when code uses it. `typescript` prints
//! every definition of the wire schemas.
use std::{io, path::Path};

mod list;
mod model;
mod rust;
mod typescript;

use model::{Documents, Model};

/// One object schema and its Rust name. The choices here belong to Rust, not to the contract.
struct Shape {
    name: &'static str,
    /// The module of `vis-contract` that includes the generated file.
    module: &'static str,
    file: &'static str,
    pointer: &'static str,
    /// Derives other than `Clone`, `Debug`, `PartialEq`, `Serialize` and `Deserialize`.
    derives: &'static [&'static str],
    /// The id type of a text field, or of the texts in a list field.
    ids: &'static [(&'static str, &'static str)],
    /// True for a schema that allows other keys. The struct ignores them.
    is_open: bool,
}

/// The file name and the source of each generated module.
pub(crate) fn generate(root: &Path) -> io::Result<Vec<(String, String)>> {
    let mut documents = Documents::read(root)?;
    render(&mut documents, list::AGENTS).map_err(io::Error::other)
}

/// The source of the wire types of the Companion.
pub(crate) fn typescript(root: &Path) -> io::Result<String> {
    typescript::print(&Documents::read(root)?).map_err(io::Error::other)
}

fn render(documents: &mut Documents, shapes: &[Shape]) -> Result<Vec<(String, String)>, String> {
    let mut modules: Vec<&str> = shapes.iter().map(|shape| shape.module).collect();
    modules.dedup();
    let model = Model { documents, shapes };
    modules
        .into_iter()
        .map(|module| {
            let structs = shapes
                .iter()
                .filter(|shape| shape.module == module)
                .map(|shape| model.structure(shape))
                .collect::<Result<Vec<_>, _>>()?;
            Ok((format!("{module}_gen.rs"), rust::print(module, &structs)))
        })
        .collect()
}

#[cfg(test)]
mod tests;
