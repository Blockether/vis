//! The shapes of the contract as types: Rust types for `vis-contract` and TypeScript types for
//! the Companion.
//!
//! `model` reads the schemas. `list` names the shapes that Rust code uses. `types` reads them and
//! each shape that they lead to, and refuses a form that it cannot say without a loss. `rust`
//! prints these types, and `events` the enum of the session events. `typescript` prints every definition of the wire schemas.
use std::{io, path::Path};

mod events;
mod list;
mod model;
mod rust;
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

/// The file name and the source of each generated module.
pub(crate) fn generate(root: &Path) -> io::Result<Vec<(String, String)>> {
    let files = render(&Documents::read(root)?, list::SHAPES).map_err(io::Error::other)?;
    let source = root.join("crates/wire/vis-contract/src");
    for (name, _) in &files {
        let module = name.trim_end_matches("_gen.rs");
        let own = std::fs::read_to_string(source.join(format!("{module}.rs"))).unwrap_or_default();
        if !own.contains(&format!("include!(\"{name}\");")) {
            return Err(io::Error::other(format!(
                "vis-contract/src/{module}.rs must have `include!(\"{name}\");`."
            )));
        }
    }
    Ok(files)
}

/// The source of the wire types of the Companion.
pub(crate) fn typescript(root: &Path) -> io::Result<String> {
    typescript::print(&Documents::read(root)?).map_err(io::Error::other)
}

fn render(documents: &Documents, shapes: &[Shape]) -> Result<Vec<(String, String)>, String> {
    let items = types::Types::read(documents, shapes, list::SAME, list::PLAIN)?;
    let mut files = rust::print(&items);
    events::add(documents, &items, &mut files)?;
    Ok(files)
}

#[cfg(test)]
mod tests;
