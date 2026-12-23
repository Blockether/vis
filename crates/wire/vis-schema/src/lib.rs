//! JSON Schema 2020-12 validation for the gateway.
//!
//! This crate does not fetch references. Identifiers name resources in the
//! supplied document or the bundled meta-schema. The default asserts formats,
//! as the Vis structured output command does.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

mod eval;
mod formats;
mod idn;
mod number;
mod refs;
mod regex;
mod uri;

use refs::Index;
pub use regex::FindRegex;
use serde_json::Value;

/// The projected Skjema error. Paths are JSON Pointers; the root is `""`.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Problem {
    pub instance_path: String,
    pub schema_path: String,
    pub keyword: String,
    pub message: String,
    /// The keyword parameters of the Skjema error, such as `limit` or `missingProperty`,
    /// or null when the keyword has none.
    pub params: Box<Value>,
}

/// Validate a JSON value against a schema. Call [`check_schema`] first to
/// diagnose a schema independently of the answer and check all its `$ref`s.
pub fn validate(schema: &Value, instance: &Value) -> Result<(), Vec<Problem>> {
    validate_with_registry(schema, instance, &[], true)
}

/// Validate with a local resource registry and a caller-selected format policy.
/// The format-assertion vocabulary can still require formats in a resource.
/// Registry URIs are lookup names, not addresses to fetch.
#[doc(hidden)]
pub fn validate_with_registry(
    schema: &Value,
    instance: &Value,
    registry: &[(&str, &Value)],
    assert_formats: bool,
) -> Result<(), Vec<Problem>> {
    let bundled = refs::bundled();
    let index = Index::build(schema, bundled, registry).map_err(|p| vec![p])?;
    eval::validate(&index, &index.root, instance, assert_formats)
}

/// Check the draft 2020-12 meta-schema, regular expressions and static
/// references. `false` is a valid schema. A host that needs a schema which
/// can accept an answer must refuse a literal `false` separately.
pub fn check_schema(schema: &Value) -> Result<(), Vec<Problem>> {
    let bundled = refs::bundled();
    #[expect(
        clippy::expect_used,
        reason = "The build embeds the meta-schema files, and vis-gen checks them"
    )]
    let meta = bundled.last().expect("bundled draft 2020-12 meta-schema");
    let index = Index::build(meta, bundled, &[]).map_err(|p| vec![p])?;
    let root = refs::Entry {
        schema: meta,
        base: refs::META.to_owned(),
    };
    eval::validate(&index, &root, schema, false)
        .map_err(|mut problems| {
            // Vis enters the bundled document through a root `$ref`.
            for problem in &mut problems {
                problem.schema_path.insert_str(0, "/$ref");
            }
            problems
        })
        .and_then(|()| {
            let index = Index::build(schema, bundled, &[]).map_err(|p| vec![p])?;
            index.check_refs()
        })
}
