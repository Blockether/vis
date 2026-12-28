//! One call of a package tool in the jail, and the reply that the tool gives.

use crate::native::{CommandPaths, Package, PackageEnvironment, PackageOperation};
use serde::Deserialize;
use serde_json::{Map, Value};
use std::{fmt, io, process::ExitStatus, time::Instant};
use vis_policy::Profile;

/// One package tool operation that the host validated. The tool reads one JSON
/// request line and writes one JSON reply. The deadline covers I/O and exit.
pub struct PackageTool<'a> {
    pub package: &'a Package,
    pub operation: PackageOperation,
    pub paths: CommandPaths<'a>,
    pub request: &'a Map<String, Value>,
    pub profile: Profile,
    pub environment: &'a PackageEnvironment,
    pub deadline: Instant,
    pub output_limit: usize,
}

impl fmt::Debug for PackageTool<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("PackageTool")
            .field("operation", &self.operation)
            .finish_non_exhaustive()
    }
}

/// The keys of a package tool reply that say how the operation ended.
#[derive(Default, Deserialize)]
struct PackageReply {
    ok: Option<bool>,
    #[serde(default)]
    error: Value,
}

#[derive(Deserialize)]
struct PackageError {
    message: String,
}

/// Read a JSON object. A derived reader alone also takes a list as the fields in
/// their order.
fn object<'de, T: Deserialize<'de>>(value: &'de Value) -> Option<T> {
    value
        .is_object()
        .then(|| T::deserialize(value).ok())
        .flatten()
}

/// Read the reply of a package tool that ended. A refusal gives its own text as the error.
pub fn package_reply(bytes: &[u8], status: ExitStatus) -> io::Result<Value> {
    let reply: Value = serde_json::from_slice(bytes).map_err(io::Error::other)?;
    let PackageReply { ok, error } = object(&reply).unwrap_or_default();
    let refusal = match ok {
        Some(true) if status.success() => return Ok(reply),
        Some(true) => "Make the package tool exit with status zero on success.".into(),
        Some(false) => object(&error)
            .map(|PackageError { message }| message)
            .filter(|message| !message.trim().is_empty())
            .unwrap_or_else(|| {
                "The package tool refused the operation. Check its error reply.".into()
            }),
        None => "Set ok to true or false in the package tool reply.".into(),
    };
    Err(io::Error::other(refusal))
}
