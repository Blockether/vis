//! One call of a package tool in the jail.

use crate::native::{CommandPaths, Package, PackageEnvironment, PackageToolCommand};
use serde_json::{Map, Value};
use std::{fmt, time::Instant};
use vis_policy::Profile;

/// One call of the package tool that the host validated. The tool reads one JSON
/// request line and writes one JSON reply. The deadline covers I/O and exit.
pub struct PackageTool<'a> {
    pub package: &'a Package,
    pub command: PackageToolCommand,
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
            .field("command", &self.command)
            .finish_non_exhaustive()
    }
}
