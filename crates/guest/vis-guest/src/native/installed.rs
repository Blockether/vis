use crate::{
    native::{Package, Target},
    runtime::Descriptor,
};
use std::{fs, io, path::Path};

/// Read the installed runtime store. Do not start a package or search elsewhere.
pub fn discover_installed(vis_home: &Path) -> io::Result<Vec<Package>> {
    discover_installed_where(vis_home, |_| true)
}

/// Read the newest installed revision of each package accepted by the host.
pub fn discover_installed_where(
    vis_home: &Path,
    accepts: impl Fn(&Descriptor) -> bool,
) -> io::Result<Vec<Package>> {
    let target = Target::host().ok_or_else(|| io::Error::from(io::ErrorKind::Unsupported))?;
    match fs::symlink_metadata(vis_home.join("runtimes")) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(Vec::new()),
        entry => {
            entry?;
            Package::discover_at_where(vis_home, target, accepts)
        }
    }
}
