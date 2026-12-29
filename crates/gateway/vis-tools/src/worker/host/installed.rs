use crate::worker::host::Package;
use std::{fs, io, path::Path};
use vis_contract::package::{Descriptor, Target};

/// Read the installed runtime store. Do not start a package or search elsewhere.
pub fn discover_installed(vis_home: &Path) -> io::Result<Vec<Package>> {
    discover_installed_where(vis_home, |_| true, |_, error| Err(error))
}

/// Read the newest installed revision of each package accepted by the host.
/// For unreadable or invalid packages, the callback may skip the entire ID or fail the scan.
pub fn discover_installed_where(
    vis_home: &Path,
    accepts: impl Fn(&Descriptor) -> bool,
    invalid: impl FnMut(&str, io::Error) -> io::Result<()>,
) -> io::Result<Vec<Package>> {
    let target = Target::host().ok_or_else(|| io::Error::from(io::ErrorKind::Unsupported))?;
    match fs::symlink_metadata(vis_home.join("runtimes")) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(Vec::new()),
        entry => {
            entry?;
            Package::discover_at_where(vis_home, target, accepts, invalid)
        }
    }
}
