use crate::native::{Package, Target};
use std::{fs, io, path::Path};

/// Read the installed runtime store. Do not start a package or search elsewhere.
pub fn discover_installed(vis_home: &Path) -> io::Result<Vec<Package>> {
    let target = Target::host().ok_or_else(|| io::Error::from(io::ErrorKind::Unsupported))?;
    match fs::symlink_metadata(vis_home.join("runtimes")) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(Vec::new()),
        entry => {
            entry?;
            Package::discover_at(vis_home, target)
        }
    }
}
