use std::collections::BTreeSet;
use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::process::Command;

pub(crate) fn check(root: &Path) -> io::Result<()> {
    let root = root.canonicalize()?;
    let output = Command::new(env!("CARGO"))
        .args(["metadata", "--locked", "--no-deps", "--format-version", "1"])
        .current_dir(&root)
        .output()?;
    if !output.status.success() {
        return Err(io::Error::other(
            String::from_utf8_lossy(&output.stderr).trim().to_owned(),
        ));
    }
    let metadata: serde_json::Value = serde_json::from_slice(&output.stdout)?;
    let packages = metadata["packages"]
        .as_array()
        .ok_or_else(|| io::Error::other("Missing workspace packages in Cargo metadata."))?;
    let members = packages
        .iter()
        .map(|package| {
            package["manifest_path"]
                .as_str()
                .ok_or_else(|| io::Error::other("Missing manifest path in Cargo metadata."))
                .and_then(|path| Path::new(path).canonicalize())
        })
        .collect::<io::Result<BTreeSet<_>>>()?;
    let mut manifests = BTreeSet::new();
    // The gateway crates and the terminal client crates form one Cargo workspace.
    for dir in ["crates", "apps/vis-tui/crates"] {
        collect(&root.join(dir), &mut manifests)?;
    }
    if manifests != members {
        let relative = |paths: Vec<&PathBuf>| -> Vec<String> {
            paths
                .into_iter()
                .map(|path| {
                    path.strip_prefix(&root)
                        .unwrap_or(path)
                        .display()
                        .to_string()
                })
                .collect()
        };
        return Err(io::Error::other(format!(
            "Cargo workspace: {} members, {} manifests; missing members: {:?}; extra members: {:?}",
            members.len(),
            manifests.len(),
            relative(manifests.difference(&members).collect()),
            relative(members.difference(&manifests).collect()),
        )));
    }
    println!("Cargo workspace: {} manifests are members", members.len());
    Ok(())
}

fn collect(dir: &Path, manifests: &mut BTreeSet<PathBuf>) -> io::Result<()> {
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        if entry.file_type()?.is_dir() {
            collect(&entry.path(), manifests)?;
        } else if entry.file_name() == "Cargo.toml" {
            manifests.insert(entry.path().canonicalize()?);
        }
    }
    Ok(())
}
