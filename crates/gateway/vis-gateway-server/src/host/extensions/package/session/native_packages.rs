//! Select approved native packages without loading a language implementation.
use super::*;
use crate::host::extensions::package::native;
use vis_guest::native::Target;

pub(super) fn select(source: &PackageScope<'_>, review: &mut Review) {
    let Review {
        snapshots: selected,
        failed,
        ..
    } = review;
    let Some(target) = Target::host() else { return };
    let base = native::base(source.directory, target);
    let rows = match native::installed(&base) {
        Ok(rows) => rows,
        Err(error) => {
            failed.push(LoadFailure::new(None, Some(base), &error));
            return;
        }
    };
    for (name, release) in rows {
        // The gateway brings its own copy. An installed one is a leftover.
        if built_in::reserved(&name) {
            continue;
        }
        let container = base.join(&name);
        let position = selected.binary_search_by(|row| row.name().cmp(&name));
        if disabled(&container) {
            if let Ok(index) = position {
                selected.remove(index);
            }
            continue;
        }
        let root = container.join(&release);
        let installed = root.join("vis-extension.json");
        let loaded = snapshot(source, &root, &container, &name, &release, target);
        match (loaded, position) {
            (Ok(row), Ok(index)) => {
                if let Some(slot) = selected.get_mut(index) {
                    *slot = row;
                }
            }
            (Ok(row), Err(index)) => selected.insert(index, row),
            (Err(error), _) => failed.push(LoadFailure::new(Some(name), Some(installed), &error)),
        }
    }
}

fn snapshot(
    source: &PackageScope<'_>,
    root: &Path,
    container: &Path,
    name: &str,
    release: &str,
    target: Target,
) -> io::Result<Snapshot> {
    let PackageScope {
        home,
        user,
        session_root,
        layer,
        directory,
    } = *source;
    let (id, path) = crate::host::runtime::scratch::create("vis-ext-")?;
    let scratch = Scratch(path);
    let frozen = scratch.0.join("snapshot");
    real_dir(root)?;
    copy_path(root, &frozen, &mut CopyBudget::new(approval::SNAPSHOT))?;
    let (declaration, implementation, receipt) = native::read(home, root, &frozen, target)?;
    if declaration.get("name").and_then(Value::as_str) != Some(name)
        || declaration.get("version").and_then(Value::as_str) != Some(release)
        || pointer(container, "current")?.as_deref() != Some(release)
        || disabled(container)
    {
        return Err(bad("The selected native package changed during review."));
    }
    let policy = grants::policy(grants::rows(&declaration)?, session_root, None, user, home)?;
    let host_programs = approval::verify_executables(&declaration, &receipt)?;
    let programs = approval::worker_programs(&host_programs);
    let native_entry = Some(native::entry(&frozen, &implementation)?);
    Ok(Snapshot {
        id,
        scratch,
        root: frozen,
        installed: root.join("vis-extension.json"),
        declaration,
        implementation,
        native_entry,
        native_args: Vec::new(),
        prepared: Object::new(),
        policy,
        session_root: session_root.map(Path::to_owned),
        project: layer == "project",
        source_dir: None,
        loose_review: None,
        state_directory: Some(state_directory::Directory::for_package(
            home,
            native::KIND,
            layer,
            directory,
            name,
        )?),
        vis_home: Some(home.to_owned()),
        programs,
        host_programs,
    })
}

#[cfg(all(test, unix))]
mod tests;
