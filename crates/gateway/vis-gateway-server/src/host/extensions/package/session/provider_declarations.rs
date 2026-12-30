//! Cold provider admission only reads declarations. It cannot bind an interpreter or worker.

use super::*;
use crate::host::extensions::package::native;
use vis_contract::package::Target;

pub(super) fn declares(declaration: &Declaration, provider: &str) -> bool {
    providers::declared(declaration).any(|(row, _)| row.id.trim() == provider)
}

enum Packages {
    Native,
    Runtime,
}

/// Check a superset of providers that a full load could admit. Do not review,
/// copy or prepare packages; any uncertain manifest makes the check fail closed.
fn installed_declares(packages: Packages, base: &Path, provider: &str) -> io::Result<bool> {
    match fs::symlink_metadata(base) {
        Err(error) if error.kind() == ErrorKind::NotFound => return Ok(false),
        other => other?,
    };
    real_dir(base)?;
    for child in base.read_dir()? {
        let child = child?;
        let name = child.file_name();
        let Some(name) = name.to_str().filter(|name| name_ok(name)) else {
            continue;
        };
        if matches!(packages, Packages::Native) && built_in::reserved(name) {
            continue;
        }
        let container = child.path();
        if !child.file_type()?.is_dir() || disabled(&container) {
            continue;
        }
        let Some(release) = pointer(&container, "current")? else {
            continue;
        };
        let root = container.join(release);
        real_dir(&root)?;
        let declaration =
            Declaration::read(document(&root.join("vis-extension.json"), 128 * 1024)?)?;
        if declaration.name != name {
            return Err(bad("Invalid installed declaration name."));
        }
        if declares(&declaration, provider) {
            return Ok(true);
        }
    }
    Ok(false)
}

fn packages_declare(
    home: &Path,
    user: &Path,
    root: Option<&Path>,
    realm: ConfigSources,
    runtime: &Package,
    provider: &str,
) -> io::Result<bool> {
    let target = Target::host();
    for (layer, directory) in layers(home, user, root).filter(|(layer, _)| reads(realm, *layer)) {
        if can_extend(runtime)
            && installed_declares(
                Packages::Runtime,
                &directory.join(".runtimes").join(&runtime.descriptor().id),
                provider,
            )?
        {
            return Ok(true);
        }
        let base = target.map(|target| native::base(&directory, target));
        if layer == ExtensionLayer::Global
            && built_in::declares_provider(base.as_deref(), provider)?
        {
            return Ok(true);
        }
        if let Some(base) = base
            && installed_declares(Packages::Native, &base, provider)?
        {
            return Ok(true);
        }
    }
    Ok(false)
}

impl Extensions {
    /// A shared turn cannot load a cold catalog. Trust static manifests and
    /// exact cached loose declarations only; an incomplete scan is an error.
    pub(in crate::host) async fn cold_declares_provider(
        state: PathBuf,
        root: Option<PathBuf>,
        realm: ConfigSources,
        runtime: Arc<Package>,
        provider: &str,
    ) -> io::Result<bool> {
        let package = Arc::clone(&runtime);
        let id = provider.to_owned();
        let (home, user, root, collision) = crate::host::spawn_blocking(move || {
            let (home, user) = crate::host::runtime::host_roots(&state)?;
            let root = root.as_deref().map(Path::canonical).transpose()?;
            let collision = packages_declare(&home, &user, root.as_deref(), realm, &package, &id)?;
            Ok::<_, io::Error>((home, user, root, collision))
        })
        .await
        .map_err(io::Error::other)??;
        if collision || !can_extend(&runtime) {
            return Ok(collision);
        }
        loose::cached_declares_provider(home, user, root, realm, runtime, provider.to_owned()).await
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    #[test]
    fn cold_catalog_accepts_built_in_declarations_without_workers() {
        assert!(!built_in::declares_provider(None, "absent-fixture-provider").unwrap());
    }

    #[test]
    fn cold_catalog_checks_the_selected_provider_without_admitting_a_package() {
        let root = env::temp_dir().join(crate::server::NativeRandom.uuid().unwrap());
        fs::create_dir(&root).unwrap();
        let scratch = Scratch(root.canonical().unwrap());
        let base = &scratch.0;
        let container = base.join("fixture");
        let release = container.join("1.0.0");
        fs::create_dir_all(&release).unwrap();
        std::os::unix::fs::symlink("1.0.0", container.join("current")).unwrap();
        let manifest = release.join("vis-extension.json");
        fs::write(
            &manifest,
            vis_codec::json::to_vec(&manifest::filled(serde_json::json!({
                "providers": [{"id": " other ", "label": "Other"}]
            })))
            .unwrap(),
        )
        .unwrap();

        assert!(!installed_declares(Packages::Native, base, "native").unwrap());
        assert!(installed_declares(Packages::Native, base, "other").unwrap());
        fs::remove_file(manifest).unwrap();
        assert!(installed_declares(Packages::Native, base, "native").is_err());
        // Native discovery ignores an obsolete installed copy of a built-in.
        let (reserved, _) = built_in::versions().next().unwrap();
        fs::rename(container, base.join(reserved)).unwrap();
        assert!(installed_declares(Packages::Runtime, base, "native").is_err());
        assert!(!installed_declares(Packages::Native, base, "native").unwrap());
    }
}
