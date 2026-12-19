//! Language extensions built into the gateway. Each runs as this program in its own jailed worker.
use super::*;
use crate::host::extensions::package::native;

/// The argument that starts a built-in worker instead of the gateway.
pub const WORKER_FLAG: &str = "--extension-worker";

/// The program name of the gateway in the worker's grants.
const ENTRY: &str = "vis";

type Declaration = fn() -> Value;

/// Each built-in package, by name.
const PACKAGES: [(&str, Declaration); 2] = [
    ("vis-lang-javascript", vis_lang_javascript::declaration),
    ("vis-lang-python", vis_lang_python::declaration),
];

/// The kind of a built-in package in `vis-agent extension list`.
pub const KIND: &str = "built-in";

/// The name and version of each built-in package.
pub(crate) fn versions() -> impl Iterator<Item = (String, String)> {
    PACKAGES.iter().map(|(name, declaration)| {
        let version = declaration()["version"]
            .as_str()
            .unwrap_or_default()
            .to_owned();
        ((*name).to_owned(), version)
    })
}

/// True when `name` is built in. An installed copy of it does not load.
pub(crate) fn reserved(name: &str) -> bool {
    PACKAGES.iter().any(|(id, _)| *id == name)
}

/// Serve the worker of the built-in package `name` on standard input and output.
pub fn serve(name: &str) -> io::Result<()> {
    let extension = match name {
        "vis-lang-javascript" => vis_lang_javascript::extension(),
        "vis-lang-python" => vis_lang_python::extension(),
        _ => return Err(bad("Name a built-in extension.")),
    };
    vis_extension::serve(extension).map_err(|error| io::Error::other(error.to_string()))
}

/// Add the built-in packages to the global scope. A `.disabled` marker in
/// the native store turns one off, as for an installed package.
pub(super) fn select(source: &PackageScope<'_>, review: &mut Review) {
    let base =
        vis_guest::native::Target::host().map(|target| native::base(source.directory, target));
    for (name, declaration) in PACKAGES {
        let position = review
            .snapshots
            .binary_search_by(|row| row.name().cmp(name));
        if base
            .as_deref()
            .is_some_and(|base| disabled(&base.join(name)))
        {
            if let Ok(index) = position {
                review.snapshots.remove(index);
            }
            continue;
        }
        match (snapshot(source, name, declaration()), position) {
            (Ok(row), Ok(index)) => review.snapshots[index] = row,
            (Ok(row), Err(index)) => review.snapshots.insert(index, row),
            (Err(error), _) => {
                review
                    .failed
                    .push(LoadFailure::new(Some(name.to_owned()), None, &error))
            }
        }
    }
}

fn snapshot(source: &PackageScope<'_>, name: &str, mut declaration: Value) -> io::Result<Snapshot> {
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
    fs::create_dir(&frozen)?;
    declaration["implementations"] = json!({
        "native": {"entry": ENTRY, "protocol": {"min": PROTOCOL_VERSION, "max": PROTOCOL_VERSION}}
    });
    let installed = frozen.join("vis-extension.json");
    fs::write(
        &installed,
        serde_json::to_vec(&declaration).map_err(io::Error::other)?,
    )?;
    let policy = grants::policy(grants::rows(&declaration)?, session_root, None, user, home)?;
    let program = env::current_exe()?.canonical()?;
    Ok(Snapshot {
        id,
        scratch,
        root: frozen,
        installed,
        declaration,
        implementation: ENTRY.into(),
        native_entry: Some(program.clone()),
        native_args: vec![WORKER_FLAG.into(), name.into()],
        prepared: Object::new(),
        policy,
        session_root: session_root.map(Path::to_owned),
        project: false,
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
        // The jail lets the worker run this program and nothing else.
        programs: BTreeMap::from([(ENTRY.to_owned(), program)]),
        host_programs: BTreeMap::new(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_built_in_has_a_valid_declaration_under_its_name() {
        for (name, declaration) in PACKAGES {
            let mut declaration = declaration();
            assert_eq!(declaration["name"], name);
            assert!(declaration.get("implementations").is_none(), "{name}");
            declaration["implementations"] = json!({
                "native": {"entry": ENTRY, "protocol": {"min": PROTOCOL_VERSION, "max": PROTOCOL_VERSION}}
            });
            assert!(loose::rules::accepts(&declaration), "{name}");
            grants::rows(&declaration).unwrap();
            assert!(reserved(name));
        }
        assert!(!reserved("vis-lang-rust"));
    }
}
