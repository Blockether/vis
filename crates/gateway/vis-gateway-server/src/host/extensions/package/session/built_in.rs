//! Language tools shipped in Vis. Each session runs them on its own thread,
//! behind a [`Door`]. Compilers, REPLs and JVMs are shells of the session.
use super::*;
use crate::host::extensions::package::native;
use serde::{Deserialize, Serialize};
use std::ffi::OsString;
use vis_contract::{
    env::Var,
    extension::{ManifestImplementations, NativeImplementation, ProtocolRange},
    foreign,
};
use vis_tools::jail::files::{self, Authority, FileDoor, Identity};

/// The entry the declaration names. A built-in never launches it.
const ENTRY: &str = "vis";

type Declaration = fn() -> Value;

/// Build the worker of a built-in package, on its own thread.
/// Only this module can mint a local worker from the static table.
#[derive(Clone, Copy)]
pub(super) struct Make {
    name: &'static str,
    create: Factory,
}

impl Make {
    pub(super) fn matches(self, name: &str) -> bool {
        self.name == name
    }
}

type Factory = fn() -> vis_extension::Extension;

/// Each built-in package, by name.
const PACKAGES: [(&str, Declaration, Factory); 4] = [
    (
        "vis-lang-clojure",
        vis_lang_clojure::declaration,
        vis_lang_clojure::extension,
    ),
    (
        "vis-lang-rust",
        vis_lang_rust::declaration,
        vis_lang_rust::extension,
    ),
    (
        "vis-lang-javascript",
        vis_lang_javascript::declaration,
        vis_lang_javascript::extension,
    ),
    (
        "vis-lang-python",
        vis_lang_python::declaration,
        vis_lang_python::extension,
    ),
];

/// The kind of a built-in package in `vis-agent extension list`.
pub const KIND: &str = "built-in";

#[derive(Default, Deserialize)]
#[serde(default)]
struct Versioned {
    #[serde(deserialize_with = "foreign::filled")]
    version: Option<String>,
}

/// The declaration file of a built-in package. The declaration in the repository names no program.
#[derive(Serialize)]
struct Built {
    #[serde(flatten)]
    declaration: Value,
    implementations: ManifestImplementations,
}

/// How a built-in package runs: the gateway itself is its program.
fn built(declaration: Value) -> io::Result<Value> {
    let own = ProtocolRange {
        min: PROTOCOL_VERSION.into(),
        max: PROTOCOL_VERSION.into(),
    };
    let native = NativeImplementation {
        entry: ENTRY.into(),
        protocol: own,
    };
    serde_json::to_value(Built {
        declaration,
        implementations: ManifestImplementations {
            native: Some(native),
            others: BTreeMap::new(),
        },
    })
    .map_err(io::Error::other)
}

/// The name and version of each built-in package.
pub(crate) fn versions() -> impl Iterator<Item = (String, String)> {
    PACKAGES.iter().map(|(name, declaration, _)| {
        let declaration: Versioned = foreign::view(declaration());
        ((*name).to_owned(), declaration.version.unwrap_or_default())
    })
}

/// True when `name` is built in. An installed copy of it does not load.
pub(crate) fn reserved(name: &str) -> bool {
    PACKAGES.iter().any(|(id, ..)| *id == name)
}

/// The files and environment of one built-in worker: what its jail would allow.
#[derive(Clone)]
pub(super) struct Door {
    policy: Arc<Policy>,
    run: PathBuf,
    home: PathBuf,
    env: Arc<BTreeMap<String, OsString>>,
}

/// The policy as it stands. A built-in holds no file lock and has no extra gate.
struct Fixed<'a>(&'a Arc<Policy>);

impl Authority for Fixed<'_> {
    fn policy(&self) -> Arc<Policy> {
        Arc::clone(self.0)
    }
    fn held(&self, _: &Path, _: Option<Identity>) -> bool {
        false
    }
    fn gate(&self, _: vis_policy::Access, _: &Path) -> Result<(), String> {
        Ok(())
    }
}

fn refused(error: files::Error) -> io::Error {
    match error {
        files::Error::Io(error) => error,
        files::Error::Permission { .. } | files::Error::Changed(_) => {
            io::Error::new(ErrorKind::PermissionDenied, error.to_string())
        }
    }
}

impl Door {
    /// `policy` is the worker's jail policy; `jailed` is false when the jail is off.
    pub(super) fn new(
        mut policy: Policy,
        jailed: bool,
        run: &Path,
        user: &Path,
        state: Option<&Path>,
    ) -> io::Result<Self> {
        let run = run.canonical()?;
        policy.enabled = jailed;
        policy.read_write.extend(state.map(Path::to_owned));
        // The session's own processes read these too; tools are found there.
        policy.read_only.extend(
            vis_tools::jail::system_read()
                .iter()
                .filter_map(|path| Path::new(path).canonical().ok()),
        );
        let path = |path: &Path| path.as_os_str().to_owned();
        let home = if jailed { &run } else { user };
        let env = BTreeMap::from([
            (Var::Home.into(), path(home)),
            (Var::TmpDir.into(), path(&run)),
            (Var::VisHome.into(), path(state.unwrap_or(&run))),
            (Var::UserHome.into(), path(user)),
            (Var::HostBuild.into(), crate::host_build().into()),
        ]);
        Ok(Self {
            policy: Arc::new(policy),
            run,
            home: user.to_owned(),
            env: Arc::new(env),
        })
    }

    fn files(&self) -> FileDoor<'_> {
        FileDoor {
            scope: vis_policy::Scope {
                root: &self.run,
                scratch: Some(&self.run),
            },
            home: &self.home,
        }
    }
}

fn access(access: vis_lang::fs::Access) -> vis_policy::Access {
    match access {
        vis_lang::fs::Access::Read => vis_policy::Access::Read,
        vis_lang::fs::Access::Write => vis_policy::Access::Write,
    }
}

impl vis_lang::fs::Door for Door {
    fn resolve(&self, path: &Path, want: vis_lang::fs::Access) -> io::Result<PathBuf> {
        self.files()
            .resolve(&Fixed(&self.policy), path, access(want))
            .map(|resolved| resolved.target)
            .map_err(refused)
    }

    #[cfg(unix)]
    fn read(&self, path: &Path) -> io::Result<Vec<u8>> {
        let authority = Fixed(&self.policy);
        let mut file = self
            .files()
            .open(&authority, path, vis_policy::Access::Read)
            .map_err(refused)?;
        file.read_at_most(u64::MAX).map_err(refused)
    }

    fn var(&self, var: Var) -> Option<OsString> {
        // `PATH` can wait for the login shell. The thread of the worker waits, not the start.
        if var == Var::Path {
            return var.os();
        }
        self.env.get(var.name()).cloned()
    }
}

/// Start `make` on its own thread behind `door`.
pub(super) fn local(name: &str, make: Make, door: Door) -> vis_tools::worker::host::LocalStart {
    let name = format!("vis-{name}");
    Arc::new(move || {
        let door = door.clone();
        let local = vis_extension::serve_local(&name, move || {
            vis_lang::fs::enter(std::rc::Rc::new(door));
            (make.create)()
        })?;
        Ok(vis_tools::worker::host::ControlPipes::new(
            local.input,
            local.output,
        ))
    })
}

/// Inspect built-in manifests without creating a worker or a scratch directory.
pub(super) fn declares_provider(base: Option<&Path>, provider: &str) -> io::Result<bool> {
    for (name, declaration, _) in PACKAGES {
        if !base.is_some_and(|base| disabled(&base.join(name))) {
            let declaration = super::Declaration::read(built(declaration())?)?;
            if provider_declarations::declares(&declaration, provider) {
                return Ok(true);
            }
        }
    }
    Ok(false)
}

/// Never scan installed trees, bind interpreters or run discovery for an identity store.
pub(super) fn only(
    home: &Path,
    user: &Path,
    root: Option<&Path>,
    realm: ConfigSources,
) -> io::Result<Review> {
    let mut review = Review::default();
    let root = root.map(Path::canonical).transpose()?;
    for (layer, directory) in layers(home, user, root.as_deref()) {
        if layer == ExtensionLayer::Global && reads(realm, layer) {
            select(
                &PackageScope {
                    home,
                    user,
                    session_root: root.as_deref(),
                    layer,
                    directory: &directory,
                },
                &mut review,
            );
        }
    }
    Ok(review)
}

/// Add the built-in packages to the global scope. A `.disabled` marker in
/// the native store turns one off, as for an installed package.
pub(super) fn select(source: &PackageScope<'_>, review: &mut Review) {
    let base =
        vis_contract::package::Target::host().map(|target| native::base(source.directory, target));
    for (name, declaration, make) in PACKAGES {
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
        match (snapshot(source, name, declaration(), make), position) {
            (Ok(row), Ok(index)) => {
                if let Some(old) = review.snapshots.get_mut(index) {
                    *old = row;
                }
            }
            (Ok(row), Err(index)) => review.snapshots.insert(index, row),
            (Err(error), _) => {
                review
                    .failed
                    .push(LoadFailure::new(Some(name.to_owned()), None, &error))
            }
        }
    }
}

fn snapshot(
    source: &PackageScope<'_>,
    name: &'static str,
    declaration: Value,
    make: Factory,
) -> io::Result<Snapshot> {
    let PackageScope {
        home,
        user,
        session_root,
        layer,
        directory,
    } = *source;
    let (id, path) = crate::host::runtime::scratch::create_jailed("vis-ext-")?;
    let scratch = Scratch(path);
    let declaration = built(declaration)?;
    let frozen = scratch.0.join("snapshot");
    fs::create_dir(&frozen)?;
    let installed = frozen.join("vis-extension.json");
    fs::write(
        &installed,
        vis_codec::json::to_vec(&declaration).map_err(io::Error::other)?,
    )?;
    let declaration = manifest::Declaration::read(declaration)?;
    let policy = grants::policy_with(
        grants::rows(&declaration)?,
        session_root,
        None,
        user,
        home,
        grants::Covering::Skip,
    )?;
    Ok(Snapshot {
        id,
        scratch,
        root: frozen,
        installed,
        declaration,
        implementation: ENTRY.into(),
        native_entry: None,
        built_in: Some(Make { name, create: make }),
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
        programs: BTreeMap::new(),
        host_programs: BTreeMap::new(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_built_in_has_a_valid_declaration_under_its_name() {
        for (name, declaration, _) in PACKAGES {
            let declaration = declaration();
            assert_eq!(declaration["name"], name);
            assert!(declaration.get("implementations").is_none(), "{name}");
            let declaration = built(declaration).unwrap();
            assert_eq!(
                services::contracts::broken_part(&declaration),
                None,
                "{name}"
            );
            grants::rows(&manifest::declared(declaration)).unwrap();
            assert!(reserved(name));
        }
        assert!(!reserved("vis-lang-other"));
    }

    /// The gateway refuses each package that shares a setting ID with another one.
    #[test]
    fn the_built_ins_share_no_setting() {
        let mut owners = std::collections::BTreeMap::new();
        for (name, declaration, _) in PACKAGES {
            for setting in declaration()["settings"].as_array().into_iter().flatten() {
                let id = setting["id"].as_str().unwrap().to_owned();
                if let Some(other) = owners.insert(id.clone(), name) {
                    panic!("{name} and {other} both declare the setting {id}");
                }
            }
        }
    }

    fn place(name: &str) -> PathBuf {
        let dir = env::temp_dir().join(format!("vis-built-in-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(dir.join("run")).unwrap();
        fs::create_dir_all(dir.join("project")).unwrap();
        dir.canonicalize().unwrap()
    }

    fn session(root: &Path, jailed: bool) -> Door {
        let policy = Policy {
            enabled: true,
            read_write: vec![root.join("project")],
            ..Policy::default()
        };
        Door::new(policy, jailed, &root.join("run"), root, None).unwrap()
    }

    #[test]
    fn built_in_tools_can_prepend_their_binary_to_the_host_path() {
        let root = place("path");
        let door = session(&root, true);
        assert_eq!(vis_lang::fs::Door::var(&door, Var::Path), Var::Path.os());
        fs::remove_dir_all(root).unwrap();
    }

    /// The dev instance keeps its gateway home below `~/.local`, a folder that one
    /// package asks for. No session had the tools of that package, and nothing said why.
    #[test]
    fn each_built_in_loads_with_the_gateway_home_in_a_folder_it_asks_for() {
        let root = place("nested-home");
        let user = root.join("user");
        let home = user.join(".local/share/dev/.vis");
        let directory = home.join("extensions");
        fs::create_dir_all(&directory).unwrap();
        let project = root.join("project");
        let scope = PackageScope {
            home: &home,
            user: &user,
            session_root: Some(&project),
            layer: ExtensionLayer::Global,
            directory: &directory,
        };
        for (name, declaration, make) in PACKAGES {
            let row = snapshot(&scope, name, declaration(), make);
            let policy = row.map(|row| row.policy).map_err(|error| error.to_string());
            let policy = policy.unwrap_or_else(|error| panic!("{name}: {error}"));
            assert!(policy.read_write.contains(&project), "{name}");
            let state = policy.read_write.iter().find(|path| home.starts_with(path));
            assert_eq!(state, None, "{name} reaches the gateway home");
        }
        fs::remove_dir_all(root).unwrap();
    }

    #[cfg(feature = "identity-bootstrap")]
    #[tokio::test]
    async fn identity_extensions_require_a_pinned_factory_and_project_only_door() {
        let root = place("identity-door");
        let home = root.join("state");
        let user = root.join("user");
        let project = root.join("project");
        fs::create_dir_all(&home).unwrap();
        fs::create_dir_all(&user).unwrap();
        fs::write(home.join("config.yml"), "jail:\n  enabled: false\n").unwrap();
        let realm = ConfigSources {
            global: true,
            project: false,
        };
        let mut rows = only(&home, &user, Some(&project), realm).unwrap().snapshots;
        let mut row = rows.pop().unwrap();
        let factory = row.built_in.take();
        assert!(confine(&mut row, &user, realm).await.is_err());
        row.built_in = rows.pop().unwrap().built_in;
        assert!(confine(&mut row, &user, realm).await.is_err());
        row.built_in = factory;
        row.source_dir = Some(project.clone());
        assert!(confine(&mut row, &user, realm).await.is_err());
        row.source_dir = None;
        confine(&mut row, &user, realm).await.unwrap();
        assert!(row.vis_home.is_none() && row.state_directory.is_none());
        assert!(row.policy.enabled && row.policy.read_only.is_empty());
        assert_eq!(row.policy.read_write, [project]);
        fs::remove_dir_all(root).unwrap();
    }

    /// What one session's worker thread can do with its own and the other's files.
    fn reach(door: Door, own: PathBuf, other: PathBuf) -> [bool; 7] {
        std::thread::spawn(move || {
            vis_lang::fs::enter(std::rc::Rc::new(door));
            let (mine, theirs) = (own.join("project"), other.join("project"));
            [
                vis_lang::fs::read_to_string(mine.join("a.py")).is_ok(),
                vis_lang::fs::write(mine.join("b.py"), "x").is_ok(),
                vis_lang::fs::write(own.join("run/scratch"), "x").is_ok(),
                vis_lang::fs::read_to_string(theirs.join("a.py")).is_ok(),
                vis_lang::fs::write(theirs.join("b.py"), "x").is_ok()
                    || vis_lang::fs::remove_file(theirs.join("a.py")).is_ok(),
                vis_lang::fs::read(mine.join("link.py")).is_ok()
                    || vis_lang::fs::read(other.join("run/scratch")).is_ok(),
                vis_lang::fs::is_file(theirs.join("a.py")),
            ]
        })
        .join()
        .unwrap()
    }

    #[test]
    fn a_session_worker_cannot_reach_another_sessions_files() {
        let (a, b) = (place("a"), place("b"));
        for root in [&a, &b] {
            fs::write(root.join("project/a.py"), "secret").unwrap();
            fs::write(root.join("run/scratch"), "secret").unwrap();
        }
        super::super::super::symlink(b.join("project/a.py"), a.join("project/link.py")).unwrap();
        super::super::super::symlink(a.join("project/a.py"), b.join("project/link.py")).unwrap();
        let own_only = [true, true, true, false, false, false, false];
        assert_eq!(reach(session(&a, true), a.clone(), b.clone()), own_only);
        assert_eq!(reach(session(&b, true), b.clone(), a.clone()), own_only);
        for root in [&a, &b] {
            assert_eq!(
                fs::read_to_string(root.join("project/a.py")).unwrap(),
                "secret"
            );
        }
        assert!(
            !b.join("project/b.py").exists()
                || fs::read_to_string(b.join("project/b.py")).unwrap() == "x"
        );
        // The jail off lets the worker run as the user, as an unjailed process would.
        assert!(reach(session(&a, false), a.clone(), b.clone())[3]);
        for root in [a, b] {
            let _ = fs::remove_dir_all(root);
        }
    }

    /// `Var::Path.os()`, `Var::os` and every other path to `vis_contract::env` read the process.
    /// `Var::of` and a bare name do not.
    fn reads_the_process(line: &str) -> bool {
        const READS: [&str; 7] = ["os", "text", "path", "number", "is_on", "is_set", "now"];
        let word = |text: &str| {
            let end = text.find(|c: char| !c.is_ascii_alphanumeric() && c != '_');
            text[..end.unwrap_or(text.len())].to_owned()
        };
        line.contains("vis_contract::env")
            || line.split("Var::").skip(1).any(|rest| {
                let name = word(rest);
                let method = rest[name.len()..].strip_prefix('.').map(word);
                READS.contains(&name.as_str())
                    || method.is_some_and(|method| READS.contains(&method.as_str()))
            })
    }

    /// Every file and environment access of a built-in goes through its door.
    #[test]
    fn built_in_code_reaches_files_only_through_its_door() {
        for line in [
            "use vis_contract::env::Var;",
            "Var::Path.os()",
            "names.map(Var::text)",
        ] {
            assert!(reads_the_process(line), "{line}");
        }
        for line in ["env::os(Var::Path)", "Var::of(name)", "Some(Var::TmpDir)"] {
            assert!(!reads_the_process(line), "{line}");
        }
        let mut root = env::current_dir().unwrap();
        while !root.join("Cargo.toml").is_file() || !root.join("crates").is_dir() {
            assert!(root.pop(), "no workspace above the test");
        }
        // A `Metadata` or `FileType` query is not a disk access.
        let direct = |line: &str| {
            [
                "std::fs::",
                " fs::",
                "(fs::",
                "File::open",
                "File::create",
                "env::var",
            ]
            .iter()
            .any(|call| line.contains(call))
                || [
                    ".is_file()",
                    ".is_dir()",
                    ".exists()",
                    ".canonicalize()",
                    ".metadata()",
                    ".symlink_metadata()",
                ]
                .iter()
                .any(|query| {
                    line.match_indices(query).any(|(at, _)| {
                        !(line[..at].ends_with("meta") || line[..at].ends_with("kind"))
                    })
                })
        };
        let mut found = Vec::new();
        for dir in [
            "crates/lang/vis-lang-clojure/src",
            "crates/lang/vis-lang-python/src",
            "crates/lang/vis-lang-rust/src",
            "crates/lang/vis-lang-javascript/src",
            "crates/sdk/vis-lang/src",
        ] {
            let mut pending = vec![root.join(dir)];
            while let Some(dir) = pending.pop() {
                for entry in fs::read_dir(&dir).unwrap().flatten() {
                    let path = entry.path();
                    let name = path.file_name().unwrap().to_string_lossy().into_owned();
                    if path.is_dir() {
                        // The Rust driver is a process of its own in the session's jail.
                        if !path.ends_with("vis-lang-rust/src/live") {
                            pending.push(path);
                        }
                        continue;
                    }
                    if !name.ends_with(".rs")
                        || name == "tests.rs"
                        || path.ends_with("vis-lang/src/fs.rs")
                        || path.ends_with("vis-lang/src/env.rs")
                    {
                        continue;
                    }
                    let text = fs::read_to_string(&path).unwrap();
                    let code = text.split("#[cfg(test)]").next().unwrap_or_default();
                    for (number, line) in code.lines().enumerate() {
                        let line = line.trim_start();
                        let used = line
                            .replace("vis_lang::fs::", "")
                            .replace("std::fs::Permissions::", "")
                            .replace("crate::fs::", "");
                        if !line.starts_with("//")
                            && (reads_the_process(line)
                                || !line.starts_with("use ") && direct(&used))
                        {
                            found.push(format!("{}:{}: {line}", path.display(), number + 1));
                        }
                    }
                }
            }
        }
        assert!(
            found.is_empty(),
            "use vis_lang::fs and vis_lang::env:\n{}",
            found.join("\n")
        );
    }

    #[test]
    fn a_worker_thread_reads_the_system_tools_its_shell_runs() {
        let a = place("tools");
        let found = std::thread::spawn({
            let door = session(&a, true);
            move || {
                vis_lang::fs::enter(std::rc::Rc::new(door));
                vis_lang::fs::is_file("/bin/sh")
            }
        })
        .join()
        .unwrap();
        assert!(found);
        let _ = fs::remove_dir_all(a);
    }
}
