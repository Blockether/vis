use super::*;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use vis_codec::lock::Lock;

const ID: &str = "test";

struct Fixture {
    base: Scratch,
    user: PathBuf,
    catalog: PathBuf,
    directory: PathBuf,
    source: PathBuf,
    entries: Vec<String>,
}

fn fixture() -> Fixture {
    let id = crate::server::NativeRandom.uuid().unwrap();
    let base = Scratch(create_dir(&env::temp_dir().canonical().unwrap().join(id)).unwrap());
    let user = create_dir(&base.0.join("user")).unwrap();
    let directory = create_dir(&base.0.join("state/extensions")).unwrap();
    let catalog = base.0.join("state/extension-approvals");
    let source = create_dir(&base.0.join("source")).unwrap();
    declare(&source, json!({}));
    fs::write(source.join("extension.py"), "print('hello')\n").unwrap();
    Fixture {
        base,
        user,
        catalog,
        directory,
        source,
        entries: vec!["extension.py".into(), "current/extension.py".into()],
    }
}

fn declare(root: &Path, extra: Value) {
    let mut declaration = json!({"name":"hello","version":"1.0.0",
        "implementations":{"test":"extension.py#main"}});
    for (key, value) in extra.as_object().unwrap() {
        declaration[key] = value.clone();
    }
    write(&root.join("vis-extension.json"), &declaration).unwrap();
}

impl Fixture {
    fn scope(&self, dry: bool) -> Scope<'_> {
        Scope {
            id: ID,
            entries: &self.entries,
            catalog: &self.catalog,
            directory: &self.directory,
            root: None,
            user: &self.user,
            dry,
        }
    }

    /// An old local install: `hello/current -> 1.0.0 -> <source>`.
    fn link_source(&self) {
        let container = create_dir(&self.directory.join("hello")).unwrap();
        symlink(&self.source, container.join("1.0.0")).unwrap();
        symlink("1.0.0", container.join("current")).unwrap();
    }

    /// An old Git install: a copied version directory with its receipt.
    fn copy_version(&self, revision: &str) -> PathBuf {
        let snapshot = create_dir(&self.directory.join("hello/1.0.0")).unwrap();
        for file in ["vis-extension.json", "extension.py"] {
            fs::copy(self.source.join(file), snapshot.join(file)).unwrap();
        }
        write(
            &snapshot.join("receipt.json"),
            &json!({"name":"hello","version":"1.0.0","repository_url":"https://github.com/owner/tool",
                "subdirectory":"","revision":revision}),
        )
        .unwrap();
        symlink("1.0.0", self.directory.join("hello/current")).unwrap();
        snapshot
    }

    fn record(&self, record: Value) {
        write(
            &self.directory.join(".sync.json"),
            &json!({"hello": record}),
        )
        .unwrap();
    }

    fn specs(&self) -> BTreeMap<String, Option<Declared>> {
        declared(&json!({"source": self.source}))
    }
}

fn declared(raw: &Value) -> BTreeMap<String, Option<Declared>> {
    BTreeMap::from([("hello".into(), Declared::read(raw))])
}

#[derive(Default)]
struct Fake {
    calls: AtomicUsize,
    managed: AtomicBool,
    /// Point the old version link at this directory after the checks and before the switch.
    tamper: Lock<Option<PathBuf>>,
}

impl Installer for Fake {
    fn checkout(&self, _: &center::Repository, _: &str) -> io::Result<(Scratch, PathBuf)> {
        Err(bad("No network in tests."))
    }

    fn install(
        &self,
        store: &Path,
        project: &Path,
        git: Option<(&center::Repository, &str)>,
        managed: bool,
        cutover: Cutover<'_>,
    ) -> io::Result<()> {
        assert!(git.is_none());
        self.calls.fetch_add(1, Ordering::SeqCst);
        self.managed.store(managed, Ordering::SeqCst);
        // The steps of `install_with` that use the cutover, in the same order.
        let container = create_dir(&store.join("hello")).unwrap();
        check_conflict(
            Some(&cutover),
            &container,
            "1.0.0",
            pointer(&container, "current")?.as_deref(),
            pointer(&container, ".sync-current")?.as_deref(),
        )?;
        check_stage(Some(&cutover), project)?;
        create_dir(&container.join("1.0.0"))?;
        symlink("1.0.0", container.join("current"))?;
        if let Some(target) = self.tamper.lock().as_ref() {
            let old = store.ancestors().nth(2).unwrap().join("hello/1.0.0");
            fs::remove_file(&old).unwrap();
            symlink(target, &old).unwrap();
        }
        commit(Some(&cutover), ID)
    }
}

fn row(rows: Vec<Row>) -> (&'static str, Option<String>, Option<String>) {
    let [row] = <[Row; 1]>::try_from(rows).ok().unwrap();
    assert_eq!(row.name, "hello");
    (row.status.name(), row.version, row.error)
}

#[test]
fn a_status_keeps_its_text_and_its_count() {
    for (status, text, is_package) in [
        (Status::Current, "current", true),
        (Status::Installed, "installed", true),
        (Status::Failed, "failed", true),
        (Status::Migrated, "migrated", true),
        (Status::Legacy, "legacy", false),
        (Status::Pruned, "pruned", false),
        (Status::RetiredLegacy, "retired-legacy", false),
        (Status::WouldInstall, "would-install", true),
        (Status::WouldUpdate, "would-update", true),
        (Status::WouldMigrate, "would-migrate", true),
        (Status::WouldPrune, "would-prune", false),
        (Status::WouldReplaceLegacy, "would-replace-legacy", true),
        (Status::WouldRetireLegacy, "would-retire-legacy", false),
    ] {
        assert_eq!((status.name(), status.is_package()), (text, is_package));
    }
}

#[test]
fn an_old_source_link_is_migrated_once_and_its_files_stay() {
    let f = fixture();
    f.link_source();
    let source = f.source.display().to_string();
    f.record(json!({"spec":{"source":source},"target":source,
        "result":{"mode":"source","version":"1.0.0"}}));
    let fake = Fake::default();
    let rows = f.scope(true).migrate_all(&f.specs(), &fake);
    assert_eq!(row(rows), ("would-migrate", Some("1.0.0".into()), None));
    assert_eq!(fake.calls.load(Ordering::SeqCst), 0);
    assert!(migration(&f.catalog, &f.directory, "hello").is_none());

    let rows = f.scope(false).migrate_all(&f.specs(), &fake);
    assert_eq!(row(rows), ("migrated", Some("1.0.0".into()), None));
    assert!(fake.managed.load(Ordering::SeqCst));
    let key = vis_codec::wire::ordered_json_str(&json!([f.directory, "hello"]));
    let marker = f
        .catalog
        .join(format!("{}.migration", sha256_hex(key.as_bytes())));
    assert_eq!(
        document::<Value>(&marker, 4096).unwrap(),
        json!({"runtime_id":ID,"project_path":null})
    );
    assert!(recorded(&f.catalog, &f.directory, "hello", ID));
    assert!(!recorded(&f.catalog, &f.directory, "hello", "other"));
    // The old link, its record and the source stay for inspection.
    assert_eq!(
        f.directory.join("hello/current").read_link().unwrap(),
        Path::new("1.0.0")
    );
    assert!(f.directory.join(".sync.json").is_file());
    assert!(f.source.join("extension.py").is_file());
    assert_eq!(
        moved_roots(&f.catalog, &f.directory),
        BTreeSet::from([f.source.clone()])
    );

    // The next sync reconciles the declaration in the runtime store only.
    assert!(f.scope(false).pending().is_empty());
    assert!(f.scope(false).migrate_all(&f.specs(), &fake).is_empty());
    assert_eq!(fake.calls.load(Ordering::SeqCst), 1);
    drop(f.base);
}

#[test]
fn a_runtime_without_directory_entries_migrates_nothing() {
    let mut f = fixture();
    f.link_source();
    f.entries.clear();
    assert!(f.scope(false).pending().is_empty());
}

#[test]
fn a_failed_check_keeps_the_old_package() {
    let kept = |f: &Fixture, dry: bool, expected: &str| {
        let fake = Fake::default();
        let (status, version, error) = row(f.scope(dry).migrate_all(&f.specs(), &fake));
        assert_eq!(status, "legacy");
        assert_eq!(version, None);
        assert_eq!(
            error.as_deref(),
            Some(format!("Kept the legacy extension. {expected}").as_str())
        );
        assert_eq!(fake.calls.load(Ordering::SeqCst), 0);
        assert!(migration(&f.catalog, &f.directory, "hello").is_none());
        assert!(f.directory.join("hello/current").read_link().is_ok());
    };

    let f = fixture();
    f.link_source();
    let other = create_dir(&f.base.0.join("other")).unwrap();
    let specs = declared(&json!({"source": other}));
    let fake = Fake::default();
    let (status, _, error) = row(f.scope(false).migrate_all(&specs, &fake));
    assert_eq!(status, "legacy");
    assert_eq!(
        error.as_deref(),
        Some(format!("Kept the legacy extension. {MISMATCH}").as_str())
    );

    fs::write(f.directory.join(".sync.json"), "not json").unwrap();
    kept(&f, false, MISMATCH);

    let source = f.source.display().to_string();
    f.record(json!({"spec":{"source":source},"target":source,
        "result":{"mode":"github","version":"1.0.0"}}));
    kept(
        &f,
        false,
        "The legacy sync record and active link disagree.",
    );
    fs::remove_file(f.directory.join(".sync.json")).unwrap();

    declare(&f.source, json!({"version":"2.0.0"}));
    kept(
        &f,
        true,
        "The legacy name or version does not match the declaration.",
    );

    declare(
        &f.source,
        json!({"permissions":{"executables":{"git":{"reason":"Read history."}}}}),
    );
    kept(
        &f,
        false,
        "Review executables with an explicit package install before switching.",
    );

    fs::write(f.source.join("other.py"), "").unwrap();
    declare(&f.source, json!({"implementations":{"test":"other.py"}}));
    kept(
        &f,
        true,
        "The package implementation does not match the legacy entry.",
    );

    declare(&f.source, json!({}));
    let container = create_dir(&f.directory.join(".runtimes/test/hello")).unwrap();
    symlink("1.0.0", container.join("current")).unwrap();
    kept(&f, true, CONFLICT);
    let fake = Fake::default();
    let (status, _, error) = row(f.scope(false).migrate_all(&f.specs(), &fake));
    assert_eq!(
        (status, error.as_deref()),
        (
            "legacy",
            Some(format!("Kept the legacy extension. {CONFLICT}").as_str())
        )
    );
}

#[test]
fn a_link_that_changes_before_the_switch_writes_no_marker() {
    let f = fixture();
    let snapshot = f.copy_version(&"a".repeat(40));
    let link = link(&f.directory, "hello").unwrap();
    assert_eq!(link.snapshot, snapshot);
    let cutover = Cutover {
        catalog: &f.catalog,
        directory: &f.directory,
        name: "hello",
        link,
        project_path: None,
    };
    let receipt = snapshot.join("receipt.json");
    let mut changed: Receipt = document(&receipt, 16384).unwrap();
    changed.revision = Some("b".repeat(40));
    write(&receipt, &changed).unwrap();
    assert_eq!(
        cutover.commit(ID).unwrap_err().to_string(),
        "The legacy link or receipt changed. Run sync again."
    );
    assert!(migration(&f.catalog, &f.directory, "hello").is_none());

    // The marker is published once.
    mark(&f.catalog, &f.directory, "hello", ID, Some("")).unwrap();
    assert_eq!(
        mark(&f.catalog, &f.directory, "hello", ID, None)
            .unwrap_err()
            .to_string(),
        "A cutover record already exists. Review the extension approval store."
    );
}

#[test]
fn a_link_changed_during_the_install_stops_the_cutover() {
    let f = fixture();
    f.link_source();
    let copy = create_dir(&f.base.0.join("copy")).unwrap();
    for file in ["vis-extension.json", "extension.py"] {
        fs::copy(f.source.join(file), copy.join(file)).unwrap();
    }
    let fake = Fake::default();
    fake.tamper.replace(Some(copy));
    let (status, _, error) = row(f.scope(false).migrate_all(&BTreeMap::new(), &fake));
    assert_eq!(
        (status, error.as_deref()),
        (
            "legacy",
            Some("Kept the legacy extension. The legacy link or receipt changed. Run sync again.")
        )
    );
    assert!(migration(&f.catalog, &f.directory, "hello").is_none());
}

#[test]
fn a_copied_version_needs_an_exact_git_commit() {
    let f = fixture();
    f.copy_version("main");
    let specs = declared(&json!({"source":"owner/tool"}));
    let (status, _, error) = row(f.scope(true).migrate_all(&specs, &Fake::default()));
    assert_eq!(status, "legacy");
    assert_eq!(
        error.as_deref(),
        Some(
            "Kept the legacy extension. The legacy receipt does not identify an exact Git commit."
        )
    );

    let g = fixture();
    let sha = "c".repeat(40);
    let snapshot = g.copy_version(&sha);
    let target = g.directory.join("hello/1.0.0").display().to_string();
    g.record(json!({"spec":{"source":"owner/tool"},"target":target,
        "result":{"mode":"github","version":"1.0.0","revision":sha,"subdirectory":"",
            "repository":"owner/tool"}}));
    let link = link(&g.directory, "hello").unwrap();
    assert!(managed(&link, records(&g.directory).unwrap().get("hello"), &g.user).unwrap());
    assert_eq!(link.snapshot, snapshot);
    let rows = g.scope(true).migrate_all(&specs, &Fake::default());
    assert_eq!(row(rows), ("would-migrate", Some("1.0.0".into()), None));
    let pinned = declared(&json!({"source":"owner/tool","revision":"d".repeat(40)}));
    let (status, _, error) = row(g.scope(true).migrate_all(&pinned, &Fake::default()));
    assert_eq!(
        (status, error),
        (
            "legacy",
            Some(format!("Kept the legacy extension. {MISMATCH}"))
        )
    );
}

#[test]
fn only_exact_old_links_are_read() {
    let f = fixture();
    assert_eq!(records(&f.directory), Some(Records::new()));
    let container = create_dir(&f.directory.join("hello")).unwrap();
    symlink("latest", container.join("current")).unwrap();
    assert!(link(&f.directory, "hello").is_none());
    assert_eq!(
        linked_names(&f.directory),
        BTreeSet::from(["hello".to_owned()])
    );
    fs::remove_file(container.join("current")).unwrap();
    let snapshot = create_dir(&container.join("1.0.0")).unwrap();
    write(
        &snapshot.join("receipt.json"),
        &json!({"name":"other","version":"1.0.0"}),
    )
    .unwrap();
    symlink("1.0.0", container.join("current")).unwrap();
    assert!(link(&f.directory, "hello").is_none());
    write(
        &f.directory.join(".sync.json"),
        &Value::Object((0..129).map(|n| (n.to_string(), json!({}))).collect()),
    )
    .unwrap();
    assert_eq!(records(&f.directory), None);
}

#[test]
fn staged_files_must_match_the_old_snapshot() {
    let f = fixture();
    let staged = create_dir(&f.base.0.join("staged")).unwrap();
    for file in ["vis-extension.json", "extension.py"] {
        fs::copy(f.source.join(file), staged.join(file)).unwrap();
    }
    fs::write(staged.join("receipt.json"), "not in the source").unwrap();
    check_files(&staged, &f.source).unwrap();
    let error = |f: &Fixture| check_files(&staged, &f.source).unwrap_err().to_string();
    fs::write(f.source.join("extension.py"), "print('HELLO')\n").unwrap();
    assert_eq!(error(&f), DIFFER);
    fs::copy(staged.join("extension.py"), f.source.join("extension.py")).unwrap();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let path = f.source.join("extension.py");
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
        assert_eq!(error(&f), DIFFER);
        fs::set_permissions(&path, fs::Permissions::from_mode(0o644)).unwrap();
        fs::set_permissions(
            staged.join("extension.py"),
            fs::Permissions::from_mode(0o644),
        )
        .unwrap();
    }
    check_files(&staged, &f.source).unwrap();
    create_dir(&staged.join("lib")).unwrap();
    fs::write(staged.join("lib/extra.py"), "").unwrap();
    assert_eq!(error(&f), DIFFER);
}

#[test]
fn recovery_undoes_a_switch_without_its_cutover_record() {
    let f = fixture();
    f.link_source();
    let catalog = create_dir(&f.catalog).unwrap();
    let container = create_dir(&f.directory.join(".runtimes/test/hello")).unwrap();
    let prepare = || {
        create_dir(&container.join("1.0.0")).unwrap();
        symlink("1.0.0", container.join("current")).unwrap();
        let row = Journal {
            previous: None,
            next: Some("1.0.0".into()),
            owner: Some("1.0.0".into()),
            created: true,
            runtime_version: "1".into(),
            runtime_digest: "digest".into(),
            migration: true,
        };
        journal(&container, &row).unwrap();
    };
    prepare();
    recover(&container, &catalog, ID).unwrap();
    assert!(container.join("current").symlink_metadata().is_err());
    assert!(!container.join("1.0.0").exists());
    assert!(!container.join(".transaction").exists());

    prepare();
    mark(&catalog, &f.directory, "hello", ID, None).unwrap();
    recover(&container, &catalog, ID).unwrap();
    assert_eq!(
        pointer(&container, "current").unwrap().as_deref(),
        Some("1.0.0")
    );
    assert_eq!(
        pointer(&container, ".sync-current").unwrap().as_deref(),
        Some("1.0.0")
    );
}

#[test]
fn a_project_entry_records_its_nearest_project() {
    let f = fixture();
    let root = create_dir(&f.base.0.join("work")).unwrap();
    let nested = create_dir(&root.join("app/.vis/extensions/hello/1.0.0")).unwrap();
    fs::write(nested.join("extension.py"), "").unwrap();
    assert_eq!(
        project_path(&nested.join("extension.py"), &root).as_deref(),
        Some("app")
    );
    assert_eq!(project_path(&f.source.join("extension.py"), &root), None);
}

#[test]
fn a_retired_old_package_keeps_its_files_under_a_hidden_name() {
    // User report: sync kept old vis-spel 0.2.0 after the pin moved to 0.3.0.
    let f = fixture();
    f.link_source();
    let retired = retire(&f.directory, "hello").unwrap();
    assert_eq!(retired, f.directory.join(".hello.old-product"));
    assert!(retired.join("current").read_link().is_ok());
    assert!(f.scope(false).pending().is_empty());
    assert!(link(&f.directory, "hello").is_none());
    restore(&f.directory, "hello", &retired).unwrap();
    assert_eq!(
        f.scope(false).pending(),
        BTreeSet::from(["hello".to_owned()])
    );
    // A second retirement does not replace the first folder.
    let first = retire(&f.directory, "hello").unwrap();
    f.link_source();
    let second = retire(&f.directory, "hello").unwrap();
    assert_eq!(second, f.directory.join(".hello.old-product-2"));
    assert!(first.is_dir() && second.is_dir());
    assert!(retire(&f.directory, "hello").is_err());
    drop(f.base);
}
