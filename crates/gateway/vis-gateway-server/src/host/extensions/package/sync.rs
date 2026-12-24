//! Reconcile persisted package declarations. Preview does not fetch or prepare packages.

use super::*;
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write as _,
};
use vis_config::Tier;

/// `None` is a declaration of another shape.
type Declarations = BTreeMap<String, Option<Declared>>;

fn directory(path: &Path) -> PathBuf {
    discovery::canonical_db(path).unwrap_or_else(|_| path.to_owned())
}

fn add_layers(out: &mut Declarations, config: &Config, layers: &[(Tier, &Path)]) {
    for (tier, base) in layers {
        if let Some(rows) = config.layer(*tier)["extensions"].as_object() {
            for (name, spec) in rows {
                let mut spec = Declared::read(spec);
                if let Some(Declared { source, .. }) = &mut spec
                    && !source.contains("://")
                    && !source.starts_with('~')
                    && !source.is_empty()
                {
                    // A path that is not text cannot be a source.
                    let path = directory(&base.join(&*source));
                    *source = path.to_str().unwrap_or_default().to_owned();
                }
                out.insert(name.clone(), spec);
            }
        }
    }
}

fn project_specs(config: &Config, cwd: &Path, overlay_alias: bool) -> Declarations {
    let mut specs = BTreeMap::new();
    add_layers(&mut specs, config, &[(Tier::ProjectYaml, cwd)]);
    if !overlay_alias {
        add_layers(&mut specs, config, &[(Tier::Overlay, &cwd.join(".vis"))]);
    }
    specs
}

fn is_glob(spec: Option<&Declared>) -> bool {
    spec.is_some_and(|s| !s.source.contains("://") && s.source.contains(['*', '?', '[']))
}

struct Sync<'a> {
    host: InstallHost<'a>,
    rt: &'a tokio::runtime::Runtime,
    dry: bool,
    refresh: bool,
    prune: bool,
    digest: Option<String>,
    out: String,
    warnings: String,
    count: usize,
    failed: usize,
}

impl Sync<'_> {
    fn id(&self) -> &str {
        &self.host.runtime.descriptor().id
    }

    fn store(&self, destination: &Path) -> PathBuf {
        destination.join(".runtimes").join(self.id())
    }

    fn approved(&mut self, container: &Path, version: &str) -> io::Result<()> {
        let digest = match self.digest.take() {
            Some(digest) => digest,
            None if self.dry => self.host.runtime.digest()?,
            None => self.host.runtime.review(&self.host.home.join("runtimes"))?,
        };
        let digest = &*self.digest.insert(digest);
        let runtime = self.host.runtime.descriptor();
        let root = container.join(version);
        let version = interpreter::approval_version(&self.host.runtime);
        let identity = Identity::new(&root, &runtime.id, &version, digest)?;
        approval::check_current(&root)?;
        approval::verify(self.host.catalog, &identity, &root)?;
        // A runtime update carried the approval. Install the package again: it
        // rebuilds the environment for the new runtime and keeps the approval.
        if approval::carried(self.host.catalog, &identity).is_some() {
            return Err(io::Error::other("The runtime version changed."));
        }
        Ok(())
    }

    fn scope(
        &mut self,
        scope: &str,
        destination: &Path,
        root: Option<&Path>,
        specs: &Declarations,
    ) -> io::Result<()> {
        let store = self.store(destination);
        if !self.dry && store.try_exists()? {
            real_dir(&store)?;
            let _lock = claim(&store)?;
            for item in store.read_dir()? {
                let item = item?;
                if item.file_name().to_str().is_some_and(name_ok) && item.file_type()?.is_dir() {
                    tidy(&item.path(), self.host.catalog, self.id())?;
                }
            }
        }
        let active: BTreeMap<_, _> = installed(&store)?.into_iter().collect();
        let pending = self.legacy(scope, destination, root, specs);
        for (name, spec) in specs {
            let spec = spec.as_ref();
            if is_glob(spec) || pending.contains(name) {
                continue;
            }
            let before = active.get(name).map(String::as_str);
            match self.package(&store, name, spec, before) {
                Ok((status, version)) => self.row(scope, name, status, version.as_deref(), None),
                Err(error) => self.row(scope, name, "failed", None, Some(&error.to_string())),
            }
        }
        if self.prune {
            for (name, version) in active {
                let container = store.join(&name);
                if specs.get(&name).is_some_and(|s| !is_glob(s.as_ref()))
                    || !owned(&container, &version)?
                {
                    continue;
                }
                if self.dry {
                    self.row(scope, &name, "would-prune", None, None);
                } else {
                    let _lock = claim(&store)?;
                    if pointer(&container, "current")?.as_deref() != Some(&version)
                        || !owned(&container, &version)?
                    {
                        self.row(
                            scope,
                            &name,
                            "failed",
                            None,
                            Some("The installation changed. Run the command again."),
                        );
                        continue;
                    }
                    unlink_current(&container, self.host.catalog, self.id(), &version)?;
                    self.row(scope, &name, "pruned", None, None);
                }
            }
        }
        Ok(())
    }

    /// Migrate old package links first. Return the names that sync must not reconcile.
    fn legacy(
        &mut self,
        scope: &str,
        destination: &Path,
        root: Option<&Path>,
        specs: &Declarations,
    ) -> BTreeSet<String> {
        let entries = self
            .host
            .runtime
            .descriptor()
            .discovery
            .as_ref()
            .and_then(|d| d.directory_entries.clone())
            .unwrap_or_default();
        let legacy = legacy::Scope {
            id: self.id(),
            entries: &entries,
            catalog: self.host.catalog,
            directory: destination,
            root,
            user: self.host.user,
            dry: self.dry,
        };
        let pending = legacy.pending();
        let rows = legacy.migrate_all(specs, &*self);
        let active: BTreeSet<String> = installed(&self.store(destination))
            .map(|rows| rows.into_iter().map(|(name, _)| name).collect())
            .unwrap_or_default();
        for row in rows {
            let spec = specs
                .get(&row.name)
                .map(Option::as_ref)
                .filter(|spec| !is_glob(*spec));
            if let (Some(spec), Some(reason)) =
                (spec.filter(|_| row.status == "legacy"), &row.error)
            {
                self.replace(scope, destination, &row.name, spec, reason);
                continue;
            }
            if row.status == "legacy" && spec.is_none() && active.contains(&row.name) {
                self.supersede(scope, destination, &row.name);
                continue;
            }
            self.row(
                scope,
                &row.name,
                row.status,
                row.version.as_deref(),
                row.error.as_deref(),
            );
        }
        pending
    }

    /// Move aside an old package that cannot migrate when the runtime store
    /// already has a package of that name. The old folder is out of date.
    fn supersede(&mut self, scope: &str, destination: &Path, name: &str) {
        if self.dry {
            self.row(scope, name, "would-retire-legacy", None, None);
            return;
        }
        match legacy::retire(destination, name) {
            Ok(path) => {
                let note = format!(
                    "The installed package replaces it. Moved the legacy extension to {}.",
                    path.display()
                );
                self.row(scope, name, "retired-legacy", None, Some(&note));
            }
            Err(error) => {
                let text = format!("Kept the legacy extension. Cannot move it: {error}");
                self.row(scope, name, "legacy", None, Some(&text));
            }
        }
    }

    /// Replace an old package that cannot migrate with its declared package. The
    /// old folder moves to a `.old-product` name. It moves back when the declared
    /// package does not install.
    fn replace(
        &mut self,
        scope: &str,
        destination: &Path,
        name: &str,
        spec: Option<&Declared>,
        kept: &str,
    ) {
        if self.dry {
            self.row(scope, name, "would-replace-legacy", None, None);
            return;
        }
        let retired = match legacy::retire(destination, name) {
            Ok(path) => path,
            Err(error) => {
                self.row(
                    scope,
                    name,
                    "legacy",
                    None,
                    Some(&format!("{kept} {error}")),
                );
                return;
            }
        };
        let store = self.store(destination);
        let result = installed(&store).and_then(|rows| {
            let before = rows
                .into_iter()
                .find(|(row, _)| row == name)
                .map(|(_, v)| v);
            self.package(&store, name, spec, before.as_deref())
        });
        match result {
            Ok((status, version)) => {
                let note = format!("Moved the legacy extension to {}.", retired.display());
                self.row(scope, name, status, version.as_deref(), Some(&note));
            }
            Err(error) => {
                let restored = legacy::restore(destination, name, &retired);
                let mut text = format!("{kept} The declared package did not install: {error}");
                if let Err(error) = restored {
                    let _ = write!(text, " Cannot move {} back: {error}", retired.display());
                }
                self.row(scope, name, "legacy", None, Some(&text));
            }
        }
    }

    fn row(
        &mut self,
        scope: &str,
        name: &str,
        status: &str,
        version: Option<&str>,
        error: Option<&str>,
    ) {
        self.count += usize::from(!matches!(
            status,
            "pruned" | "would-prune" | "legacy" | "retired-legacy" | "would-retire-legacy"
        ));
        self.failed += usize::from(status == "failed");
        let _ = write!(self.out, "{scope}  {name}  {status}");
        if let Some(version) = version {
            let _ = write!(self.out, "  {version}");
        }
        if let Some(error) = error {
            let _ = write!(self.out, " — {error}");
        }
        self.out.push('\n');
    }

    fn package(
        &mut self,
        store: &Path,
        name: &str,
        spec: Option<&Declared>,
        before: Option<&str>,
    ) -> io::Result<(&'static str, Option<String>)> {
        let spec = Spec::parse(name, spec, self.host.user)?;
        let container = store.join(name);
        if let Some(version) = before
            && owned(&container, version)?
        {
            let receipt = snapshot_data(&container, name, version)?;
            if spec.matches(&receipt, self.refresh) && self.approved(&container, version).is_ok() {
                return Ok(("current", Some(version.to_owned())));
            }
        }
        if self.dry {
            return Ok((
                if before.is_some() {
                    "would-update"
                } else {
                    "would-install"
                },
                None,
            ));
        }
        let options = InstallOptions {
            expected: Some(Expectation {
                name,
                previous: before,
                release: None,
            }),
            managed: true,
            ..InstallOptions::default()
        };
        match spec.source {
            Origin::Local(root) => self.host.install_with(store, &root, options)?,
            Origin::Git(repo) => {
                self.install_git(store, &repo, spec.revision, spec.version, options)?
            }
        };
        Ok(("installed", pointer(&container, "current")?))
    }

    fn install_git(
        &self,
        store: &Path,
        repo: &center::Repository,
        revision: Option<&str>,
        version: Option<&str>,
        options: InstallOptions<'_>,
    ) -> io::Result<String> {
        let approved = if revision.is_none() {
            Some(cli_wait(
                self.rt,
                repo.review(&vis_llm::native::NativeHttp::from_env()?, version),
            )?)
        } else {
            None
        };
        let revision = revision
            .or_else(|| approved.as_ref().map(|row| row.revision.as_str()))
            .ok_or_else(|| bad("Set a valid Git commit SHA."))?;
        self.host.checkout_install(
            store,
            GitOrigin {
                repository: repo,
                revision,
                approved: approved.as_ref(),
            },
            options,
        )
    }
}

impl legacy::Installer for Sync<'_> {
    fn checkout(
        &self,
        repository: &center::Repository,
        revision: &str,
    ) -> io::Result<(Scratch, PathBuf)> {
        repository.checkout(revision)
    }

    fn install(
        &self,
        store: &Path,
        project: &Path,
        git: Option<(&center::Repository, &str)>,
        managed: bool,
        cutover: legacy::Cutover<'_>,
    ) -> io::Result<()> {
        let options = InstallOptions {
            git: git.map(|(repository, revision)| GitOrigin {
                repository,
                revision,
                approved: None,
            }),
            managed,
            legacy: Some(cutover),
            ..InstallOptions::default()
        };
        self.host.install_with(store, project, options).map(drop)
    }
}

/// Finish an interrupted change, then clean a store that older versions of Vis
/// filled. A removed package has no active link and keeps its source.
fn tidy(container: &Path, catalog: &Path, id: &str) -> io::Result<()> {
    recover(container, catalog, id)?;
    if pointer(container, "current")?.is_some() {
        keep_one(container, catalog, id)?;
    }
    Ok(())
}

fn owned(container: &Path, current: &str) -> io::Result<bool> {
    Ok(pointer(container, ".sync-current")?.as_deref() == Some(current))
}

enum Origin {
    Local(PathBuf),
    Git(center::Repository),
}
struct Spec<'a> {
    source: Origin,
    revision: Option<&'a str>,
    version: Option<&'a str>,
}

impl<'a> Spec<'a> {
    fn parse(name: &str, raw: Option<&'a Declared>, user: &Path) -> io::Result<Self> {
        let raw = raw
            .filter(|raw| name_ok(name) && !raw.source.trim().is_empty())
            .ok_or_else(|| bad("Use a valid extension package declaration."))?;
        let source = raw.source.as_str();
        let folder = raw.subdirectory.as_deref();
        let revision = raw.revision.as_deref();
        let version = raw.version.as_deref().filter(|v| *v != "latest");
        if revision.is_some_and(|s| !center::sha(s))
            || version.is_some_and(|s| !version_ok(s))
            || revision.is_some() && raw.version.is_some()
        {
            return Err(bad(
                "Choose a full lowercase Git commit SHA or a release version.",
            ));
        }
        let source = match center::Repository::from_source(source, folder)? {
            Some(repo) => Origin::Git(repo),
            None if revision.is_none() && raw.version.is_none() => {
                Origin::Local(local_source(source, folder, user)?)
            }
            None => return Err(bad("Select a revision or version only for GitHub sources.")),
        };
        Ok(Self {
            source,
            revision,
            version,
        })
    }

    fn matches(&self, row: &Receipt, refresh: bool) -> bool {
        match &self.source {
            Origin::Local(root) => {
                !refresh
                    && row.repository_url.is_none()
                    && row.archive_sha256.is_none()
                    && row.source.as_deref() == root.to_str()
            }
            Origin::Git(repo) => {
                row.repository_url.as_ref() == Some(&repo.url)
                    && row.subdirectory.as_ref() == Some(&repo.folder)
                    && if self.revision.is_some() {
                        row.revision.as_deref() == self.revision
                    } else if let Some(version) = self.version {
                        row.version == version
                    } else {
                        !refresh
                    }
            }
        }
    }
}

struct Plan {
    alias: bool,
    global: PathBuf,
    project: PathBuf,
    persisted: Declarations,
    overlay: Declarations,
}

impl Plan {
    fn new(home: &Path, cwd: &Path, global: &Path, config: &Config) -> Self {
        let alias = directory(&cwd.join(".vis")) == directory(home);
        let mut persisted = Declarations::new();
        add_layers(
            &mut persisted,
            config,
            &[(Tier::GlobalYaml, home), (Tier::State, home)],
        );
        let mut overlay = project_specs(config, cwd, alias);
        if alias {
            persisted.append(&mut overlay);
        }
        Self {
            alias,
            global: directory(global),
            project: directory(&cwd.join(".vis/extensions")),
            persisted,
            overlay,
        }
    }
}

pub(super) fn run(
    host: InstallHost<'_>,
    cwd: &Path,
    global: &Path,
    rt: &tokio::runtime::Runtime,
    config: &Config,
    args: &Arguments,
) -> io::Result<Output> {
    let started = Instant::now();
    let mut sync = Sync {
        host,
        rt,
        dry: args.flag("dry-run"),
        refresh: args.flag("refresh"),
        prune: args.flag("prune"),
        digest: None,
        out: String::new(),
        warnings: String::new(),
        count: 0,
        failed: 0,
    };
    let plan = Plan::new(sync.host.home, cwd, global, config);
    if !args.flag("project") {
        sync.scope("global", &plan.global, None, &plan.persisted)?;
    }
    if !args.flag("global") && !plan.alias {
        sync.scope("project", &plan.project, Some(cwd), &plan.overlay)?;
    }
    let (verb, suffix) = if sync.dry {
        ("Checked", "")
    } else {
        (
            "Synced",
            " Run /reload to use prepared extensions in existing sessions.",
        )
    };
    let _ = writeln!(
        sync.out,
        "{verb} {} package(s) in {} ms; {} failed.{suffix}",
        sync.count,
        started.elapsed().as_millis(),
        sync.failed
    );
    let mut output = if sync.failed > 0 {
        Output::user_error("Extension sync did not complete for every package")
    } else {
        Output::default()
    };
    sync.warnings.push_str(&output.stderr);
    output.stderr = sync.warnings;
    output.stdout = sync.out;
    Ok(output)
}
