//! Install one release bundle: download, verify, unpack, check, select.
//!
//! A bundle is an immutable folder `$VIS_HOME/install/bundles/<name>` with the
//! engine and its resources. The selection record
//! names the bundle that runs and the one before it. Each step before the
//! selection changes nothing that runs; a failure leaves the old selection.
use crate::{
    archive::{self, Packing},
    paths::{self, Layout},
    source::Source,
    state::{self, Record},
    sums::{self, Sums},
    track::{self, Components, Selection, Stamp, Track, Wanted},
    ui::{Ctx, fail, fail1},
};
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    fs,
    io::{self, Read},
    path::{Path, PathBuf},
    process::{Command, Stdio},
};
use vis_contract::env::Var;

/// The web app of a release.
const WEB_ARCHIVE: &str = "vis-web.tar.gz";

/// The record of the parts that an installation selected, inside the bundle.
pub(crate) const CHOICE_FILE: &str = ".vis-agent-selection";

#[derive(Clone, Debug)]
pub(crate) struct Choice {
    pub(crate) track: Track,
    pub(crate) wanted: Wanted,
    pub(crate) edition: String,
    pub(crate) components: Components,
    pub(crate) runtimes: String,
    pub(crate) keep_gateway: bool,
}

impl Choice {
    fn line(&self) -> String {
        format!("{} {} {}\n", self.edition, self.components, self.runtimes)
    }
}

/// Hold the installation lock while one command changes the store.
#[derive(Debug)]
pub(crate) struct Lock {
    _file: fs::File,
}

impl Lock {
    pub(crate) fn take(layout: &Layout) -> io::Result<Self> {
        fs::create_dir_all(&layout.install)?;
        let file = fs::OpenOptions::new()
            .create(true)
            .truncate(false)
            .write(true)
            .open(layout.file(".lock"))?;
        file.lock()?;
        Ok(Self { _file: file })
    }
}

pub(crate) fn random_suffix() -> String {
    use ring::rand::SecureRandom;
    let mut bytes = [0u8; 4];
    let _ = ring::rand::SystemRandom::new().fill(&mut bytes);
    sums::hex(&bytes)
}

/// A private folder next to the bundles, so that the final rename stays on one volume.
#[derive(Debug)]
pub(crate) struct Staging(PathBuf);

impl Staging {
    pub(crate) fn new(layout: &Layout) -> io::Result<Self> {
        let dir = layout.file(&format!(".staging-{}", random_suffix()));
        fs::create_dir_all(&dir)?;
        Ok(Self(dir))
    }

    pub(crate) fn path(&self) -> &Path {
        &self.0
    }
}

impl Drop for Staging {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

/// Resolve the tag of a release or beta update.
pub(crate) fn resolve(ctx: &Ctx, source: &Source, choice: &Choice) -> io::Result<String> {
    match (&choice.wanted, choice.track) {
        (Wanted::Tag(tag), _) => {
            if !source.has_release(tag)? {
                return Err(fail(&[
                    format!("{} has no published release {tag}", source.describe()),
                    "No other version was installed. See the versions: vis-agent update --list"
                        .to_owned(),
                ]));
            }
            Ok(tag.clone())
        }
        (Wanted::Newest, Track::Beta) => source.beta(),
        (Wanted::Newest, _) => {
            ctx.say(&format!(
                "resolving the latest release from {}",
                source.describe()
            ));
            source.latest()
        }
    }
}

/// The selected bundle, when it is the build of `tag` with the same parts.
fn current(layout: &Layout, tag: &str, choice: &Choice) -> Option<Selection> {
    let selection = state::selection(layout)?;
    let dir = layout.bundle(&selection.bundle);
    let complete = dir.join(paths::engine_file()).is_file()
        && fs::read_to_string(dir.join(CHOICE_FILE)).ok()? == choice.line()
        && selection.stamp.tag().as_deref() == Some(tag)
        && selection.stamp.track == choice.track;
    complete.then_some(selection)
}

/// The SHA256SUMS of `tag`.
fn read_sums(source: &Source, tag: &str) -> io::Result<Sums> {
    let text = source.text(tag, "SHA256SUMS")?.ok_or_else(|| {
        fail(&[
            format!("{tag} publishes no SHA256SUMS, so its downloads cannot be verified"),
            "Installation unchanged.".to_owned(),
        ])
    })?;
    Ok(Sums::parse(&text))
}

/// Download `asset` to `archive` and check it against SHA256SUMS.
fn download_checked(
    ctx: &Ctx,
    source: &Source,
    tag: &str,
    sums: &Sums,
    asset: &str,
    archive: &Path,
) -> io::Result<()> {
    ctx.say(&format!("downloading {asset}"));
    if !source.download(tag, asset, archive)? {
        return Err(fail1(format!(
            "{tag} lists {asset} but does not publish it"
        )));
    }
    sums::verify(sums, asset, archive)?;
    ctx.say(&format!("verified {asset} against SHA256SUMS"));
    Ok(())
}

/// The archive that the installer script took the running program from. The script picks the
/// newest release, so another version or track needs another archive.
fn handed_over(sums: &Sums, asset: &str, archive: &Path) -> bool {
    archive.file_name().is_some_and(|name| name == asset)
        && sums::verify(sums, asset, archive).is_ok()
}

/// Install the release or beta build that `choice` names.
pub(crate) fn release(ctx: &Ctx, source: &Source, choice: &Choice) -> io::Result<Stamp> {
    let target = paths::host_target()
        .ok_or_else(|| fail1("this platform has no Vis release; use vis-agent update dev"))?;
    let tag = resolve(ctx, source, choice)?;
    let pinned_beta = matches!(choice.wanted, Wanted::Tag(_)) && choice.track == Track::Beta;
    ctx.say(&format!(
        "resolving {} for {target} on the {} track in {tag}",
        choice.edition, choice.track
    ));
    let _lock = Lock::take(&ctx.layout)?;
    if let Some(selection) = current(&ctx.layout, &tag, choice) {
        ctx.say(&format!(
            "already up to date: {} {} revision {} ({})",
            choice.edition, selection.stamp.version, selection.stamp.commit, choice.track
        ));
        refresh_command(ctx)?;
        prune_after_install(ctx, &selection.bundle);
        return Ok(selection.stamp);
    }
    let sums = read_sums(source, &tag)?;
    let staging = Staging::new(&ctx.layout)?;
    let bundle = staging.path().join("bundle");
    let stamp = unpack_bundle(ctx, source, &tag, &sums, target, &choice.edition, &staging)?;
    check_tag(&stamp, &tag)?;
    components(
        ctx,
        source,
        &tag,
        &sums,
        &bundle,
        choice,
        pinned_beta,
        staging.path(),
    )?;
    smoke(ctx, &bundle, &stamp.version)?;
    finish(ctx, staging, &stamp, choice, &tag)?;
    Ok(stamp)
}

/// Unpack the archive of the install script, or else the archive of the release, and check the files.
fn unpack_bundle(
    ctx: &Ctx,
    source: &Source,
    tag: &str,
    sums: &Sums,
    target: &str,
    edition: &str,
    staging: &Staging,
) -> io::Result<Stamp> {
    let of_script = Packing::of_script(target);
    let find = |packing: Packing| {
        let asset = sums.archive(edition, target, packing.extension())?;
        Some((asset, packing))
    };
    let given = ctx.env.get(Var::AgentArchive).map(PathBuf::from);
    let given = given.zip(find(of_script));
    let given = given.filter(|(archive, (asset, _))| handed_over(sums, asset, archive));
    let (archive, asset, packing) = if let Some((archive, (asset, packing))) = given {
        ctx.say(&format!("verified {asset} against SHA256SUMS"));
        (archive, asset, packing)
    } else {
        // An older release has only the archive for the install script.
        let found = find(Packing::TarZstd).or_else(|| find(of_script));
        let (asset, packing) = found.ok_or_else(|| {
            fail(&[
                format!("no {edition} archive for {target} in {tag}"),
                format!("Checked {}", source.describe()),
                "Release archives exist for macOS arm64, Linux arm64 and x64, and Windows arm64 and x64.".to_owned(),
                "For a source build use vis-agent update dev.".to_owned(),
            ])
        })?;
        let archive = staging.path().join(&asset);
        download_checked(ctx, source, tag, sums, &asset, &archive)?;
        (archive, asset, packing)
    };
    let bundle = staging.path().join("bundle");
    let files = archive::extract(&archive, packing, &bundle)?.files;
    check_bundle(&bundle, &files, target, edition, &asset, packing)
}

/// Publish a checked bundle, select it, update the command and record the choices.
pub(crate) fn finish(
    ctx: &Ctx,
    staging: Staging,
    stamp: &Stamp,
    choice: &Choice,
    tag: &str,
) -> io::Result<()> {
    let bundle = staging.path().join("bundle");
    install_runtimes(ctx, &bundle, &choice.runtimes)?;
    fs::write(bundle.join(CHOICE_FILE), choice.line())?;
    if choice.keep_gateway {
        ctx.say("leaving the gateway alone (--keep-gateway)");
    } else {
        release_gateway(ctx);
    }
    let name = publish(&ctx.layout, &bundle, stamp, tag)?;
    drop(staging);
    ctx.say(&format!(
        "selected {} {} revision {} ({})",
        choice.edition, stamp.version, stamp.commit, choice.track
    ));
    refresh_command(ctx)?;
    prune_after_install(ctx, &name);
    state::save_choices(
        &ctx.layout,
        choice.track,
        choice.components,
        &choice.runtimes,
    )?;
    let mut parts = vec!["engine"];
    let dir = ctx.layout.bundle(&name);
    if dir.join("vis-web").is_dir() || dir.join("vis-web-dev").is_dir() {
        parts.push("web app");
    }
    ctx.say(&format!(
        "installed {}: {} revision {} ({})",
        parts.join(" + "),
        stamp.version,
        stamp.commit,
        choice.track
    ));
    Ok(())
}

fn bad_bundle(text: &str) -> io::Error {
    fail(&[
        format!("the release bundle {text}"),
        "Installation unchanged.".to_owned(),
    ])
}

/// The `manifest.json` of a bundle, from `tools/release/release`.
#[derive(Deserialize)]
struct BundleManifest {
    target: String,
    edition: String,
    version: String,
    commit: String,
    /// A local test build has no inference.
    inference_stub: bool,
    files: Option<Vec<BundleFile>>,
}

#[derive(Deserialize)]
struct BundleFile {
    file: String,
    bytes: u64,
    sha256: String,
}

/// What the installer reads of a `vis-runtime.json`.
#[derive(Deserialize)]
struct PackageIdentity {
    id: String,
    version: String,
}

/// Each file of the manifest has its size and SHA-256, and no other file is present.
fn check_files(bundle: &Path, manifest: &BundleManifest, files: &[String]) -> io::Result<()> {
    let listed = manifest
        .files
        .as_deref()
        .ok_or_else(|| bad_bundle("manifest lists no files"))?;
    let mut expected = std::collections::BTreeSet::new();
    for BundleFile {
        file: name,
        bytes,
        sha256,
    } in listed
    {
        let rel = archive::safe_relative(name)
            .ok_or_else(|| bad_bundle(&format!("lists an invalid path {name}")))?;
        if !expected.insert(name.to_owned())
            || !file_digest_matches(&bundle.join(rel), *bytes, sha256).unwrap_or(false)
        {
            return Err(bad_bundle(&format!("has an invalid file: {name}")));
        }
    }
    let actual: std::collections::BTreeSet<String> = files
        .iter()
        .filter(|name| *name != paths::MANIFEST)
        .cloned()
        .collect();
    if actual != expected {
        return Err(bad_bundle("has files that its manifest does not describe"));
    }
    Ok(())
}

fn file_digest_matches(path: &Path, bytes: u64, sha256: &str) -> io::Result<bool> {
    Ok(fs::metadata(path)?.len() == bytes && sums::sha256_file(path)? == sha256)
}

/// Check the manifest, every file it lists, the build stamp and the engine.
pub(crate) fn check_bundle(
    bundle: &Path,
    files: &[String],
    target: &str,
    edition: &str,
    asset: &str,
    packing: Packing,
) -> io::Result<Stamp> {
    let bad = bad_bundle;
    let manifest: BundleManifest = serde_json::from_slice(
        &fs::read(bundle.join(paths::MANIFEST)).map_err(|_| bad("has no manifest.json"))?,
    )
    .map_err(|_| bad("has an invalid manifest.json"))?;
    let (version, commit) = (&manifest.version, &manifest.commit);
    if !track::version_valid(version) || !track::commit_valid(commit) {
        return Err(bad("has an invalid version or commit"));
    }
    if manifest.target != target || manifest.edition != edition || manifest.inference_stub {
        return Err(bad(
            "is for another platform or edition, or is a local test build",
        ));
    }
    if asset != format!("{edition}-{version}-{target}{}", packing.extension()) {
        return Err(bad("name disagrees with its manifest"));
    }
    check_files(bundle, &manifest, files)?;
    let stamp = Stamp::parse(
        &fs::read_to_string(bundle.join(paths::STAMP)).map_err(|_| bad("has no build stamp"))?,
    )
    .filter(|stamp| stamp.version == *version && stamp.commit == *commit)
    .ok_or_else(|| bad("build stamp disagrees with its manifest"))?;
    if !bundle.join(paths::engine_file()).is_file() {
        return Err(bad("has no engine"));
    }
    Ok(stamp)
}

/// A release tag names its version; a beta tag names its commit.
pub(crate) fn check_tag(stamp: &Stamp, tag: &str) -> io::Result<()> {
    if stamp.tag().as_deref() == Some(tag) {
        return Ok(());
    }
    Err(fail(&[
        format!(
            "{tag} contains the {} build {} {}, not that build",
            stamp.track, stamp.version, stamp.commit
        ),
        "Installation unchanged.".to_owned(),
    ]))
}

#[expect(
    clippy::too_many_arguments,
    reason = "One call site passes the staged state."
)]
fn components(
    ctx: &Ctx,
    source: &Source,
    tag: &str,
    sums: &Sums,
    bundle: &Path,
    choice: &Choice,
    pinned_beta: bool,
    staging: &Path,
) -> io::Result<()> {
    if choice.components.web {
        if sums.get(WEB_ARCHIVE).is_some() {
            let archive = staging.join(WEB_ARCHIVE);
            ctx.say(&format!("downloading {WEB_ARCHIVE}"));
            if !source.download(tag, WEB_ARCHIVE, &archive)? {
                return Err(fail1(format!(
                    "{tag} lists {WEB_ARCHIVE} but does not publish it"
                )));
            }
            sums::verify(sums, WEB_ARCHIVE, &archive)?;
            let unpack = staging.join("web");
            archive::extract(&archive, Packing::TarGzip, &unpack)?;
            if !unpack.join("vis-web/index.html").is_file() {
                return Err(fail1(
                    "the release web app bundle is missing its index.html",
                ));
            }
            fs::rename(unpack.join("vis-web"), bundle.join("vis-web"))?;
        } else if pinned_beta {
            return Err(fail(&[
                format!("incomplete beta {tag}: missing {WEB_ARCHIVE}"),
                "The selected components must come from the same build. Installation unchanged."
                    .to_owned(),
            ]));
        } else {
            ctx.say(&format!(
                "{tag} publishes no web app; vis-agent web needs VIS_WEB_DIR"
            ));
        }
    }
    Ok(())
}

/// Run the new executables once before the selection changes.
pub(crate) fn smoke(ctx: &Ctx, bundle: &Path, version: &str) -> io::Result<()> {
    let output = Command::new(bundle.join(paths::engine_file()))
        .arg("--version")
        .env(Var::VisHome, &ctx.layout.home)
        .stdin(Stdio::null())
        .output()
        .map_err(|error| {
            fail(&[
                format!("the new engine did not start: {error}"),
                "Installation unchanged.".to_owned(),
            ])
        })?;
    let text = String::from_utf8_lossy(&output.stdout);
    let reported = text.trim();
    if !output.status.success() {
        return Err(fail(&[
            "the new engine did not start with --version".to_owned(),
            "Installation unchanged.".to_owned(),
        ]));
    }
    if reported == "vis-agent dev" {
        ctx.warn("the new engine is a development build; its version was not checked");
    } else if reported != format!("vis-agent {version}") {
        return Err(fail(&[
            format!("the new engine reports '{reported}', not version {version}"),
            "Installation unchanged.".to_owned(),
        ]));
    }
    Ok(())
}

fn identity(path: &Path) -> io::Result<PackageIdentity> {
    let mut text = String::new();
    fs::File::open(path)?
        .take(65_536)
        .read_to_string(&mut text)?;
    serde_json::from_str(&text).map_err(io::Error::other)
}

pub(crate) fn copy_tree(from: &Path, to: &Path) -> io::Result<()> {
    fs::create_dir_all(to)?;
    for entry in fs::read_dir(from)? {
        let entry = entry?;
        let kind = entry.file_type()?;
        let target = to.join(entry.file_name());
        if kind.is_dir() {
            copy_tree(&entry.path(), &target)?;
        } else if kind.is_symlink() {
            return Err(fail1(format!(
                "invalid file in a runtime package: {}",
                entry.path().display()
            )));
        } else {
            fs::copy(entry.path(), &target)?;
        }
    }
    Ok(())
}

/// Copy one runtime package `<id>/<version>` to the store, unless that version is installed.
fn install_runtime(store: &Path, id: &str, package: &Path) -> io::Result<()> {
    let version = package
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default();
    let found = identity(&package.join("vis-runtime.json")).map_err(|_| {
        fail1(format!(
            "missing runtime package descriptor in {}",
            package.display()
        ))
    })?;
    if found.id != id || found.version != version {
        return Err(fail1(format!(
            "invalid runtime package identity in {}",
            package.display()
        )));
    }
    let parent = store.join(id);
    let destination = parent.join(&version);
    if destination.join("vis-runtime.json").is_file() {
        return Ok(());
    }
    if destination.exists() {
        return Err(fail1(format!(
            "incomplete runtime package: {}",
            destination.display()
        )));
    }
    create_private_dir(&parent)?;
    let scratch = parent.join(format!(".stage-{}", random_suffix()));
    let result = copy_tree(package, &scratch.join(&version))
        .and_then(|()| fs::rename(scratch.join(&version), &destination));
    let _ = fs::remove_dir_all(&scratch);
    result
}

/// Copy the selected runtime packages to `$VIS_HOME/runtimes/<id>/<version>`.
/// Keep each installed release intact.
pub(crate) fn install_runtimes(ctx: &Ctx, bundle: &Path, selection: &str) -> io::Result<()> {
    let packages = bundle.join("runtimes");
    if selection == "none" {
        return Ok(());
    }
    let mut found = Vec::new();
    let store = ctx.layout.home.join("runtimes");
    for id_entry in fs::read_dir(&packages).into_iter().flatten() {
        let id_entry = id_entry?;
        let id = id_entry.file_name().to_string_lossy().into_owned();
        if !id_entry.file_type()?.is_dir() {
            continue;
        }
        found.push(id.clone());
        if !track::runtime_selected(selection, &id) {
            continue;
        }
        for version_entry in fs::read_dir(id_entry.path())? {
            install_runtime(&store, &id, &version_entry?.path())?;
        }
    }
    if selection != "all" {
        for item in selection.split(',') {
            if !found.iter().any(|id| id == item) {
                return Err(fail1(format!(
                    "this release does not bundle runtime: {item}"
                )));
            }
        }
    }
    Ok(())
}

pub(crate) fn create_private_dir(path: &Path) -> io::Result<()> {
    #[cfg(unix)]
    {
        use std::os::unix::fs::DirBuilderExt;
        fs::DirBuilder::new()
            .recursive(true)
            .mode(0o700)
            .create(path)
    }
    #[cfg(not(unix))]
    {
        fs::create_dir_all(path)
    }
}

/// Ask an idle managed gateway of the old bundle to stop, with the client that
/// started it. A busy or user-owned gateway keeps running; a failure is not fatal.
pub(crate) fn release_gateway(ctx: &Ctx) {
    let Some(selection) = state::selection(&ctx.layout) else {
        return;
    };
    let engine = ctx
        .layout
        .bundle(&selection.bundle)
        .join(paths::engine_file());
    if !engine.is_file() {
        return;
    }
    let _ = Command::new(engine)
        .args(["gateway", "stop", "--if-idle"])
        .env(Var::VisHome, &ctx.layout.home)
        .stdin(Stdio::null())
        .status();
}

/// Let the selected build apply its own runtime compatibility rules.
pub(crate) fn clean_runtime_store(ctx: &Ctx) {
    let Some(selection) = state::selection(&ctx.layout) else {
        return;
    };
    let engine = ctx
        .layout
        .bundle(&selection.bundle)
        .join(paths::engine_file());
    let result = Command::new(engine)
        .arg("--prune-runtime-store")
        .env(Var::VisHome, &ctx.layout.home)
        .stdin(Stdio::null())
        .output();
    match result {
        Ok(output) if output.status.success() => {
            let notice = String::from_utf8_lossy(&output.stderr);
            if !notice.trim().is_empty() {
                ctx.warn(notice.trim());
            }
        }
        _ => ctx.warn("kept old runtimes: the selected build could not clean the runtime store"),
    }
}

/// Move the bundle into the store and select it with one rename.
pub(crate) fn publish(
    layout: &Layout,
    bundle: &Path,
    stamp: &Stamp,
    tag: &str,
) -> io::Result<String> {
    let edition = fs::read_to_string(bundle.join(CHOICE_FILE))
        .ok()
        .and_then(|line| line.split_whitespace().next().map(str::to_owned))
        .unwrap_or_default();
    let name = format!("{tag}.{edition}.{}", random_suffix());
    if !track::bundle_name_valid(&name) {
        return Err(fail1(format!("invalid bundle name {name}")));
    }
    fs::create_dir_all(layout.bundles())?;
    rename_dir(bundle, &layout.bundle(&name))?;
    let previous = state::selection(layout).map(|selection| selection.bundle);
    select(layout, &name, stamp, previous)?;
    Ok(name)
}

/// Rename a folder. On Windows a virus scanner can keep a new program in the
/// folder open for a short time after the smoke run, and the rename is then
/// denied. Try again for up to five seconds.
pub(crate) fn rename_dir(from: &Path, to: &Path) -> io::Result<()> {
    retry_denied(|| fs::rename(from, to))
}

/// Access denied, or a sharing violation (Windows error 32) of a file that another process holds open.
fn denied(error: &io::Error) -> bool {
    error.kind() == io::ErrorKind::PermissionDenied || error.raw_os_error() == Some(32)
}

/// Run a file operation again while Windows denies it, for up to five seconds.
pub(crate) fn retry_denied(mut operation: impl FnMut() -> io::Result<()>) -> io::Result<()> {
    let tries = if cfg!(windows) { 20 } else { 1 };
    let mut result = operation();
    for _ in 1..tries {
        match &result {
            Err(error) if denied(error) => {
                std::thread::sleep(std::time::Duration::from_millis(250));
                result = operation();
            }
            _ => break,
        }
    }
    result
}

pub(crate) fn select(
    layout: &Layout,
    name: &str,
    stamp: &Stamp,
    rollback: Option<String>,
) -> io::Result<()> {
    let record = Selection {
        stamp: stamp.clone(),
        bundle: name.to_owned(),
        rollback: rollback.filter(|previous| previous != name && layout.bundle(previous).is_dir()),
    };
    state::write_atomic(&layout.file(state::SELECTED), record.line().as_bytes())
}

fn prune_after_install(ctx: &Ctx, selected: &str) {
    for (old, pid) in prune(&ctx.layout) {
        if old != selected {
            ctx.say(&format!(
                "the running gateway (pid {pid}) still uses the bundle {old}. Restart it to use \
                 the new build. Run vis-agent gateway stop, then repeat your gateway start \
                 command or restart its service."
            ));
        }
    }
}

/// Remove bundles that are neither selected nor the rollback. A running gateway
/// reads its jail and runtimes from its bundle, so that bundle stays until the
/// gateway stops; a later install or update removes it.
fn prune(layout: &Layout) -> BTreeMap<String, u32> {
    let Some(selection) = state::selection(layout) else {
        return BTreeMap::new();
    };
    // A live gateway whose program cannot be read may use any bundle.
    let Some(running) = crate::running::bundles_in_use(layout) else {
        return BTreeMap::new();
    };
    let keep = [Some(selection.bundle), selection.rollback];
    for entry in fs::read_dir(layout.bundles())
        .into_iter()
        .flatten()
        .flatten()
    {
        let name = entry.file_name().to_string_lossy().into_owned();
        if name.starts_with('.')
            || running.contains_key(&name)
            || keep.iter().flatten().any(|kept| *kept == name)
        {
            continue;
        }
        let _ = fs::remove_dir_all(entry.path());
    }
    running
}

/// Replace the public command with the engine of the selected bundle.
///
/// On Windows a running executable cannot be overwritten, but it can be renamed:
/// the old file moves aside to `vis-agent.exe.old-*` and a later run removes it.
pub(crate) fn refresh_command(ctx: &Ctx) -> io::Result<()> {
    let Some(record) = Record::read(&ctx.layout)? else {
        return Ok(());
    };
    let Some(selection) = state::selection(&ctx.layout) else {
        return Ok(());
    };
    let engine = ctx
        .layout
        .bundle(&selection.bundle)
        .join(paths::engine_file());
    if fs::read(&record.command).ok() == Some(fs::read(&engine)?) {
        return Ok(());
    }
    replace_executable(&engine, &record.command)?;
    ctx.say(&format!(
        "updated the vis-agent command at {}",
        record.command.display()
    ));
    Ok(())
}

pub(crate) fn replace_executable(from: &Path, to: &Path) -> io::Result<()> {
    let dir = to
        .parent()
        .ok_or_else(|| fail1("the command has no folder"))?;
    fs::create_dir_all(dir)?;
    let name = to
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default();
    let temp = dir.join(format!(".{name}.{}.new", random_suffix()));
    fs::copy(from, &temp)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(&temp, fs::Permissions::from_mode(0o755))?;
    }
    if cfg!(windows) && to.exists() {
        // A virus scanner or a closing process can hold the command for a short
        // time without delete sharing. The rename then fails with error 32.
        let aside = dir.join(format!("{name}.old-{}", random_suffix()));
        if let Err(error) = retry_denied(|| fs::rename(to, &aside)) {
            let _ = fs::remove_file(&temp);
            return Err(fail1(format!("cannot replace {}: {error}", to.display())));
        }
        if let Err(error) = retry_denied(|| fs::rename(&temp, to)) {
            let _ = fs::rename(&aside, to);
            let _ = fs::remove_file(&temp);
            return Err(error);
        }
        let _ = fs::remove_file(&aside);
        return Ok(());
    }
    fs::rename(&temp, to).inspect_err(|_| {
        let _ = fs::remove_file(&temp);
    })
}

/// Remove `vis-agent.exe.old-*` files that a Windows self-update left. A file
/// that still runs cannot be removed and stays for the next run.
pub(crate) fn remove_old_commands(command: &Path) {
    let (Some(dir), Some(name)) = (command.parent(), command.file_name()) else {
        return;
    };
    let prefix = format!("{}.old-", name.to_string_lossy());
    for entry in fs::read_dir(dir).into_iter().flatten().flatten() {
        if entry.file_name().to_string_lossy().starts_with(&prefix) {
            let _ = fs::remove_file(entry.path());
        }
    }
}

/// Select the previous bundle again.
pub(crate) fn rollback(ctx: &Ctx) -> io::Result<Stamp> {
    let _lock = Lock::take(&ctx.layout)?;
    let selection =
        state::selection(&ctx.layout).ok_or_else(|| fail1("no Vis bundle is installed"))?;
    let previous = selection
        .rollback
        .clone()
        .filter(|name| ctx.layout.bundle(name).join(paths::engine_file()).is_file())
        .ok_or_else(|| fail1("No previous release to select."))?;
    let stamp = Stamp::parse(&fs::read_to_string(
        ctx.layout.bundle(&previous).join(paths::STAMP),
    )?)
    .ok_or_else(|| fail1("The previous release has an invalid build stamp."))?;
    let bundle = ctx.layout.bundle(&previous);
    if let Some(choice) = state::read_line(&bundle.join(CHOICE_FILE))
        && let Some(runtimes) = choice.split_whitespace().nth(2)
    {
        install_runtimes(ctx, &bundle, runtimes)?;
    }
    select(&ctx.layout, &previous, &stamp, Some(selection.bundle))?;
    refresh_command(ctx)?;
    state::write_atomic(
        &ctx.layout.file(state::TRACK),
        format!("{}\n", stamp.track).as_bytes(),
    )?;
    Ok(stamp)
}

#[cfg(test)]
mod tests {
    /// Only the archive with the name and the hash of the release replaces its download.
    #[test]
    fn handed_over_archive_is_the_one_of_the_release() {
        let dir = std::env::temp_dir().join(format!("vis-agent-handed-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        let (new, old) = ("vis-0.2.0-t.tar.gz", "vis-0.1.0-t.tar.gz");
        let file = dir.join(new);
        fs::write(&file, "archive").unwrap();
        let hash = sums::sha256_file(&file).unwrap();
        let sums = Sums::parse(&format!("{hash}  {new}\n{hash}  {old}\n"));
        assert!(handed_over(&sums, new, &file));
        assert!(!handed_over(&sums, old, &file), "another version");
        assert!(!handed_over(&sums, new, &dir.join("missing").join(new)));
        fs::write(&file, "changed").unwrap();
        assert!(!handed_over(&sums, new, &file), "other bytes");
        fs::remove_dir_all(dir).unwrap();
    }

    /// A file that another process holds open blocks the folder rename only for a while.
    #[cfg(windows)]
    #[test]
    fn rename_dir_waits_for_a_held_file() {
        use std::os::windows::fs::OpenOptionsExt;
        let root = std::env::temp_dir().join(format!("vis-agent-rename-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(root.join("from")).unwrap();
        fs::write(root.join("from/engine.exe"), "x").unwrap();
        // Share mode 0: like a scanner, nobody can delete or rename the file while it is open.
        let held = fs::OpenOptions::new()
            .read(true)
            .share_mode(0)
            .open(root.join("from/engine.exe"))
            .unwrap();
        assert!(fs::rename(root.join("from"), root.join("to")).is_err());
        let release = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(600));
            drop(held);
        });
        rename_dir(&root.join("from"), &root.join("to")).unwrap();
        release.join().unwrap();
        assert!(root.join("to/engine.exe").is_file());
        // The same wait applies to a folder removal, as uninstall does it.
        let held = fs::OpenOptions::new()
            .read(true)
            .share_mode(0)
            .open(root.join("to/engine.exe"))
            .unwrap();
        let release = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(600));
            drop(held);
        });
        retry_denied(|| fs::remove_dir_all(root.join("to"))).unwrap();
        release.join().unwrap();
        assert!(!root.join("to").exists());
        fs::remove_dir_all(root).unwrap();
    }

    /// A scanner that holds the command open delays a self-update, but does not fail it.
    #[cfg(windows)]
    #[test]
    fn replace_executable_waits_for_a_held_command() {
        use std::os::windows::fs::OpenOptionsExt;
        let root = std::env::temp_dir().join(format!("vis-agent-held-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(&root).unwrap();
        let (new, command) = (root.join("new.exe"), root.join("vis-agent.exe"));
        fs::write(&new, "new").unwrap();
        fs::write(&command, "old").unwrap();
        let held = fs::OpenOptions::new()
            .read(true)
            .share_mode(0)
            .open(&command)
            .unwrap();
        let release = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(600));
            drop(held);
        });
        replace_executable(&new, &command).unwrap();
        release.join().unwrap();
        assert_eq!(fs::read_to_string(&command).unwrap(), "new");
        fs::remove_dir_all(root).unwrap();
    }

    use super::*;
    use crate::archive::write::{Entry, tar, zstd};

    const COMMIT: &str = "0123456789abcdef0123456789abcdef01234567";

    fn manifest(files: &[(&str, &[u8])], version: &str, edition: &str, target: &str) -> String {
        let rows: Vec<serde_json::Value> = files
            .iter()
            .map(|(name, data)| {
                serde_json::json!({"file": name, "bytes": data.len(), "sha256": sums::sha256_reader(*data).unwrap()})
            })
            .collect();
        serde_json::json!({
            "target": target, "edition": edition, "version": version, "commit": COMMIT,
            "inference_stub": false, "runtimes": [], "unavailable_runtimes": [], "files": rows,
        })
        .to_string()
    }

    #[test]
    fn bundle_check_accepts_a_complete_bundle_and_refuses_changes() {
        let dir = std::env::temp_dir().join(format!("vis-agent-check-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let target = "x86_64-unknown-linux-gnu";
        let engine = paths::engine_file();
        let stamp = format!("0.2.0 {COMMIT} release 2026-12-07T00:00:00Z\n");
        let files: Vec<(&str, &[u8])> = vec![
            (engine.as_str(), b"engine"),
            (paths::STAMP, stamp.as_bytes()),
        ];
        let manifest = manifest(&files, "0.2.0", "vis", target);
        let mut entries: Vec<Entry<'_>> = files
            .iter()
            .map(|(name, data)| Entry {
                name,
                data,
                executable: true,
            })
            .collect();
        entries.push(Entry {
            name: paths::MANIFEST,
            data: manifest.as_bytes(),
            executable: false,
        });
        let packing = Packing::TarZstd;
        let archive_path = dir.join("a.tar.zst");
        fs::create_dir_all(&dir).unwrap();
        fs::write(&archive_path, zstd(&tar(&entries))).unwrap();
        let out = archive::extract(&archive_path, packing, &dir.join("b")).unwrap();
        let asset = format!("vis-0.2.0-{target}.tar.zst");
        let check = |target: &str, edition: &str| {
            check_bundle(&dir.join("b"), &out.files, target, edition, &asset, packing)
        };
        let checked = check(target, "vis").unwrap();
        assert_eq!(checked.tag().as_deref(), Some("v0.2.0"));
        check_tag(&checked, "v0.2.0").unwrap();
        assert!(check_tag(&checked, "v0.2.1").is_err());
        assert!(check(target, "other").is_err());
        assert!(check("aarch64-apple-darwin", "vis").is_err());
        fs::write(dir.join("b").join(&engine), b"changed").unwrap();
        assert!(check(target, "vis").is_err());
        fs::remove_dir_all(dir).unwrap();
    }

    /// User report: an install removed the bundle of the running gateway, and each
    /// session then failed with "Cannot start the confined session worker."
    #[cfg(unix)]
    #[test]
    fn prune_keeps_the_bundle_of_a_running_gateway() {
        if std::env::var_os("VIS_TEST_BUNDLE_CHILD").is_some() {
            let _ = io::stdin().read_exact(&mut [0]);
            return;
        }
        let dir = std::env::temp_dir().join(format!("vis-agent-running-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let layout = Layout::at(dir.clone());
        let stamp = Stamp::parse(&format!("0.1.0 {COMMIT} release now")).unwrap();
        for name in ["running", "b", "c"] {
            fs::create_dir_all(layout.bundle(name)).unwrap();
        }
        let program = layout.bundle("running").join("gateway");
        // macOS can kill a copy of /bin/sleep for an invalid code signature.
        fs::copy(std::env::current_exe().unwrap(), &program).unwrap();
        let mut gateway = Command::new(&program)
            .arg("prune_keeps_the_bundle_of_a_running_gateway")
            .env("VIS_TEST_BUNDLE_CHILD", "1")
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .spawn()
            .unwrap();
        let registry = dir.join("gateway/registry");
        fs::create_dir_all(&registry).unwrap();
        let entry = format!(
            r#"{{"pid":{},"port":7890,"db":"x","created_at":0}}"#,
            gateway.id()
        );
        fs::write(registry.join("key.boot.json"), &entry).unwrap();
        select(&layout, "b", &stamp, None).unwrap();
        select(&layout, "c", &stamp, Some("b".to_owned())).unwrap();
        assert!(prune(&layout).contains_key("running"));
        fs::rename(registry.join("key.boot.json"), registry.join("key.json")).unwrap();
        prune(&layout);
        let kept = layout.bundle("running").exists();
        let _ = gateway.kill();
        let _ = gateway.wait();
        assert!(kept, "the bundle of the running gateway was removed");
        prune(&layout);
        assert!(!layout.bundle("running").exists());
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn rollback_and_prune_keep_two_bundles() {
        let dir = std::env::temp_dir().join(format!("vis-agent-prune-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let layout = Layout::at(dir.clone());
        let stamp = Stamp::parse(&format!("0.1.0 {COMMIT} release now")).unwrap();
        for name in ["a", "b", "c"] {
            fs::create_dir_all(layout.bundle(name)).unwrap();
            fs::write(layout.bundle(name).join(paths::engine_file()), name).unwrap();
            fs::write(layout.bundle(name).join(paths::STAMP), stamp.line()).unwrap();
        }
        select(&layout, "b", &stamp, None).unwrap();
        select(&layout, "c", &stamp, Some("b".to_owned())).unwrap();
        prune(&layout);
        assert!(!layout.bundle("a").exists());
        assert!(layout.bundle("b").exists() && layout.bundle("c").exists());
        let ctx = Ctx {
            env: crate::paths::Env::fixed(&[]),
            layout: layout.clone(),
            edition: "vis",
        };
        rollback(&ctx).unwrap();
        let selection = state::selection(&layout).unwrap();
        assert_eq!(selection.bundle, "b");
        assert_eq!(selection.rollback.as_deref(), Some("c"));
        assert_eq!(state::track(&layout), Some(Track::Release));
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn replace_executable_moves_the_old_file_aside_on_windows_only() {
        let dir = std::env::temp_dir().join(format!("vis-agent-replace-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("new"), b"new").unwrap();
        let command = dir.join(paths::command_file());
        fs::write(&command, b"old").unwrap();
        replace_executable(&dir.join("new"), &command).unwrap();
        assert_eq!(fs::read(&command).unwrap(), b"new");
        remove_old_commands(&command);
        let left: Vec<_> = fs::read_dir(&dir)
            .unwrap()
            .flatten()
            .map(|e| e.file_name())
            .collect();
        assert_eq!(left.len(), 2, "{left:?}");
        fs::remove_dir_all(dir).unwrap();
    }
}
