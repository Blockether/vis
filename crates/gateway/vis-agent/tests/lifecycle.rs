//! Install, update (with self-update), roll back and uninstall from a
//! local release folder, in a temporary home. No network, no real gateway.
//!
//! The fake releases contain `tests/launcher` as the engine, with a marker appended,
//! so each version is a different file that still runs.
#[path = "../../../../tools/testenv/workspace.rs"]
mod workspace;

use std::{
    env, fs,
    path::{Path, PathBuf},
    process::{Command, Output, Stdio},
    sync::LazyLock,
    thread,
};

const COMMIT_A: &str = "1111111111111111111111111111111111111111";
const COMMIT_B: &str = "2222222222222222222222222222222222222222";
const COMMIT_BETA: &str = "abcdef0123456789abcdef0123456789abcdef01";

fn target() -> &'static str {
    if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
        "aarch64-apple-darwin"
    } else if cfg!(all(target_os = "linux", target_arch = "aarch64")) {
        "aarch64-unknown-linux-gnu"
    } else if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        "x86_64-unknown-linux-gnu"
    } else if cfg!(all(windows, target_arch = "aarch64")) {
        "aarch64-pc-windows-msvc"
    } else {
        "x86_64-pc-windows-msvc"
    }
}

fn exe(name: &str) -> String {
    format!("{name}{}", env::consts::EXE_SUFFIX)
}

fn sha256(path: &Path) -> String {
    let digest = ring::digest::digest(&ring::digest::SHA256, &fs::read(path).unwrap());
    digest
        .as_ref()
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect()
}

/// The launcher without debug data where `strip` exists. The tests pack, hash and start it
/// many times.
fn launcher() -> &'static [u8] {
    static BYTES: LazyLock<Vec<u8>> = LazyLock::new(|| {
        let full = env!("CARGO_BIN_EXE_vis-agent-launcher");
        let small = env::temp_dir().join(format!("vis-agent-small-{}", std::process::id()));
        let strip = Command::new("strip")
            .arg("-o")
            .arg(&small)
            .arg(full)
            .output();
        let is_small = strip.is_ok_and(|output| output.status.success());
        let bytes = fs::read(if is_small { &small } else { Path::new(full) });
        let _ = fs::remove_file(small);
        bytes.unwrap()
    });
    &BYTES
}

/// One engine version: the launcher with a marker at the end.
fn engine(marker: &str) -> Vec<u8> {
    let mut bytes = launcher().to_vec();
    bytes.extend(format!("\nVIS-TEST-MARKER {marker}\n").as_bytes());
    bytes
}

fn demo_descriptor(version: &str, format: u64) -> Vec<u8> {
    let fixtures: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/runtime-package.json"
    ))
    .unwrap();
    let mut d = fixtures["valid"]["Session role only"]["value"].clone();
    d["id"] = "demo".into();
    d["version"] = version.into();
    d["descriptor_version"] = serde_json::json!(3);
    d.as_object_mut().unwrap().remove("protocol_version");
    d["protocols"] = serde_json::json!({"session": 2});
    d["session"]["state"] =
        serde_json::json!({"format_id": "demo-state", "format_version": format});
    serde_json::to_vec(&d).unwrap()
}

/// Build the release folder `<tag>` with the archive and its SHA256SUMS in `root/built`.
fn build_release(root: &Path, tag: &str, version: &str, commit: &str, track: &str) -> PathBuf {
    let stage = root.join("stage").join(tag);
    let _ = fs::remove_dir_all(&stage);
    fs::create_dir_all(stage.join("runtimes/demo/1.0.0")).unwrap();
    let mut files: Vec<(String, Vec<u8>, bool)> = vec![
        (exe("vis-agent-native"), engine(version), true),
        (
            "vis-agent-native.build".to_owned(),
            format!("{version} {commit} {track} 2026-12-07T00:00:00Z\n").into_bytes(),
            false,
        ),
        ("LICENSE".to_owned(), b"Apache-2.0\n".to_vec(), false),
        (
            "runtimes/demo/1.0.0/vis-runtime.json".to_owned(),
            demo_descriptor("1.0.0", 1),
            false,
        ),
        ("runtimes/demo/1.0.0/bin/toy".to_owned(), Vec::new(), true),
        (
            format!("runtimes/demo/1.0.0/{}/file.txt", "deep".repeat(30)),
            b"long name".to_vec(),
            false,
        ),
    ];
    let mut rows = Vec::new();
    for (name, data, executable) in &files {
        let path = stage.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(&path, data).unwrap();
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = if *executable { 0o755 } else { 0o644 };
            fs::set_permissions(&path, fs::Permissions::from_mode(mode)).unwrap();
        }
        #[cfg(not(unix))]
        let _ = executable;
        rows.push(format!(
            r#"{{"file":"{name}","bytes":{},"sha256":"{}"}}"#,
            data.len(),
            sha256(&path)
        ));
    }
    let manifest = format!(
        r#"{{"target":"{}","edition":"vis","version":"{version}","commit":"{commit}","inference_stub":false,"runtimes":[],"unavailable_runtimes":[],"files":[{}]}}"#,
        target(),
        rows.join(",")
    );
    fs::write(stage.join("manifest.json"), manifest).unwrap();
    files.push(("manifest.json".to_owned(), Vec::new(), false));
    let out = root.join("built").join(tag);
    fs::create_dir_all(&out).unwrap();
    // The install script reads the first archive, and the program downloads the small one.
    let name = format!("vis-{version}-{}", target());
    let asset = format!("{name}.{}", if cfg!(windows) { "zip" } else { "tar.gz" });
    let small = format!("{name}.tar.zst");
    let mut tar = Command::new("tar");
    if cfg!(windows) {
        tar.args(["-a", "-c", "-f"]).arg(out.join(&asset));
    } else {
        tar.args(["-c", "-f", "-"]).stdout(Stdio::piped());
    }
    // macOS tar adds AppleDouble files for extended attributes without this.
    tar.env("COPYFILE_DISABLE", "1");
    tar.arg("-C").arg(&stage);
    for (name, _, _) in &files {
        tar.arg(name);
    }
    let mut tar = tar.spawn().unwrap();
    if !cfg!(windows) {
        // The fastest gzip level: the archive holds large debug binaries.
        let gzip = Command::new("gzip")
            .arg("-1")
            .stdin(tar.stdout.take().unwrap())
            .stdout(fs::File::create(out.join(&asset)).unwrap())
            .status()
            .unwrap();
        assert!(gzip.success());
    }
    assert!(tar.wait().unwrap().success());
    let mut assets = vec![asset];
    // An older release has no small archive.
    if version != "0.1.0" {
        let mut tar = Command::new("tar");
        tar.env("COPYFILE_DISABLE", "1").arg("-C").arg(&stage);
        tar.args(["-c", "-f", "-"])
            .args(files.iter().map(|(name, _, _)| name));
        let tar = tar.stderr(Stdio::inherit()).output().unwrap();
        assert!(tar.status.success());
        let frame = vis_codec::compression::compress(&tar.stdout).unwrap();
        fs::write(out.join(&small), frame).unwrap();
        assets.push(small);
    }
    // install.sh downloads this binary alone when the system has no tar.
    let standalone = exe(&format!("vis-agent-{}", target()));
    fs::write(out.join(&standalone), engine(version)).unwrap();
    assets.push(standalone);
    let sums = assets
        .iter()
        .map(|name| format!("{}  {name}\n", sha256(&out.join(name))));
    fs::write(out.join("SHA256SUMS"), sums.collect::<String>()).unwrap();
    out
}

struct World {
    root: PathBuf,
    releases: PathBuf,
}

impl World {
    fn new(name: &str) -> Self {
        sweep_old_worlds();
        let root = env::temp_dir().join(format!("vis-agent-life-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(root.join("home")).unwrap();
        fs::create_dir_all(root.join("local")).unwrap();
        let releases = root.join("releases");
        fs::create_dir_all(releases.join("installer")).unwrap();
        Self { root, releases }
    }

    fn home(&self) -> PathBuf {
        self.root.join("home")
    }

    fn vis_home(&self) -> PathBuf {
        if cfg!(windows) {
            self.root.join("local").join("Vis")
        } else {
            self.home().join(".vis")
        }
    }

    fn bin(&self) -> PathBuf {
        if cfg!(windows) {
            self.vis_home().join("bin")
        } else {
            self.home().join(".local").join("bin")
        }
    }

    fn command(&self) -> PathBuf {
        self.bin().join(exe("vis-agent"))
    }

    fn run(&self, program: &Path, args: &[&str]) -> Output {
        self.run_with(program, args, &[])
    }

    fn run_with(&self, program: &Path, args: &[&str], extra: &[(&str, &Path)]) -> Output {
        let mut command = Command::new(program);
        command.envs(extra.iter().copied());
        command
            .args(args)
            .env("HOME", self.home())
            .env("USERPROFILE", self.home())
            .env("LOCALAPPDATA", self.root.join("local"))
            .env("VIS_AGENT_RELEASES", &self.releases)
            .env("VIS_DESKTOP_RELEASES", self.root.join("desktop-releases"))
            .env("VIS_APPLICATIONS_DIR", self.root.join("apps"))
            .env("SHELL", "/bin/bash")
            .env_remove("VIS_HOME")
            .env_remove("VIS_INSTALL_DIR")
            .env_remove("VIS_GATEWAY_URL")
            .env_remove("VIS_DB_PATH")
            .env_remove("VIS_REPO_SLUG")
            .env_remove("ZDOTDIR")
            .env_remove("XDG_DATA_HOME")
            .env_remove("XDG_CONFIG_HOME")
            // Windows PowerShell must not load the PowerShell 7 modules of the CI shell.
            .env_remove("PSModulePath");
        let output = command.output().unwrap();
        eprintln!(
            "$ {} {}\n{}{}",
            program.display(),
            args.join(" "),
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        output
    }

    fn ok(&self, program: &Path, args: &[&str]) -> String {
        let output = self.run(program, args);
        assert!(output.status.success(), "{args:?} failed");
        format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        )
    }

    /// Publish a release folder `<tag>` with the archive and its SHA256SUMS.
    fn release(&self, tag: &str, version: &str, commit: &str, track: &str) {
        self.publish(build_release(&self.root, tag, version, commit, track));
    }

    /// Build a release in a thread while the test goes on. `publish` the result.
    fn build_later(
        &self,
        tag: &str,
        version: &str,
        commit: &'static str,
        track: &str,
    ) -> thread::JoinHandle<PathBuf> {
        let (root, tag, version, track) = (
            self.root.clone(),
            tag.to_owned(),
            version.to_owned(),
            track.to_owned(),
        );
        thread::spawn(move || build_release(&root, &tag, &version, commit, &track))
    }

    /// Move a built release folder into the release folder.
    fn publish(&self, built: PathBuf) {
        fs::rename(&built, self.releases.join(built.file_name().unwrap())).unwrap();
    }

    fn selected(&self) -> String {
        fs::read_to_string(self.vis_home().join("install/selected")).unwrap()
    }

    fn command_marker(&self) -> String {
        let bytes = fs::read(self.command()).unwrap();
        let text = String::from_utf8_lossy(&bytes[bytes.len().saturating_sub(64)..]).into_owned();
        text.rsplit("VIS-TEST-MARKER ")
            .next()
            .unwrap()
            .trim()
            .to_owned()
    }
}

/// Remove the worlds of runs that were stopped a day ago or more. `Drop` cannot run then.
fn sweep_old_worlds() {
    let day = std::time::Duration::from_secs(24 * 60 * 60);
    let Ok(entries) = fs::read_dir(env::temp_dir()) else {
        return;
    };
    for entry in entries.flatten() {
        let old = entry
            .metadata()
            .and_then(|meta| meta.modified())
            .is_ok_and(|time| time.elapsed().is_ok_and(|age| age > day));
        if old
            && entry
                .file_name()
                .to_string_lossy()
                .starts_with("vis-agent-life-")
        {
            let _ = fs::remove_dir_all(entry.path());
        }
    }
}

impl Drop for World {
    fn drop(&mut self) {
        // Each world holds several copies of a large debug binary.
        let _ = fs::remove_dir_all(&self.root);
    }
}

#[test]
fn install_update_rollback_uninstall() {
    let world = World::new("main");
    let bootstrap = PathBuf::from(env!("CARGO_BIN_EXE_vis-agent-launcher"));
    // Build the later releases while the test runs. Each one appears at its step.
    let beta = format!("beta-{COMMIT_BETA}");
    let v020 = world.build_later("v0.2.0", "0.2.0", COMMIT_B, "release");
    let v030 = world.build_later("v0.3.0", "0.3.0", COMMIT_A, "release");
    let beta_release = world.build_later(&beta, "0.2.1-beta.1", COMMIT_BETA, "beta");
    world.release("v0.1.0", "0.1.0", COMMIT_A, "release");
    fs::write(world.releases.join("latest"), "v0.1.0\n").unwrap();

    let profile = world.home().join(if cfg!(target_os = "macos") {
        ".bash_profile"
    } else {
        ".bashrc"
    });
    if cfg!(unix) {
        fs::write(&profile, "export EDITOR=vi\n").unwrap();
    }

    let mut install = vec!["install", "--components", "none"];
    let user_path = env::var_os("VIS_AGENT_TEST_USER_PATH").is_some();
    if cfg!(windows) && !user_path {
        install.push("--no-modify-path");
    }
    let text = world.ok(&bootstrap, &install);
    assert!(text.contains("verified vis-0.1.0"), "{text}");
    assert!(world.command().is_file());
    let bash_completion = world
        .home()
        .join(".local/share/bash-completion/completions/vis-agent");
    if cfg!(unix) {
        assert!(
            fs::read_to_string(&bash_completion).is_ok_and(|t| t.contains("__complete")),
            "{text}"
        );
    }
    assert_eq!(world.command_marker(), "0.1.0");
    assert!(
        world
            .selected()
            .starts_with(&format!("0.1.0 {COMMIT_A} release"))
    );
    assert_eq!(
        fs::read_to_string(world.vis_home().join("install/track")).unwrap(),
        "release\n"
    );
    assert!(
        world
            .vis_home()
            .join("runtimes/demo/1.0.0/vis-runtime.json")
            .is_file()
    );

    let text = world.ok(&world.command(), &["update", "--list"]);
    assert!(text.contains("installed vis 0.1.0"), "{text}");
    assert!(text.contains("v0.1.0  (installed)"), "{text}");

    let store = world.vis_home().join("runtimes/demo");
    for (version, format) in [("0.8.0", 1), ("0.9.0", 2)] {
        let path = store.join(version);
        fs::create_dir_all(path.join("bin")).unwrap();
        fs::write(path.join("bin/toy"), []).unwrap();
        fs::write(
            path.join("vis-runtime.json"),
            demo_descriptor(version, format),
        )
        .unwrap();
    }
    world.publish(v020.join().unwrap());
    fs::write(world.releases.join("latest"), "v0.2.0\n").unwrap();
    let update = world.ok(&world.command(), &["update"]);
    let small = format!("downloading vis-0.2.0-{}.tar.zst", target());
    assert!(update.contains(&small), "{update}");
    assert!(store.join("0.8.0").is_dir(), "{update}");
    assert!(store.join("0.9.0").is_dir(), "{update}");
    assert_eq!(world.command_marker(), "0.2.0");
    let selected = world.selected();
    assert!(
        selected.starts_with(&format!("0.2.0 {COMMIT_B} release")),
        "{selected}"
    );
    assert!(selected.contains(" rollback=v0.1.0."), "{selected}");
    let text = world.ok(&world.command(), &["update"]);
    assert!(text.contains("already up to date"), "{text}");

    // A damaged archive changes nothing.
    world.publish(v030.join().unwrap());
    let sums = world.releases.join("v0.3.0/SHA256SUMS");
    let text = fs::read_to_string(&sums).unwrap();
    let wrong = text
        .lines()
        .map(|line| format!("{}{}\n", "0".repeat(64), &line[64..]));
    fs::write(&sums, wrong.collect::<String>()).unwrap();
    let output = world.run(&world.command(), &["update", "v0.3.0"]);
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("checksum mismatch"));
    assert!(world.selected().starts_with("0.2.0 "));
    let output = world.run(&world.command(), &["update", "v9.9.9"]);
    assert!(String::from_utf8_lossy(&output.stderr).contains("has no published release v9.9.9"));

    // Update to an older release, to the beta by its commit prefix, and back.
    world.ok(&world.command(), &["update", "v0.1.0"]);
    assert_eq!(world.command_marker(), "0.1.0");
    world.publish(beta_release.join().unwrap());
    fs::write(
        world.releases.join("installer/native-beta"),
        format!("{beta}\n"),
    )
    .unwrap();
    world.ok(&world.command(), &["update", "abcdef0"]);
    assert_eq!(world.command_marker(), "0.2.1-beta.1");
    assert_eq!(
        fs::read_to_string(world.vis_home().join("install/track")).unwrap(),
        "beta\n"
    );
    world.ok(
        &world.command(),
        &["update", "release", "--components", "none"],
    );
    assert_eq!(world.command_marker(), "0.2.0");
    // Older desktop apps still pass --track, which the help leaves out.
    let text = world.ok(&world.command(), &["update", "--track", "release"]);
    assert!(text.contains("already up to date"), "{text}");

    world.ok(&world.command(), &["rollback"]);
    assert_eq!(world.command_marker(), "0.2.1-beta.1");
    assert_eq!(
        fs::read_to_string(world.vis_home().join("install/track")).unwrap(),
        "beta\n"
    );
    let bundles = fs::read_dir(world.vis_home().join("install/bundles"))
        .unwrap()
        .count();
    assert_eq!(bundles, 2, "only the selected bundle and its rollback stay");

    // Uninstall removes what the installation made, and nothing else.
    fs::write(world.home().join("keep.txt"), "mine").unwrap();
    let text = world.ok(&world.command(), &["uninstall", "--dry-run"]);
    assert!(text.contains("dry run"), "{text}");
    assert!(world.command().exists());
    let output = world.run(&world.command(), &["uninstall"]);
    assert!(!output.status.success(), "no terminal and no --yes");
    // A missing temporary folder acts as one on another volume: on Windows the
    // running command then stays in VIS_HOME, and a helper removes both later.
    let missing = world.root.join("no-temp");
    let output = world.run_with(
        &world.command(),
        &["uninstall", "--yes"],
        &[("TMP", &missing), ("TEMP", &missing)],
    );
    assert!(output.status.success(), "uninstall failed");
    assert!(!world.command().exists());
    // Only the Windows helper works on after the command, and it tells nobody.
    #[cfg(windows)]
    for _ in 0..240 {
        if !world.vis_home().exists() {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(250));
    }
    assert!(!world.vis_home().exists());
    assert!(world.home().join("keep.txt").exists());
    if cfg!(unix) {
        assert_eq!(fs::read_to_string(&profile).unwrap(), "export EDITOR=vi\n");
        assert!(!bash_completion.exists());
    }
}

#[test]
fn keep_data_uninstall_and_a_fresh_path_entry() {
    let world = World::new("keep");
    let bootstrap = PathBuf::from(env!("CARGO_BIN_EXE_vis-agent-launcher"));
    world.release("v0.1.0", "0.1.0", COMMIT_A, "release");
    fs::write(world.releases.join("latest"), "v0.1.0\n").unwrap();
    let _ = bootstrap;
    // The bootstrap script downloads and checks one archive, then runs `install` from it.
    let script = workspace::current_workspace().unwrap();
    let mut install = vec!["--runtimes", "none"];
    if cfg!(windows) && env::var_os("VIS_AGENT_TEST_USER_PATH").is_none() {
        install.push("--no-modify-path");
    }
    let (shell, mut args) = if cfg!(windows) {
        let script = script.join("install.ps1");
        (
            PathBuf::from("powershell"),
            vec![
                "-NoProfile".to_owned(),
                "-ExecutionPolicy".to_owned(),
                "Bypass".to_owned(),
                "-File".to_owned(),
                script.to_string_lossy().into_owned(),
            ],
        )
    } else {
        (
            PathBuf::from("sh"),
            vec![script.join("install.sh").to_string_lossy().into_owned()],
        )
    };
    args.extend(install.iter().map(|arg| (*arg).to_owned()));
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let release = world.releases.join("v0.1.0");
    fs::remove_file(release.join(exe(&format!("vis-agent-{}", target())))).unwrap();
    let text = world.ok(&shell, &args);
    assert!(text.contains("installed"), "{text}");
    assert!(!text.contains("downloading vis-"), "{text}");
    // A changed archive is refused before its program runs.
    let extension = if cfg!(windows) { "zip" } else { "tar.gz" };
    let archive = release.join(format!("vis-0.1.0-{}.{extension}", target()));
    let good = fs::read(&archive).unwrap();
    fs::write(&archive, b"changed").unwrap();
    let output = world.run(&shell, &args);
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("checksum mismatch"));
    fs::write(&archive, good).unwrap();
    assert!(!world.vis_home().join("runtimes").exists());
    let profile = world.home().join(if cfg!(target_os = "macos") {
        ".bash_profile"
    } else {
        ".bashrc"
    });
    if cfg!(unix) {
        let text = fs::read_to_string(&profile).unwrap();
        assert!(
            text.starts_with("\n# Vis Agent command\nexport PATH=\"$HOME/.local/bin:$PATH\"\n")
        );
        assert!(text.contains("# >>> Vis Agent completion >>>"));
        assert!(text.contains("bash-completion/completions/vis-agent"));
    }
    fs::write(world.vis_home().join("config.edn"), "{}").unwrap();
    world.ok(&world.command(), &["uninstall", "--yes", "--keep-data"]);
    assert!(!world.command().exists());
    // The running command moves to the temporary folder, not beside itself in VIS_HOME.
    let beside = fs::read_dir(world.command().parent().unwrap())
        .map(|entries| entries.flatten().count())
        .unwrap_or(0);
    assert_eq!(beside, 0, "the command folder must be empty");
    assert!(!world.vis_home().join("install").exists());
    assert!(world.vis_home().join("config.edn").exists());
    if cfg!(unix) {
        assert_eq!(fs::read_to_string(&profile).unwrap(), "");
    }
}

/// Without tar, install.sh gets the program alone, and the program downloads the archive.
/// With tar, a version that is not the newest one is downloaded by the program too.
#[cfg(unix)]
#[test]
fn install_sh_leaves_the_archive_to_the_program() {
    let world = World::new("no-tar");
    let newest = world.build_later("v0.2.0", "0.2.0", COMMIT_B, "release");
    world.release("v0.1.0", "0.1.0", COMMIT_A, "release");
    world.publish(newest.join().unwrap());
    fs::write(world.releases.join("latest"), "v0.2.0\n").unwrap();
    let script = workspace::current_workspace().unwrap().join("install.sh");
    let script = script.to_string_lossy();
    let sh = Path::new("/bin/sh");
    let args = [&*script, "--runtimes", "none", "--no-modify-path"];
    let text = world.ok(sh, &[&args[..], &["--version", "v0.1.0"]].concat());
    assert!(text.contains("downloading vis-0.1.0"), "{text}");
    assert_eq!(world.command_marker(), "0.1.0");
    let tools = world.root.join("tools");
    fs::create_dir_all(&tools).unwrap();
    let path = env::var_os("PATH").unwrap();
    for name in [
        "awk",
        "cat",
        "chmod",
        "cp",
        "mktemp",
        "mv",
        "perl",
        "rm",
        "sha256sum",
        "shasum",
        "uname",
    ] {
        let found = env::split_paths(&path).map(|dir| dir.join(name));
        if let Some(program) = found.into_iter().find(|file| file.is_file()) {
            std::os::unix::fs::symlink(program, tools.join(name)).unwrap();
        }
    }
    let output = world.run_with(sh, &args, &[("PATH", &tools)]);
    let text = String::from_utf8_lossy(&output.stdout);
    assert!(output.status.success(), "{text}");
    assert!(text.contains("downloading vis-0.2.0"), "{text}");
    assert_eq!(world.command_marker(), "0.2.0");
}

/// Run install.sh as if on a Mac with an x86_64 `uname -m`. `arm64` is what
/// `sysctl -n hw.optional.arm64` prints: 1 under Rosetta, 0 on an Intel Mac.
#[cfg(unix)]
fn install_sh_on_x86_64_mac(world: &World, arm64: &str) -> Output {
    let fake = world.root.join("fake-bin");
    fs::create_dir_all(&fake).unwrap();
    let tools = [
        (
            "uname",
            "case \"$1\" in -s) echo Darwin ;; -m) echo x86_64 ;; esac\n".to_owned(),
        ),
        ("sysctl", format!("echo {arm64}\n")),
    ];
    for (name, body) in tools {
        // A child process writes the program. A process that another test starts now would
        // keep it open for writing, and Linux then does not run it.
        let text = format!("#!/bin/sh\n{body}");
        let written = Command::new("sh")
            .args([
                "-c",
                r#"printf %s "$1" > "$2" && chmod 755 "$2""#,
                "sh",
                &text,
            ])
            .arg(fake.join(name))
            .status()
            .unwrap();
        assert!(written.success());
    }
    let path = format!(
        "{}:{}",
        fake.display(),
        env::var("PATH").unwrap_or_default()
    );
    let script = workspace::current_workspace().unwrap().join("install.sh");
    Command::new("sh")
        .arg(script)
        .env("PATH", path)
        .env("VIS_AGENT_RELEASES", &world.releases)
        .output()
        .unwrap()
}

#[cfg(unix)]
#[test]
fn install_sh_refuses_an_intel_mac() {
    let world = World::new("intel");
    let output = install_sh_on_x86_64_mac(&world, "0");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "{stderr}");
    assert!(
        stderr.contains("Intel Macs are not supported; Vis needs Apple Silicon"),
        "{stderr}"
    );
    // Under Rosetta, the Mac is Apple silicon: the script goes on to the release.
    let output = install_sh_on_x86_64_mac(&world, "1");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!stderr.contains("Intel Macs"), "{stderr}");
    assert!(stderr.contains("no latest release"), "{stderr}");
}

/// The dev track builds `main` with Cargo. A local Git repository with a small
/// `vis-agent` package stands in for the gateway source.
#[test]
fn dev_track_builds_from_source() {
    let world = World::new("dev");
    let bootstrap = PathBuf::from(env!("CARGO_BIN_EXE_vis-agent-launcher"));
    world.release("v0.1.0", "0.1.0", COMMIT_A, "release");
    fs::write(world.releases.join("latest"), "v0.1.0\n").unwrap();
    world.ok(
        &bootstrap,
        &["install", "--no-modify-path", "--components", "none"],
    );

    let repo = world.root.join("gateway-src");
    fs::create_dir_all(repo.join("src")).unwrap();
    fs::write(
        repo.join("Cargo.toml"),
        "[package]\nname = \"vis-agent\"\nversion = \"0.0.1\"\nedition = \"2024\"\n\n[workspace]\n",
    )
    .unwrap();
    fs::write(
        repo.join("src/main.rs"),
        "fn main() { if std::env::args().nth(1).as_deref() == Some(\"--version\") { println!(\"vis-agent dev\"); } }\n",
    )
    .unwrap();
    let git = |args: &[&str]| {
        let status = Command::new("git")
            .arg("-C")
            .arg(&repo)
            .args(["-c", "user.name=t", "-c", "user.email=t@example.invalid"])
            .args(args)
            .status()
            .unwrap();
        assert!(status.success(), "git {args:?}");
    };
    git(&["init", "-q", "-b", "main"]);
    assert!(
        Command::new("cargo")
            .arg("generate-lockfile")
            .current_dir(&repo)
            .status()
            .unwrap()
            .success()
    );
    fs::create_dir_all(repo.join("contract/schema")).unwrap();
    fs::write(
        repo.join("contract/schema/gateway.json"),
        r#"{"$defs":{"handshake":{"properties":{"protocol":{"const":24},
            "min_client":{"const":24},"min_gateway":{"const":24}}}}}"#,
    )
    .unwrap();
    git(&[
        "add",
        "Cargo.toml",
        "Cargo.lock",
        "src/main.rs",
        "contract/schema/gateway.json",
    ]);
    git(&["commit", "-q", "-m", "fake gateway"]);

    let url = format!("file://{}", repo.to_string_lossy().replace('\\', "/"));
    let url = if cfg!(windows) {
        url.replacen("file://", "file:///", 1)
    } else {
        url
    };
    let dev = |args: &[&str]| {
        let mut command = Command::new(&bootstrap);
        command
            .args(args)
            .env("HOME", world.home())
            .env("USERPROFILE", world.home())
            .env("LOCALAPPDATA", world.root.join("local"))
            .env("VIS_GATEWAY_REPO_URL", &url)
            .env("VIS_BUILD_JOBS", "2")
            .env_remove("VIS_HOME")
            .env_remove("CARGO_TARGET_DIR");
        let output = command.output().unwrap();
        let text = format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        eprintln!("{text}");
        (output.status.success(), text)
    };
    let (ok, text) = dev(&["update", "dev"]);
    assert!(ok, "{text}");
    let selected = world.selected();
    assert!(selected.contains(" dev @"), "{selected}");
    assert!(selected.contains(" rollback=v0.1.0."), "{selected}");
    let bundle = selected.split("bundle=").nth(1).unwrap().trim().to_owned();
    // The dev bundle keeps the resources of the release bundle.
    let bundle = world.vis_home().join("install/bundles").join(bundle);
    assert!(bundle.join("LICENSE").is_file());
    assert!(world.vis_home().join("install/src/.git").is_dir());
    assert_eq!(
        fs::read_to_string(world.vis_home().join("install/track")).unwrap(),
        "dev\n"
    );
    // The command is now the dev build; the bootstrap switches back.
    world.ok(&bootstrap, &["rollback"]);
    assert_eq!(world.command_marker(), "0.1.0");

    let (ok, text) = dev(&["update", "dev"]);
    assert!(ok, "{text}");
}

/// The asset platform of this computer, as the Vis releases name it.
#[cfg(unix)]
fn desktop_platform() -> (&'static str, &'static str) {
    if cfg!(target_os = "macos") {
        ("macos-universal", "dmg")
    } else if cfg!(target_arch = "aarch64") {
        ("linux-arm64", "AppImage")
    } else {
        ("linux-x64", "AppImage")
    }
}

/// Build a fake desktop release `v<version>` of the Vis repository in `root/built`.
#[cfg(unix)]
fn build_desktop(root: &Path, version: &str) -> PathBuf {
    use std::os::unix::fs::PermissionsExt;
    let (platform, extension) = desktop_platform();
    let out = root.join("built/desktop").join(format!("v{version}"));
    fs::create_dir_all(&out).unwrap();
    let asset = out.join(format!("vis-companion-{version}-{platform}.{extension}"));
    // The app writes its arguments to VIS_TEST_MARKER and stops.
    let script = format!("#!/bin/sh\necho \"desktop {version} $*\" > \"$VIS_TEST_MARKER\"\n");
    if extension == "dmg" {
        let stage = root.join("stage").join(format!("desktop-{version}"));
        let macos = stage.join("Vis.app/Contents/MacOS");
        fs::create_dir_all(&macos).unwrap();
        fs::write(macos.join("pake-vis"), &script).unwrap();
        fs::set_permissions(macos.join("pake-vis"), fs::Permissions::from_mode(0o755)).unwrap();
        fs::write(
            stage.join("Vis.app/Contents/Info.plist"),
            "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<plist version=\"1.0\"><dict>\
             <key>CFBundleIdentifier</key><string>com.blockether.viscompanion.desktop</string>\
             <key>CFBundleExecutable</key><string>pake-vis</string></dict></plist>\n",
        )
        .unwrap();
        // `create` alone would mount a volume first: five seconds, not one.
        let volume = root.join("stage").join(format!("desktop-{version}.dmg"));
        let status = Command::new("hdiutil")
            .args([
                "makehybrid",
                "-quiet",
                "-hfs",
                "-default-volume-name",
                "Vis",
            ])
            .arg("-o")
            .arg(&volume)
            .arg(&stage)
            .status()
            .unwrap();
        assert!(status.success());
        let status = Command::new("hdiutil")
            .args(["convert", "-quiet", "-format", "UDZO", "-o"])
            .arg(&asset)
            .arg(&volume)
            .status()
            .unwrap();
        assert!(status.success());
    } else {
        fs::write(&asset, &script).unwrap();
    }
    let name = asset.file_name().unwrap().to_string_lossy().into_owned();
    fs::write(
        out.join("SHA256SUMS"),
        format!("{}  {name}\n", sha256(&asset)),
    )
    .unwrap();
    out
}

#[cfg(unix)]
impl World {
    fn publish_desktop(&self, built: &Path) {
        let tag = built.file_name().unwrap().to_string_lossy().into_owned();
        let releases = self.root.join("desktop-releases");
        fs::create_dir_all(&releases).unwrap();
        fs::rename(built, releases.join(&tag)).unwrap();
        fs::write(releases.join("latest"), format!("{tag}\n")).unwrap();
    }

    fn desktop_dir(&self) -> PathBuf {
        self.vis_home()
            .join("install/desktop")
            .join(desktop_platform().0)
    }

    fn desktop_current(&self) -> String {
        fs::read_to_string(self.desktop_dir().join("current"))
            .unwrap()
            .trim()
            .to_owned()
    }
}

/// The desktop component: install with the engine, refresh on update, refuse a bad
/// checksum, open the app, and uninstall the Applications copy.
#[cfg(unix)]
#[test]
fn desktop_component_installs_updates_and_opens() {
    let world = World::new("desktop");
    let bootstrap = PathBuf::from(env!("CARGO_BIN_EXE_vis-agent-launcher"));
    world.release("v0.1.0", "0.1.0", COMMIT_A, "release");
    fs::write(world.releases.join("latest"), "v0.1.0\n").unwrap();
    fs::create_dir_all(world.root.join("apps")).unwrap();
    world.publish_desktop(&build_desktop(&world.root, "0.9.1"));
    let text = world.ok(
        &bootstrap,
        &["install", "--components", "desktop", "--no-modify-path"],
    );
    assert!(text.contains("installed the desktop app: 0.9.1"), "{text}");
    assert_eq!(world.desktop_current(), "0.9.1");
    let mac = cfg!(target_os = "macos");
    if mac {
        assert!(
            world
                .root
                .join("apps/Vis.app/Contents/MacOS/pake-vis")
                .is_file()
        );
    }

    // An engine update refreshes the app, also when the engine is current.
    world.publish_desktop(&build_desktop(&world.root, "0.9.2"));
    let text = world.ok(&world.command(), &["update"]);
    assert!(
        text.contains("updated the desktop app: 0.9.1 -> 0.9.2"),
        "{text}"
    );
    assert_eq!(world.desktop_current(), "0.9.2");

    // A changed download is refused and the installed app stays.
    let (platform, extension) = desktop_platform();
    let asset = format!("vis-companion-0.9.3-{platform}.{extension}");
    let bad = world.root.join("built/desktop/v0.9.3");
    fs::create_dir_all(&bad).unwrap();
    fs::write(bad.join(&asset), "changed").unwrap();
    let sums = format!("{}  {asset}\n", "0".repeat(64));
    fs::write(bad.join("SHA256SUMS"), sums).unwrap();
    world.publish_desktop(&bad);
    let text = world.ok(&world.command(), &["update"]);
    assert!(text.contains("checksum mismatch"), "{text}");
    assert!(text.contains("kept the installed app 0.9.2"), "{text}");
    assert_eq!(world.desktop_current(), "0.9.2");

    // Opening the app prunes the older version. Only the AppImage runs here:
    // on macOS `open` would start a real app session.
    if !mac {
        let marker = world.root.join("marker");
        let output = Command::new(world.command())
            .args(["desktop", "--no-gateway"])
            .env("HOME", world.home())
            .env("VIS_DESKTOP_RELEASES", world.root.join("desktop-releases"))
            .env("VIS_TEST_MARKER", &marker)
            .env_remove("VIS_HOME")
            .env_remove("VIS_GATEWAY_URL")
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(fs::read_to_string(&marker).unwrap().trim(), "desktop 0.9.2");
        assert!(!world.desktop_dir().join("0.9.1").exists());
    }

    world.ok(&world.command(), &["uninstall", "--yes"]);
    assert!(!world.vis_home().exists());
    assert!(!world.root.join("apps/Vis.app").exists());
}
