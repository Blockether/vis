//! The Node.js of a project: the release that its files pin, found with any version manager.
//!
//! The same Node runs the package manager, the tests, the checks and the REPL. The release
//! comes from the path of a program where it can, so no shim and no `node --version` starts.
use crate::{check, deps, look::Known, look::Look, runtime};
use std::{
    collections::BTreeSet,
    ffi::OsStr,
    path::{Path, PathBuf},
    time::Instant,
};
use vis_extension::{CallContext, Error, Result};
use vis_lang::{Prepared, Recipe, fs::PathExt as _};

pub(crate) type Release = [u32; 3];

/// The Node that runs a project.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Node {
    /// An absolute path, or `node` when only the shell can find it.
    pub binary: PathBuf,
    pub release: Option<Release>,
    /// The file or the place that names it.
    pub source: String,
    /// What the reader of the result must know about the choice.
    pub note: Option<String>,
}

/// The file that asks for a release, and its words.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Pin {
    file: PathBuf,
    spec: String,
}

impl Pin {
    /// The nearest pin of `root` up to the repository root. In one folder, the first wins.
    pub(crate) fn of(look: &mut Look, root: &Path) -> Option<Self> {
        check::scope(root).find_map(|dir| {
            let pin = |name: &str, spec: Option<String>| {
                let file = dir.join(name);
                spec.map(|spec| Self { file, spec })
            };
            let mut text = |name: &str| look.text(&dir.join(name)).unwrap_or_default();
            pin(".nvmrc", first_line(&text(".nvmrc")))
                .or_else(|| pin(".node-version", first_line(&text(".node-version"))))
                .or_else(|| {
                    let volta = look.manifest(dir)?.volta.node;
                    pin("package.json", Some(volta).filter(|spec| !spec.is_empty()))
                })
                .or_else(|| {
                    let mut text = |name: &str| look.text(&dir.join(name)).unwrap_or_default();
                    pin(".tool-versions", tool_versions(&text(".tool-versions")))
                        .or_else(|| pin("mise.toml", mise_toml(&text("mise.toml"))))
                        .or_else(|| pin(".mise.toml", mise_toml(&text(".mise.toml"))))
                })
        })
    }

    fn name(&self) -> String {
        let name = self.file.file_name().unwrap_or_default();
        name.to_string_lossy().into_owned()
    }
}

/// The first line that is not a comment. An empty file asks for nothing.
fn first_line(text: &str) -> Option<String> {
    text.lines()
        .map(|line| line.split('#').next().unwrap_or_default().trim())
        .find(|line| !line.is_empty())
        .map(str::to_owned)
}

/// `nodejs 24.11.0 22.18.0` of asdf and mise. The first release wins.
fn tool_versions(text: &str) -> Option<String> {
    text.lines().find_map(|line| {
        let mut words = line.split('#').next()?.split_whitespace();
        words.next().filter(|tool| is_node(tool))?;
        asked(words.next()?)
    })
}

/// `node` below `[tools]`: a text, a list or a table with `version`.
fn mise_toml(text: &str) -> Option<String> {
    let mut is_tools = false;
    text.lines().map(str::trim).find_map(|line| {
        if line.starts_with('[') {
            is_tools = line.split('#').next()?.trim() == "[tools]";
            return None;
        }
        let (key, value) = line.split_once('=')?;
        let key = key.trim();
        let key = key
            .strip_prefix("tools.")
            .or_else(|| is_tools.then_some(key))?;
        is_node(key.trim_matches(['"', '\''])).then_some(())?;
        let value = value
            .split_once("version")
            .map_or(value, |(_, version)| version);
        asked(value.split(['"', '\'']).nth(1)?)
    })
}

fn is_node(tool: &str) -> bool {
    matches!(tool, "node" | "nodejs" | "core:node")
}

/// `latest:24` and `prefix:24` name a release line. `system` names what is on `PATH`.
fn asked(spec: &str) -> Option<String> {
    let spec = spec
        .strip_prefix("latest:")
        .or_else(|| spec.strip_prefix("prefix:"))
        .unwrap_or(spec);
    let is_other = spec == "system" || spec.starts_with("path:") || spec.starts_with("ref:");
    (!is_other).then(|| spec.to_owned())
}

/// The releases that fit a pin.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Want {
    /// A full or partial release. Empty means every one.
    Line(Vec<u32>),
    /// Any release with long support: these have an even major number.
    LongSupport,
}

impl Want {
    fn of(spec: &str, nvm: &Path) -> Option<Self> {
        let mut spec = spec.trim().to_owned();
        let mut seen = BTreeSet::new();
        loop {
            if matches!(&*spec, "node" | "stable" | "latest" | "current") {
                return Some(Self::Line(Vec::new()));
            }
            if let Some(numbers) = numbers(&spec).filter(|numbers| numbers.len() <= 3) {
                return Some(Self::Line(numbers));
            }
            if !seen.insert(spec.clone()) {
                return None;
            }
            let alias = is_alias(&spec)
                .then(|| vis_lang::fs::read_to_string(nvm.join("alias").join(&spec)).ok())
                .flatten()
                .and_then(|text| first_line(&text));
            let Some(next) = alias else {
                return Self::of_line(&spec);
            };
            spec = next;
        }
    }

    /// The names that nvm, fnm and mise give to the lines with long support.
    fn of_line(spec: &str) -> Option<Self> {
        const LINES: [(&str, u32); 11] = [
            ("argon", 4),
            ("boron", 6),
            ("carbon", 8),
            ("dubnium", 10),
            ("erbium", 12),
            ("fermium", 14),
            ("gallium", 16),
            ("hydrogen", 18),
            ("iron", 20),
            ("jod", 22),
            ("krypton", 24),
        ];
        let spec = spec.to_ascii_lowercase();
        let name = spec.strip_prefix("lts")?.trim_start_matches(['/', '-']);
        if matches!(name, "" | "*" | "latest") {
            return Some(Self::LongSupport);
        }
        let line = LINES.iter().find(|(line, _)| *line == name)?;
        Some(Self::Line(vec![line.1]))
    }

    fn fits(&self, release: Release) -> bool {
        match self {
            Self::Line(numbers) => release.starts_with(numbers),
            Self::LongSupport => release[0] % 2 == 0,
        }
    }

    fn major(&self) -> Option<u32> {
        match self {
            Self::Line(numbers) => numbers.first().copied(),
            Self::LongSupport => None,
        }
    }

    /// The words for `nvm install`.
    fn spelled(&self) -> String {
        match self {
            Self::Line(numbers) if numbers.is_empty() => "node".into(),
            Self::Line(numbers) => dotted(numbers),
            Self::LongSupport => "lts/*".into(),
        }
    }
}

fn dotted(numbers: &[u32]) -> String {
    let numbers: Vec<_> = numbers.iter().map(u32::to_string).collect();
    numbers.join(".")
}

/// `24`, `v24.11` or `24.11.0`.
fn numbers(spec: &str) -> Option<Vec<u32>> {
    let spec = spec.strip_prefix('v').unwrap_or(spec);
    spec.split('.').map(|part| part.parse().ok()).collect()
}

fn release(text: &str) -> Option<Release> {
    numbers(text)?.try_into().ok()
}

/// Whether `name` is an nvm alias: `lts/iron`, `lts/*` or a plain name.
fn is_alias(name: &str) -> bool {
    let is_simple = |text: &str| {
        text.starts_with(|c: char| c.is_ascii_alphanumeric() || c == '_' || c == '-')
            && text
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || "._-".contains(c))
    };
    is_simple(name)
        || name
            .strip_prefix("lts/")
            .is_some_and(|rest| rest == "*" || is_simple(rest))
}

/// The release in the path of a program: `…/v24.11.0/bin/node`, `…/Cellar/node/26.1.0_1/…`,
/// `…/node-v24.11.0-linux-x64/…`.
fn release_in(path: &Path) -> Option<Release> {
    let real = path.real().unwrap_or_else(|_| path.to_owned());
    real.iter()
        .rev()
        .filter_map(OsStr::to_str)
        .find_map(|part| part.split(['-', '_']).find_map(release))
}

/// A small program of a version manager that finds the real one when it starts.
fn is_shim(path: &Path) -> bool {
    let real = path.real().unwrap_or_else(|_| path.to_owned());
    let is_node = real
        .file_stem()
        .is_some_and(|name| name == "node" || name == "nodejs");
    !is_node
        || path
            .iter()
            .any(|part| part == "shims" || part == ".volta" || part == "Volta")
            && release_in(path).is_none()
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Manager {
    Nvm,
    Fnm,
    Volta,
    Mise,
    Asdf,
    Homebrew,
}

impl Manager {
    fn name(self) -> &'static str {
        match self {
            Self::Nvm => "nvm",
            Self::Fnm => "fnm",
            Self::Volta => "Volta",
            Self::Mise => "mise",
            Self::Asdf => "asdf",
            Self::Homebrew => "Homebrew",
        }
    }

    /// The folders with one folder for each release.
    fn shelves(self, home: &Path) -> Vec<PathBuf> {
        match self {
            // nvm for Windows keeps the releases at its top.
            Self::Nvm => vec![home.join("versions").join("node"), home.to_owned()],
            Self::Fnm => vec![home.join("node-versions")],
            Self::Volta => vec![home.join("tools/image/node")],
            Self::Mise => vec![home.join("installs/node")],
            Self::Asdf => vec![home.join("installs/nodejs")],
            Self::Homebrew => {
                let cellar = vis_lang::fs::read_dir(home.join("Cellar"));
                let kegs = cellar.into_iter().flatten().flatten();
                kegs.filter(|keg| {
                    let name = keg.file_name();
                    let name = name.to_string_lossy();
                    name == "node" || name.starts_with("node@")
                })
                .map(|keg| keg.path())
                .collect()
            }
        }
    }

    /// The command of the person. It never changes their default Node.
    fn install(self, want: &Want) -> String {
        let asked = want.spelled();
        match self {
            Self::Nvm => format!("nvm install {asked}"),
            Self::Fnm => format!("fnm install {asked}"),
            Self::Volta => format!("volta fetch node@{asked}"),
            Self::Mise => format!("mise install node@{asked}"),
            Self::Asdf => format!("asdf install nodejs {asked}"),
            Self::Homebrew => want.major().map_or_else(
                || "brew install node".into(),
                |major| format!("brew install node@{major}"),
            ),
        }
    }
}

/// Where this machine can have a Node.
struct Machine {
    path: String,
    nvm: PathBuf,
    stores: Vec<(Manager, PathBuf)>,
}

impl Machine {
    fn here() -> Self {
        let var = |name: &str| {
            let value = vis_lang::fs::var_os(name).filter(|value| !value.is_empty());
            value.map(|value| value.to_string_lossy().into_owned())
        };
        let brew = ["/opt/homebrew", "/usr/local", "/home/linuxbrew/.linuxbrew"];
        Self::of(&var, &brew.map(PathBuf::from))
    }

    fn of(var: &dyn Fn(&str) -> Option<String>, brew: &[PathBuf]) -> Self {
        let dir = |name: &str| var(name).map(PathBuf::from);
        let home = if cfg!(windows) {
            dir("USERPROFILE").or_else(|| dir("HOME"))
        } else {
            dir("HOME")
        };
        let home = home.unwrap_or_default();
        let local = dir("LOCALAPPDATA").unwrap_or_else(|| home.join("AppData/Local"));
        let roaming = dir("APPDATA").unwrap_or_else(|| home.join("AppData/Roaming"));
        let data = dir("XDG_DATA_HOME").unwrap_or_else(|| home.join(".local/share"));
        let nvm = dir("NVM_DIR").or_else(|| dir("NVM_HOME"));
        let nvm = nvm.unwrap_or_else(|| home.join(".nvm"));
        let mut stores = vec![(Manager::Nvm, nvm.clone())];
        let mut add = |manager, own: Option<PathBuf>, usual: &[PathBuf]| match own {
            Some(own) => stores.push((manager, own)),
            None => stores.extend(usual.iter().map(|dir| (manager, dir.clone()))),
        };
        if cfg!(windows) {
            add(
                Manager::Nvm,
                None,
                &[local.join("nvm"), roaming.join("nvm")],
            );
            add(
                Manager::Fnm,
                dir("FNM_DIR"),
                &[roaming.join("fnm"), home.join(".fnm")],
            );
            add(Manager::Volta, dir("VOLTA_HOME"), &[local.join("Volta")]);
            add(Manager::Mise, dir("MISE_DATA_DIR"), &[local.join("mise")]);
        } else {
            let mac = home.join("Library/Application Support/fnm");
            let fnm = [data.join("fnm"), mac, home.join(".fnm")];
            add(Manager::Fnm, dir("FNM_DIR"), &fnm);
            add(Manager::Volta, dir("VOLTA_HOME"), &[home.join(".volta")]);
            add(Manager::Mise, dir("MISE_DATA_DIR"), &[data.join("mise")]);
            add(Manager::Asdf, dir("ASDF_DATA_DIR"), &[home.join(".asdf")]);
            add(Manager::Homebrew, dir("HOMEBREW_PREFIX"), brew);
        }
        Self {
            path: var("PATH").unwrap_or_default(),
            nvm,
            stores,
        }
    }

    /// Each Node of a version manager.
    fn installed(&self) -> Vec<Node> {
        let mut found = Vec::new();
        for (manager, home) in &self.stores {
            for shelf in manager.shelves(home) {
                let entries = vis_lang::fs::read_dir(shelf).into_iter().flatten();
                for entry in entries.flatten() {
                    let name = entry.file_name();
                    let name = name.to_string_lossy();
                    // Homebrew adds the number of its build: `26.1.0_1`.
                    let Some(release) = name.split('_').next().and_then(release) else {
                        continue;
                    };
                    let folder = entry.path();
                    let binary = program(&folder.join("installation")).or_else(|| program(&folder));
                    found.extend(binary.map(|binary| Node {
                        binary,
                        release: Some(release),
                        source: manager.name().into(),
                        note: None,
                    }));
                }
            }
        }
        found
    }

    /// Each Node on `PATH` that is not a shim, in order.
    fn on_path(&self) -> Vec<Node> {
        let nodes = runtime::all_on_path("node", &self.path);
        nodes
            .filter(|binary| !is_shim(binary))
            .map(|binary| Node {
                release: release_in(&binary),
                binary,
                source: "PATH".into(),
                note: None,
            })
            .collect()
    }

    /// Without a pin: `PATH`, then the default of nvm, then the name for the shell.
    fn usual(&self) -> Node {
        if let Some(binary) = runtime::which("node", &self.path) {
            let binary = std::path::absolute(&binary).unwrap_or(binary);
            return Node {
                release: (!is_shim(&binary)).then(|| release_in(&binary)).flatten(),
                binary,
                source: "PATH".into(),
                note: None,
            };
        }
        let default = Want::of("default", &self.nvm)
            .and_then(|want| newest(self.installed(), |release| want.fits(release)));
        match default {
            Some(node) => Node {
                source: "nvm default".into(),
                ..node
            },
            None => Node {
                binary: "node".into(),
                release: None,
                source: "PATH".into(),
                note: None,
            },
        }
    }

    /// The command that the person can run for `want`, with a manager that they have.
    fn advice(&self, want: &Want) -> String {
        let mut have = self.stores.iter().filter(|(_, home)| home.dir_exists());
        let manager = have.next().map_or(Manager::Nvm, |(manager, _)| *manager);
        manager.install(want)
    }
}

fn program(folder: &Path) -> Option<PathBuf> {
    let names: &[&str] = if cfg!(windows) {
        &["node.exe", "bin/node.exe"]
    } else {
        &["bin/node"]
    };
    names
        .iter()
        .map(|name| folder.join(name))
        .find(|path| runtime::executable(path))
}

/// The newest Node that fits. The first one of equal releases wins.
fn newest(nodes: Vec<Node>, fits: impl Fn(Release) -> bool) -> Option<Node> {
    let mut best: Option<Node> = None;
    for node in nodes {
        if node.release.is_some_and(&fits)
            && best.as_ref().is_none_or(|best| node.release > best.release)
        {
            best = Some(node);
        }
    }
    best
}

/// What the files and the folders alone say.
enum Found {
    Node(Node),
    /// The asked release is not here. `near` has the same major number.
    Absent {
        want: Want,
        near: Option<Node>,
    },
}

fn find(machine: &Machine, pin: &Pin, on_path: Vec<Node>) -> Result<Found> {
    let want = Want::of(&pin.spec, &machine.nvm).ok_or_else(|| {
        missing(format!(
            "{} asks for Node {:?}, and that is not a release or a known name.",
            pin.file.display(),
            pin.spec
        ))
    })?;
    let on_path_fits = on_path
        .iter()
        .find(|node| node.release.is_some_and(|release| want.fits(release)));
    if let Some(node) = on_path_fits {
        return Ok(Found::Node(node.clone()));
    }
    let installed = machine.installed();
    if let Some(node) = newest(installed.clone(), |release| want.fits(release)) {
        return Ok(Found::Node(Node {
            source: pin.name(),
            ..node
        }));
    }
    let all = on_path.into_iter().chain(installed).collect();
    let near = newest(all, |release| Some(release[0]) == want.major());
    Ok(Found::Absent { want, near })
}

/// The choice for each project and `PATH`, until a file that decides it changes.
static CHOSEN: Known<(PathBuf, String), Node> = Known::new();

/// The Node of the project in `root`, and the files that decide it.
///
/// # Errors
/// The project asks for a Node that is not installed.
pub(crate) async fn choose(cx: &CallContext, root: &Path) -> Result<(Node, Look)> {
    let machine = Machine::here();
    let key = (root.to_owned(), machine.path.clone());
    if let Some((look, node)) = CHOSEN.get(&key) {
        return Ok((node, look));
    }
    let mut look = Look::default();
    let node = match Pin::of(&mut look, root) {
        None => machine.usual(),
        Some(pin) => pinned(cx, root, &machine, &pin).await?,
    };
    look.see(&node.binary);
    if node.note.is_none() {
        CHOSEN.put(key, look.clone(), node.clone());
    }
    Ok((node, look))
}

async fn pinned(cx: &CallContext, root: &Path, machine: &Machine, pin: &Pin) -> Result<Node> {
    let mut on_path = machine.on_path();
    for node in on_path.iter_mut().filter(|node| node.release.is_none()) {
        // `/usr/bin/node` does not tell its release. The answer is kept.
        node.release = runtime::ask(cx, root, "Node", &node.source, &node.binary, true)
            .await
            .ok()
            .and_then(|answer| release(&answer));
    }
    let (want, near) = match find(machine, pin, on_path)? {
        Found::Node(node) => return Ok(node),
        Found::Absent { want, near } => (want, near),
    };
    let mut told = String::new();
    if cfg!(unix) && machine.nvm.join("nvm.sh").file_exists() {
        let started = Instant::now();
        match install(cx, root, machine, pin, &want).await {
            Ok(_) => {
                let node = newest(machine.installed(), |release| want.fits(release));
                if let Some(node) = node {
                    let release = node.release.unwrap_or_default();
                    return Ok(Node {
                        note: Some(format!(
                            "Node {} installed with nvm in {:.1} s: {} asks for it.",
                            dotted(&release),
                            started.elapsed().as_secs_f64(),
                            pin.name()
                        )),
                        source: pin.name(),
                        ..node
                    });
                }
            }
            Err(Error::Handler(fault)) => told = format!("\n{}", fault.message),
            Err(error) => return Err(error),
        }
    }
    absent(machine, pin, &want, near, &told)
}

/// The nearest Node of the same major number, or the way to install the right one.
fn absent(
    machine: &Machine,
    pin: &Pin,
    want: &Want,
    near: Option<Node>,
    told: &str,
) -> Result<Node> {
    let asks = format!("{} asks for Node {}", pin.file.display(), pin.spec);
    let advice = machine.advice(want);
    let Some(near) = near else {
        return Err(missing(format!(
            "{asks}, and it is not installed. Run `{advice}`.{told}"
        )));
    };
    let release = near.release.unwrap_or_default();
    Ok(Node {
        note: Some(format!(
            "{asks}, and it is not installed. Node {} ({}) runs instead. Run `{advice}` for the \
             right one.{told}",
            dotted(&release),
            near.source
        )),
        ..near
    })
}

/// Install a release with nvm. The shared installer gives the lock, the setting and the pause
/// after a failure.
async fn install(
    cx: &CallContext,
    root: &Path,
    machine: &Machine,
    pin: &Pin,
    want: &Want,
) -> Result<Prepared> {
    // `nvm install` keeps the default of the person when there is one.
    let script = r#". "$NVM_DIR/nvm.sh" --no-use && nvm install "$1""#;
    let asked = want.spelled();
    let recipe = Recipe {
        manager: "nvm".into(),
        setting: deps::SETTING,
        // It never exists: it names the lock and the failure of this release.
        environment: machine
            .nvm
            .join(format!("versions/node/vis {}", asked.replace('/', "-"))),
        inputs: vec![pin.file.clone()],
        env: vec![("NVM_DIR".into(), machine.nvm.to_string_lossy().into_owned())],
        install: vec![
            ["bash", "-c", script, "nvm", &asked]
                .map(str::to_owned)
                .to_vec(),
        ],
        ..Recipe::default()
    };
    vis_lang::prepare(cx, root, &recipe).await
}

/// Whether the project declares a Node, or this machine has one.
pub(crate) fn is_likely(root: &Path) -> bool {
    let machine = Machine::here();
    is_likely_on(&machine, root)
}

fn is_likely_on(machine: &Machine, root: &Path) -> bool {
    Pin::of(&mut Look::default(), root).is_some()
        || runtime::which("node", &machine.path).is_some()
        || !machine.installed().is_empty()
}

/// What the reader must know about the Node of `root`. The call itself tells an error.
pub(crate) async fn note(cx: &CallContext, root: &Path) -> Option<String> {
    let (node, _) = choose(cx, root).await.ok()?;
    let engines = engines_note(root, &node);
    let lines: Vec<_> = node.note.into_iter().chain(engines).collect();
    (!lines.is_empty()).then(|| lines.join("\n"))
}

/// A warning when the chosen Node is outside `engines.node` of the project.
fn engines_note(root: &Path, node: &Node) -> Option<String> {
    let release = node.release?;
    let range = check::scope(root)
        .map(|dir| crate::json::Manifest::of(dir).engines.node)
        .find(|range| !range.is_empty())?;
    (!is_in_range(&range, release)?).then(|| {
        format!(
            "package.json asks for Node {range}, and Node {} ({}) runs.",
            dotted(&release),
            node.source
        )
    })
}

/// Whether `release` is in a range of npm. `None` when the range has a form not known here.
fn is_in_range(range: &str, release: Release) -> Option<bool> {
    let mut is_in = false;
    for part in range.split("||") {
        is_in |= is_in_part(part.trim(), release)?;
    }
    Some(is_in)
}

fn is_in_part(part: &str, release: Release) -> Option<bool> {
    if let Some((from, to)) = part.split_once(" - ") {
        return Some(low(from)? <= release && release < after(to)?);
    }
    // `>= 20` is one comparison.
    let mut part = part.replace(',', " ");
    for sign in [">", "<", "=", "^", "~"] {
        while part.contains(&format!("{sign} ")) {
            part = part.replace(&format!("{sign} "), sign);
        }
    }
    let mut is_in = true;
    for word in part.split_whitespace() {
        let at = word
            .find(|c: char| !">=<^~".contains(c))
            .unwrap_or(word.len());
        let (sign, text) = word.split_at_checked(at)?;
        is_in &= match sign {
            ">=" => release >= low(text)?,
            ">" => release >= after(text)?,
            "<" => release < low(text)?,
            "<=" => release < after(text)?,
            "" | "=" => low(text)? <= release && release < after(text)?,
            "^" => low(text)? <= release && release[0] == low(text)?[0],
            "~" => {
                let line: Vec<_> = known(text)?.into_iter().take(2).collect();
                low(text)? <= release && release.starts_with(&line)
            }
            _ => return None,
        };
    }
    Some(is_in)
}

/// The numbers before the first `x` or `*`.
fn known(text: &str) -> Option<Vec<u32>> {
    let text = text.trim().trim_start_matches('v');
    let parts: Vec<_> = text
        .split('.')
        .take_while(|part| !matches!(*part, "x" | "X" | "*" | ""))
        .collect();
    let numbers: Option<Vec<u32>> = parts.iter().map(|part| part.parse().ok()).collect();
    numbers.filter(|numbers| numbers.len() <= 3)
}

fn low(text: &str) -> Option<Release> {
    let mut numbers = known(text)?;
    numbers.resize(3, 0);
    numbers.try_into().ok()
}

/// The first release after all that `text` names.
fn after(text: &str) -> Option<Release> {
    let mut numbers = known(text)?;
    let Some(last) = numbers.last_mut() else {
        return Some([u32::MAX; 3]);
    };
    *last = last.saturating_add(1);
    numbers.resize(3, 0);
    numbers.try_into().ok()
}

fn missing(message: String) -> Error {
    Error::fault("tool-missing", message, None)
}

#[cfg(test)]
mod tests;
