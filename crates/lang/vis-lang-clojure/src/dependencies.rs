//! The dependencies of a Clojure project: how to install them, and what a live REPL has.
//!
//! tools.deps keeps its own cache in `.cpcache`, and it downloads what is missing when a
//! command starts. An install here does the same work before the command, so a failure
//! has its own message and its time is not a part of the test limit.

use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet},
    hash::{DefaultHasher, Hash, Hasher},
    path::{Path, PathBuf},
    time::SystemTime,
};

use vis_extension::{CallContext, Result};
use vis_lang::{
    Prepared, Recipe,
    fs::PathExt as _,
    prepare::{Argv, STAMP},
};

use crate::{edn::Edn, jvm};

/// The `-Sdeps` text of a managed REPL, as `launch-deps` in `repl_manager.clj` has it.
/// The same text gives the same classpath cache, so the start resolves nothing again.
const REPL_DEPS: &str = r#"{:aliases {:vis/nrepl-launch {:extra-deps {nrepl/nrepl {:mvn/version "1.7.0"}} :main-opts ["-m" "nrepl.cmdline"]}}}"#;

/// The setting in `package.json` that allows installs.
pub const SETTING: &str = "sync_clojure_dependencies";

/// The build tool of a project, in the order that `launcher-for` looks for one.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kind {
    Deps,
    Lein,
    Bb,
}

/// The command that needs the dependencies. Each one has its own classpath.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Purpose {
    Tests,
    Repl,
}

impl Kind {
    fn of(root: &Path) -> Option<Self> {
        [Self::Deps, Self::Lein, Self::Bb]
            .into_iter()
            .find(|kind| root.join(kind.manifest()).file_exists())
    }

    fn manifest(self) -> &'static str {
        match self {
            Self::Deps => "deps.edn",
            Self::Lein => "project.clj",
            Self::Bb => "bb.edn",
        }
    }

    /// The install as a person types it.
    fn manager(self) -> &'static str {
        match self {
            Self::Deps => "clojure -P",
            Self::Lein => "lein deps",
            Self::Bb => "bb prepare",
        }
    }

    fn command(self) -> Argv {
        self.manager().split(' ').map(Into::into).collect()
    }
}

/// What `deps-command` in `test_runner.clj` finds in the aliases of `deps.edn`.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Runner {
    /// The aliases of the test command, such as `-M:test`.
    Found(String),
    /// More than one alias can run the tests, and the call has to name one.
    Unclear,
    Missing,
}

fn test_runner(deps: &Edn, requested: &[String]) -> Runner {
    let aliases = deps.get(":aliases").map_or(&[][..], Edn::entries);
    let requested: Vec<_> = requested.iter().map(|name| keyword(name)).collect();
    // The flag of an alias that runs something, and if that is a known test runner.
    let runner = |alias: &Edn| {
        let options = alias.get(":main-opts").map_or(&[][..], Edn::items);
        let main = options.windows(2).find_map(|pair| match pair {
            [flag, main] if matches!(flag.text(), "-m" | "-e") => Some(main.text()),
            _ => None,
        });
        if let Some(main) = main {
            let known = ["lazytest.main", "kaocha.runner", "cognitect.test-runner"];
            return Some(("-M", known.contains(&main)));
        }
        let function = alias.get(":exec-fn").map(Edn::word)?;
        let known = ["kaocha.runner/exec-fn", "cognitect.test-runner.api/test"];
        function
            .contains('/')
            .then(|| ("-X", known.contains(&function)))
    };
    let runners: Vec<_> = aliases
        .iter()
        .filter_map(|(name, alias)| Some((name.word(), runner(alias)?)))
        .collect();
    let named = |name: &str| runners.iter().find(|(runner, _)| *runner == name);
    let known: Vec<_> = runners.iter().filter(|(_, (_, known))| *known).collect();
    let picked = requested.iter().rev().find_map(|name| named(name));
    let (name, (flag, _)) = match (picked.or_else(|| named(":test")), known.as_slice()) {
        (Some(runner), _) => runner,
        (None, [runner]) => *runner,
        (None, []) => return Runner::Missing,
        (None, _) => return Runner::Unclear,
    };
    let is_declared = aliases.iter().any(|(name, _)| name.word() == ":test");
    let first = is_declared.then_some(":test").into_iter().chain([*name]);
    // `deps-command` puts a requested runner at its place in the call.
    let first = first.filter(|name| *name == ":test" || !requested.iter().any(|one| one == name));
    let names = first.chain(requested.iter().map(String::as_str));
    Runner::Found(format!("{flag}{}", distinct(names)))
}

/// An alias as a keyword: a call can give it with or without its colon.
fn keyword(alias: &str) -> String {
    format!(":{}", alias.trim_start_matches(':'))
}

/// The names in a row, each one only once.
fn distinct<'a>(names: impl Iterator<Item = &'a str>) -> String {
    let mut seen = BTreeSet::new();
    names.filter(|name| seen.insert(*name)).collect()
}

/// The build tool of one project and the files that name its dependencies.
#[derive(Debug)]
struct Project {
    kind: Kind,
    install: Argv,
    inputs: Vec<PathBuf>,
}

impl Project {
    /// `None` when the project has no install step, such as one with `shadow-cljs.edn` only:
    /// the npm launcher downloads its Maven dependencies, and the JavaScript tools own npm.
    fn of(root: &Path, purpose: Purpose, aliases: &[String]) -> Option<Self> {
        let mut kind = Kind::of(root)?;
        let mut options = Vec::new();
        match (kind, purpose) {
            (Kind::Deps, Purpose::Tests) => {
                let deps = read(&root.join(kind.manifest()));
                let lein = root.join(Kind::Lein.manifest());
                match test_runner(&deps, aliases) {
                    Runner::Found(command) => options.push(command),
                    // The library runs `lein test` then too.
                    Runner::Missing if aliases.is_empty() && lein.file_exists() => {
                        kind = Kind::Lein;
                    }
                    // The library starts no tests, or it runs them in the live REPL.
                    Runner::Missing | Runner::Unclear => return None,
                }
            }
            (Kind::Deps, Purpose::Repl) => {
                let more: Vec<_> = aliases.iter().map(|name| keyword(name)).collect();
                let names = [":dev", ":test"].into_iter();
                let names = distinct(names.chain(more.iter().map(String::as_str)));
                options.extend(["-Sdeps".into(), REPL_DEPS.into()]);
                options.push(format!("-M{names}:vis/nrepl-launch"));
            }
            (Kind::Lein | Kind::Bb, _) => {}
        }
        let mut install = kind.command();
        install.extend(options);
        let mut inputs = vec![root.join(kind.manifest())];
        if kind == Kind::Lein {
            inputs.extend([
                root.join("profiles.clj"),
                jvm::lein_home().join("profiles.clj"),
            ]);
        } else {
            if kind == Kind::Deps {
                inputs.push(jvm::clojure_config().join("deps.edn"));
            }
            inputs.extend(local_manifests(root, kind.manifest()));
        }
        Some(Self {
            kind,
            install,
            inputs,
        })
    }

    /// What each file says now. An absent file has no entry.
    fn digests(&self) -> Digests {
        let digest = |path: &PathBuf| {
            let mut hash = DefaultHasher::new();
            vis_lang::fs::read(path).ok()?.hash(&mut hash);
            Some((path.clone(), hash.finish()))
        };
        self.inputs.iter().filter_map(digest).collect()
    }
}

/// The dependency files of all `:local/root` projects, also of those that one of them names.
fn local_manifests(root: &Path, manifest: &str) -> Vec<PathBuf> {
    let mut found = Vec::new();
    let mut seen = BTreeSet::from([root.real().unwrap_or_else(|_| root.to_owned())]);
    let mut left = vec![(root.to_owned(), root.join(manifest))];
    while let Some((base, file)) = left.pop() {
        let mut names = Vec::new();
        local_roots(&read(&file), &mut names);
        for name in names {
            let place = base.join(name);
            if !seen.insert(place.real().unwrap_or_else(|_| place.clone())) {
                continue;
            }
            // A local root can be a JAR.
            if place.file_exists() {
                found.push(place);
                continue;
            }
            let deps = place.join("deps.edn");
            if !deps.file_exists() {
                found.push(place.join("pom.xml"));
            }
            found.push(deps.clone());
            left.push((place, deps));
        }
    }
    found.sort();
    found
}

/// The EDN of a file. A missing file is an empty map.
fn read(file: &Path) -> Edn {
    let text = vis_lang::fs::read_to_string(file).unwrap_or_default();
    Edn::read(&text).unwrap_or_else(|| Edn::Map(Vec::new()))
}

/// Collect the value of each `:local/root` in the maps of `edn`.
fn local_roots(edn: &Edn, found: &mut Vec<String>) {
    if let Some(root) = edn.get(":local/root") {
        found.push(root.text().to_owned());
    }
    for (_, value) in edn.entries() {
        local_roots(value, found);
    }
}

/// True when the Clojure CLI made a classpath after the last change of each file.
fn is_resolved(cache: &Path, inputs: &[PathBuf]) -> bool {
    let time = |path: &Path| path.meta().ok()?.modified().ok();
    let changed = inputs.iter().filter_map(|path| time(path)).max();
    let made = vis_lang::fs::read_dir(cache)
        .into_iter()
        .flatten()
        .flatten()
        .map(|entry| entry.path())
        .filter(|path| path.extension().is_some_and(|name| name == "cp"))
        .filter_map(|path| time(&path))
        .max();
    made > changed.or(Some(SystemTime::UNIX_EPOCH))
}

/// Install the dependencies of `root` when its dependency files changed.
///
/// # Errors
/// The project has no dependencies yet, and the install failed.
pub async fn prepare(
    cx: &CallContext,
    root: &Path,
    purpose: Purpose,
    aliases: &[String],
) -> Result<Prepared> {
    let Some(project) = Project::of(root, purpose, aliases) else {
        return Ok(Prepared::Ready);
    };
    let Project { kind, inputs, .. } = project;
    let environment = if kind == Kind::Deps {
        root.join(".cpcache")
    } else {
        // The other tools keep nothing in the project that says what they installed.
        let mut hash = DefaultHasher::new();
        root.hash(&mut hash);
        let name = format!("{:016x}", hash.finish());
        cx.state_dir().await?.join("prepared").join(name)
    };
    let mut install = jvm::installer(cx, &environment).await?;
    install.extend(project.install);
    let recipe = Recipe {
        manager: kind.manager().into(),
        is_current: kind == Kind::Deps
            && !environment.join(STAMP).file_exists()
            && is_resolved(&environment, &inputs),
        environment,
        inputs,
        install: vec![install],
        setting: SETTING,
        ..Recipe::default()
    };
    vis_lang::prepare(cx, root, &recipe).await
}

/// True when a new process can run the tests of `root`.
#[must_use]
pub fn has_test_command(root: &Path, aliases: &[String]) -> bool {
    Project::of(root, Purpose::Tests, aliases).is_some()
}

/// What the dependency files of a project said, by path.
type Digests = BTreeMap<PathBuf, u64>;

// Each session has its own thread, as the kept JVMs have.
thread_local! {
    static REPLS: RefCell<BTreeMap<PathBuf, Digests>> = const { RefCell::new(BTreeMap::new()) };
}

/// Read the files before a REPL starts, for [`ReplFiles::keep`] after it.
#[derive(Debug, Default)]
pub struct ReplFiles(Digests);

impl ReplFiles {
    #[must_use]
    pub fn read(root: &Path) -> Self {
        let project = Project::of(root, Purpose::Repl, &[]);
        Self(project.map_or_else(Digests::new, |project| project.digests()))
    }

    /// The REPL of `root` started with these files.
    pub fn keep(self, root: &Path) {
        REPLS.with_borrow_mut(|repls| repls.insert(root.to_owned(), self.0));
    }
}

/// The REPL of `root` is gone.
pub fn forget_repl(root: &Path) {
    REPLS.with_borrow_mut(|repls| repls.remove(root));
}

/// All REPLs are gone.
pub fn forget() {
    REPLS.with_borrow_mut(BTreeMap::clear);
}

/// Why the managed REPL of `root` has an old classpath, and what to do. It reads files
/// only for a project with a REPL. The caller checks that the REPL still runs.
#[must_use]
pub fn old_classpath(root: &Path) -> Option<String> {
    let before = REPLS.with_borrow(|repls| repls.get(root).cloned())?;
    let now = ReplFiles::read(root).0;
    let paths: BTreeSet<_> = before.keys().chain(now.keys()).collect();
    let changed: Vec<_> = paths
        .into_iter()
        .filter(|path| before.get(*path) != now.get(*path))
        .map(|path| path.strip_prefix(root).unwrap_or(path).to_string_lossy())
        .collect();
    (!changed.is_empty()).then(|| {
        format!(
            "The live REPL has the OLD classpath: {} changed after it started. \
             For the new one, call clj.repl_stop() and then clj.repl_start(). The REPL state is lost.",
            changed.join(", ")
        )
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{fs, time::Duration};

    struct Place(PathBuf);
    impl Place {
        fn new(name: &str) -> Self {
            let path = std::env::temp_dir().join(format!("vis-clj-{name}-{}", std::process::id()));
            let _ = fs::remove_dir_all(&path);
            fs::create_dir_all(&path).unwrap();
            Self(path)
        }
        fn write(&self, name: &str, text: &str) -> PathBuf {
            let path = self.0.join(name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(&path, text).unwrap();
            path
        }
    }
    impl Drop for Place {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    /// The kind and the install command of a project.
    fn install(place: &Place, purpose: Purpose, aliases: &[&str]) -> Option<(Kind, String)> {
        let aliases: Vec<_> = aliases.iter().map(|&name| name.to_owned()).collect();
        let project = Project::of(&place.0, purpose, &aliases)?;
        assert_eq!(project.inputs[0], place.0.join(project.kind.manifest()));
        Some((project.kind, project.install.join(" ")))
    }

    #[test]
    fn each_build_tool_has_its_install() {
        let place = Place::new("kinds");
        assert!(install(&place, Purpose::Tests, &[]).is_none());
        place.write("shadow-cljs.edn", "{}");
        assert!(install(&place, Purpose::Tests, &[]).is_none());
        let test = "{:aliases {:test {:main-opts [\"-m\" \"any.main\"]}}}";
        for (file, text, kind, words) in [
            ("bb.edn", "{}", Kind::Bb, "bb prepare"),
            ("project.clj", "", Kind::Lein, "lein deps"),
            // Without a runner in deps.edn, the project tests with `lein test`.
            ("deps.edn", "{}", Kind::Lein, "lein deps"),
            ("deps.edn", test, Kind::Deps, "clojure -P -M:test"),
        ] {
            place.write(file, text);
            let found = install(&place, Purpose::Tests, &[]);
            assert_eq!(found, Some((kind, words.to_owned())));
        }
        place.write("deps.edn", "{}");
        let (kind, _) = install(&place, Purpose::Repl, &[]).unwrap();
        assert_eq!(kind, Kind::Deps);
        // `lein test` cannot take the aliases of deps.edn, so no tests start.
        assert!(install(&place, Purpose::Tests, &["bench"]).is_none());
    }

    #[test]
    fn an_install_has_the_aliases_of_the_test_command() {
        let runner = r#"{:main-opts ["-m" "cognitect.test-runner"]}"#;
        let other = r#"{:main-opts ["-m" "cljs-test-runner.main"]}"#;
        let exec = "{:exec-fn kaocha.runner/exec-fn}";
        let found = |words: &str| Runner::Found(words.to_owned());
        for (aliases, requested, expected) in [
            (format!(":run {runner} :cljs {other}"), "", found("-M:run")),
            (
                format!(":run {runner} :test {{}}"),
                "",
                found("-M:test:run"),
            ),
            (format!(":a {runner} :b {exec}"), "", Runner::Unclear),
            (format!(":a {runner} :b {exec}"), ":b", found("-X:b")),
            (format!(":test {runner} :x {{}}"), "x", found("-M:test:x")),
            (format!(":cljs {other}"), "", Runner::Missing),
            (":build {:exec-fn build}".to_owned(), "", Runner::Missing),
        ] {
            let deps = Edn::read(&format!("{{:aliases {{{aliases}}}}}")).unwrap();
            let requested: Vec<_> = requested.split_terminator(' ').map(str::to_owned).collect();
            assert_eq!(test_runner(&deps, &requested), expected, "{aliases}");
        }
    }

    #[test]
    fn an_install_resolves_the_classpath_of_the_next_repl() {
        let place = Place::new("repl-deps");
        place.write("deps.edn", "{}");
        let (_, words) = install(&place, Purpose::Repl, &[":bench", "test"]).unwrap();
        let last = "-M:dev:test:bench:vis/nrepl-launch";
        assert_eq!(words, format!("clojure -P -Sdeps {REPL_DEPS} {last}"));
        // The Clojure library builds the same text. A difference resolves twice.
        let library =
            vis_lang::language_text!("jvm/src/com/blockether/vis/lang/clojure/repl_manager.clj");
        let (before, after) = REPL_DEPS.split_once("1.7.0").unwrap();
        for part in [before, "(def nrepl-version \"1.7.0\")", after] {
            assert!(library.replace("\\\"", "\"").contains(part), "{part}");
        }
    }

    #[test]
    fn local_projects_count_as_inputs() {
        let text = r#"{:deps {a/a {:local/root "../a"} ; {:local/root "../comment"}
            b/b {:mvn/version ":local/root"} c/c {:exclusions [x/y] :local/root, "libs/c \"x\""}}}"#;
        let mut found = Vec::new();
        local_roots(&Edn::read(text).unwrap(), &mut found);
        assert_eq!(found, ["../a", "libs/c \"x\""]);

        let place = Place::new("local");
        let root = place.0.join("app");
        place.write(
            "app/deps.edn",
            r#"{:deps {a/a {:local/root "../a"} j/j {:local/root "j.jar"}}}"#,
        );
        let jar = place.write("app/j.jar", "");
        // The two name each other, and one has only a POM.
        place.write(
            "a/deps.edn",
            r#"{:deps {b/b {:local/root "../app"} p/p {:local/root "../p"}}}"#,
        );
        place.write("p/pom.xml", "");
        let inputs = Project::of(&root, Purpose::Repl, &[]).unwrap().inputs;
        for path in [
            jar,
            root.join("../a/deps.edn"),
            root.join("../a/../p/pom.xml"),
        ] {
            assert!(inputs.contains(&path), "{} in {inputs:?}", path.display());
        }
        assert_eq!(inputs.len(), 6);
    }

    #[test]
    fn a_classpath_that_a_person_made_is_current_until_a_file_changes() {
        let place = Place::new("current");
        let deps = place.write("deps.edn", "{}");
        let cache = place.0.join(".cpcache");
        assert!(!is_resolved(&cache, std::slice::from_ref(&deps)));
        let made = place.write(".cpcache/1.cp", "src");
        let at = |path: &Path, seconds| {
            let file = fs::File::options().write(true).open(path).unwrap();
            file.set_modified(SystemTime::UNIX_EPOCH + Duration::from_secs(seconds))
                .unwrap();
        };
        at(&deps, 5);
        at(&made, 9);
        assert!(is_resolved(&cache, std::slice::from_ref(&deps)));
        at(&deps, 10);
        assert!(!is_resolved(&cache, &[deps]));
    }

    #[test]
    fn a_live_repl_with_an_old_classpath_says_so() {
        let place = Place::new("repl");
        place.write("deps.edn", "{}");
        assert_eq!(old_classpath(&place.0), None);
        ReplFiles::read(&place.0).keep(&place.0);
        assert_eq!(old_classpath(&place.0), None);
        // The same text with a new time is the same classpath.
        place.write("deps.edn", "{}");
        assert_eq!(old_classpath(&place.0), None);
        place.write("deps.edn", "{:deps {}}");
        let said = old_classpath(&place.0).unwrap();
        assert!(said.contains("OLD classpath: deps.edn changed"), "{said}");
        assert!(
            said.contains("clj.repl_stop() and then clj.repl_start()"),
            "{said}"
        );
        forget_repl(&place.0);
        assert_eq!(old_classpath(&place.0), None);
    }

    /// Run it with `cargo test -p vis-lang-clojure ready_cost -- --ignored --nocapture`.
    #[test]
    #[ignore = "a measurement"]
    fn ready_cost() {
        let place = Place::new("cost");
        place.write(
            "deps.edn",
            r#"{:deps {a/a {:local/root "a"} b/b {:local/root "b"}}
                :aliases {:test {:main-opts ["-m" "any.main"]}}}"#,
        );
        place.write("a/deps.edn", "{}");
        place.write("b/deps.edn", "{}");
        let started = std::time::Instant::now();
        for _ in 0..1000 {
            assert!(Project::of(&place.0, Purpose::Tests, &[]).is_some());
        }
        println!(
            "{:?} to find the inputs of one project",
            started.elapsed() / 1000
        );
    }
}
