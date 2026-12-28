use super::*;

fn is_ready(start: &Path) -> bool {
    READY.get(&start.to_owned()).is_some()
}

struct Tree(PathBuf);

impl Tree {
    fn new(name: &str) -> Self {
        let root = std::env::temp_dir().join(format!("vis-js-deps-{name}-{}", std::process::id()));
        std::fs::remove_dir_all(&root).ok();
        std::fs::create_dir_all(root.join(".git")).unwrap();
        Self(root)
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.0.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn find(&self, start: &str) -> Option<Project> {
        Project::find(&mut Look::default(), &self.0.join(start))
    }

    /// The root of the install and its packages, relative to the tree.
    fn shape(&self, start: &str) -> Option<(String, Vec<String>)> {
        let inside = |path: &Path| slashed(path.strip_prefix(&self.0).unwrap());
        self.find(start).map(|project| {
            let packages = project.packages.iter().map(|one| inside(&one.dir));
            (inside(&project.root), packages.collect())
        })
    }
}

impl Drop for Tree {
    fn drop(&mut self) {
        std::fs::remove_dir_all(&self.0).ok();
    }
}

const NEEDS: &str = r#"{"dependencies":{"x":"1"}}"#;

#[test]
fn the_manager_comes_from_the_manifest_and_then_from_the_lock_file() {
    let tree = Tree::new("manager");
    let manager = |files: &[(&str, &str)], pinned: &str| {
        for (name, text) in files {
            tree.write(name, text);
        }
        let manifest = format!(r#"{{"packageManager":"{pinned}","dependencies":{{"x":"1"}}}}"#);
        tree.write("package.json", &manifest);
        let manager = tree.find("").unwrap().manager;
        for (name, _) in files {
            std::fs::remove_file(tree.0.join(name)).unwrap();
        }
        manager
    };
    for (files, pinned, expected) in [
        (&[][..], "", Manager::Npm),
        (&[("package-lock.json", "{}")], "", Manager::Npm),
        (&[("bun.lock", "")], "", Manager::Bun),
        (&[("bun.lockb", "")], "", Manager::Bun),
        (&[("pnpm-lock.yaml", "")], "", Manager::Pnpm),
        (&[("pnpm-workspace.yaml", "")], "", Manager::Pnpm),
        (&[("yarn.lock", "# yarn lockfile v1\n")], "", Manager::Yarn),
        (
            &[("yarn.lock", "# x\n\n__metadata:\n  version: 8\n")],
            "",
            Manager::ModernYarn,
        ),
        (
            &[("yarn.lock", ""), (".yarnrc.yml", "")],
            "",
            Manager::ModernYarn,
        ),
        (
            &[("package-lock.json", "{}")],
            "pnpm@9.1.0+sha512.ab",
            Manager::Pnpm,
        ),
        (&[], "yarn@1.22.22", Manager::Yarn),
        (&[], "yarn@4.9.1", Manager::ModernYarn),
        (&[], "yarn@10.0.0", Manager::ModernYarn),
    ] {
        assert_eq!(manager(files, pinned), expected, "{files:?} {pinned}");
    }
}

#[test]
fn a_member_installs_at_the_root_of_its_workspace() {
    let tree = Tree::new("workspace");
    tree.write(
        "package.json",
        r#"{"workspaces":{"packages":["packages/*","tools/{a,b}","!packages/old"]}}"#,
    );
    for name in [
        "packages/one",
        "packages/old",
        "packages/dist",
        "tools/b",
        "other",
    ] {
        tree.write(&format!("{name}/package.json"), NEEDS);
    }
    let root = Some((
        String::new(),
        ["", "packages/one", "tools/b"].map(str::to_owned).to_vec(),
    ));
    assert_eq!(tree.shape("packages/one"), root);
    assert_eq!(tree.shape("tools/b"), root);
    assert_eq!(tree.shape(""), root);
    // The others are projects of their own.
    for name in ["packages/old", "other"] {
        assert_eq!(tree.shape(name), Some((name.into(), vec![name.into()])));
    }
}

#[test]
fn a_pnpm_workspace_names_its_packages_in_yaml() {
    for (at, list) in [
        "packages:\n  # ours\n  - 'libs/**'\n  - \"!**/test/**\"\n\ncatalog:\n  - no\n",
        "packages: ['libs/**', \"!**/test/**\"]\n",
    ]
    .iter()
    .enumerate()
    {
        let tree = Tree::new(&format!("pnpm-{at}"));
        tree.write("pnpm-workspace.yaml", list);
        for name in ["libs/a", "libs/deep/b", "libs/test/c", "no"] {
            tree.write(&format!("{name}/package.json"), NEEDS);
        }
        let packages = ["", "libs/a", "libs/deep/b"].map(str::to_owned).to_vec();
        assert_eq!(
            tree.shape("libs/deep/b"),
            Some((String::new(), packages)),
            "{list}"
        );
    }
}

#[test]
fn a_folder_without_dependencies_uses_the_project_above_it_and_never_above_git() {
    let tree = Tree::new("above");
    tree.write("package.json", NEEDS);
    tree.write("package-lock.json", "{}");
    tree.write("a/package.json", "{}");
    tree.write("a/src/x.js", "");
    assert_eq!(tree.shape("a/src").unwrap().0, "");
    // Its own dependencies are already installed above.
    tree.write("b/package.json", NEEDS);
    assert_eq!(tree.shape("b").unwrap().0, "b");
    tree.write("node_modules/x/package.json", "{}");
    assert_eq!(tree.shape("b").unwrap().0, "");
    std::fs::create_dir_all(tree.0.join("a/.git")).unwrap();
    assert_eq!(tree.shape("a/src"), None);
}

#[test]
fn a_ready_project_is_ready_until_one_of_its_files_changes() {
    let tree = Tree::new("ready");
    tree.write(
        "package.json",
        r#"{"workspaces":["p/*"],"dependencies":{"x":"1"}}"#,
    );
    tree.write("p/a/package.json", NEEDS);
    let ready = || {
        let mut look = Look::default();
        Project::find(&mut look, &tree.0).unwrap();
        READY.put(tree.0.clone(), look, ());
        assert!(is_ready(&tree.0));
    };
    ready();
    tree.write("p/a/package.json", r#"{"dependencies":{"x":"22"}}"#);
    assert!(!is_ready(&tree.0));
    ready();
    tree.write("p/b/package.json", "{}");
    assert!(!is_ready(&tree.0));
    ready();
    tree.write("pnpm-lock.yaml", "");
    assert!(!is_ready(&tree.0));
}

#[test]
fn an_npm_install_of_the_person_is_current_when_it_fits_the_lock_file() {
    let tree = Tree::new("npm");
    let lock = |x: &str| {
        format!(
            r#"{{"packages":{{"":{{"dependencies":{{"x":"1"}}}},"node_modules/x":{{"version":"{x}"}},"node_modules/mac":{{"version":"1","optional":true}}}}}}"#
        )
    };
    tree.write("package-lock.json", &lock("1.0.0"));
    tree.write(
        "node_modules/.package-lock.json",
        r#"{"packages":{"node_modules/x":{"version":"1.0.0"}}}"#,
    );
    // The manifest is the newest file, as after a checkout.
    tree.write("package.json", NEEDS);
    let is_current = || tree.find("").unwrap().recipe(false, None).is_current;
    assert!(is_current());
    tree.write("package.json", r#"{"dependencies":{"x":"1","y":"1"}}"#);
    assert!(!is_current());
    tree.write("package.json", NEEDS);
    tree.write("package-lock.json", &lock("1.0.1"));
    assert!(!is_current());
}

/// Run it with `cargo test -p vis-lang-javascript ready_cost -- --ignored --nocapture`, and
/// name the project in `VIS_PROJECT`. It only reads.
#[test]
#[ignore = "a measurement"]
fn ready_cost() {
    let root = PathBuf::from(std::env::var("VIS_PROJECT").unwrap());
    let started = std::time::Instant::now();
    let mut look = Look::default();
    let project = Project::find(&mut look, &root).unwrap();
    println!("read the project: {:?}", started.elapsed());
    let started = std::time::Instant::now();
    let recipe = project.recipe(false, None);
    println!(
        "recipe: {:?}, current: {}, {:?}",
        started.elapsed(),
        recipe.is_current,
        recipe.install
    );
    println!("{} files", look.len());
    READY.put(root.clone(), look, ());
    let started = std::time::Instant::now();
    for _ in 0..1000 {
        assert!(is_ready(&root));
    }
    println!("ready: {:?}", started.elapsed() / 1000);
}
