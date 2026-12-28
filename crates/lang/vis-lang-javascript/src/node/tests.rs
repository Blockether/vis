use super::*;

/// A person's machine and a project, as folders.
struct Tree(PathBuf);

impl Tree {
    fn new(name: &str) -> Self {
        let root = std::env::temp_dir().join(format!("vis-js-node-{name}-{}", std::process::id()));
        std::fs::remove_dir_all(&root).ok();
        std::fs::create_dir_all(root.join("project/.git")).unwrap();
        Self(root.canonicalize().unwrap())
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.0.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn pin(&self, start: &str) -> Option<(String, String)> {
        let pin = Pin::of(&mut Look::default(), &self.0.join("project").join(start))?;
        Some((pin.name(), pin.spec))
    }
}

/// The fake programs need the folder names of Unix.
#[cfg(unix)]
impl Tree {
    /// A program in the home folder.
    fn node(&self, name: &str) -> PathBuf {
        self.write(name, "#!/bin/sh\n");
        let path = self.0.join(name);
        let mode = std::os::unix::fs::PermissionsExt::from_mode(0o755);
        std::fs::set_permissions(&path, mode).unwrap();
        path
    }

    fn machine(&self, path: &str) -> Machine {
        let var = |name: &str| match name {
            "HOME" | "USERPROFILE" => Some(self.0.to_string_lossy().into_owned()),
            "PATH" => Some(self.0.join(path).to_string_lossy().into_owned()),
            _ => None,
        };
        Machine::of(&var, &[self.0.join("brew")])
    }

    fn find(&self, path: &str) -> Result<Found> {
        let machine = self.machine(path);
        let pin = Pin::of(&mut Look::default(), &self.0.join("project")).unwrap();
        find(&machine, &pin, machine.on_path())
    }

    fn found(&self, path: &str) -> PathBuf {
        match self.find(path).unwrap() {
            Found::Node(node) => node.binary,
            Found::Absent { want, near } => panic!("absent: {want:?} {near:?}"),
        }
    }
}

impl Drop for Tree {
    fn drop(&mut self) {
        std::fs::remove_dir_all(&self.0).ok();
    }
}

#[test]
fn each_file_can_pin_a_node() {
    for (file, text, spec) in [
        (".nvmrc", "# ours\nv24.11.0 # here\n", Some("v24.11.0")),
        (".nvmrc", "\n", None),
        (".node-version", "24.11.0\n", Some("24.11.0")),
        (
            "package.json",
            r#"{"volta":{"node":"24.11.0"}}"#,
            Some("24.11.0"),
        ),
        ("package.json", r#"{"engines":{"node":">=20"}}"#, None),
        (
            ".tool-versions",
            "ruby 3\nnodejs 24.11.0 22.1.0\n",
            Some("24.11.0"),
        ),
        (".tool-versions", "nodejs latest:24\n", Some("24")),
        (".tool-versions", "nodejs system\n", None),
        (
            "mise.toml",
            "[env]\nnode = \"1\"\n[tools]\nnode = \"24\"\n",
            Some("24"),
        ),
        (
            "mise.toml",
            "[tools]\nnode = { version = '24.1', x = 1 }\n",
            Some("24.1"),
        ),
        (
            ".mise.toml",
            "[tools]\n\"node\" = [\"24.11.0\", \"22\"]\n",
            Some("24.11.0"),
        ),
        ("mise.toml", "tools.node = \"lts\"\n", Some("lts")),
    ] {
        let tree = Tree::new("pins");
        tree.write(&format!("project/{file}"), text);
        let expected = spec.map(|spec| (file.to_owned(), spec.to_owned()));
        assert_eq!(tree.pin(""), expected, "{file}: {text}");
    }
}

#[test]
fn the_nearest_pin_wins_and_none_above_the_repository_counts() {
    let tree = Tree::new("nearest");
    tree.write(".nvmrc", "18");
    std::fs::create_dir_all(tree.0.join("project/app")).unwrap();
    assert_eq!(tree.pin("app"), None);
    tree.write("project/.nvmrc", "20");
    assert_eq!(tree.pin("app").unwrap().1, "20");
    tree.write("project/app/.tool-versions", "nodejs 22.1.0");
    assert_eq!(tree.pin("app").unwrap().1, "22.1.0");
    tree.write("project/app/.node-version", "24");
    tree.write("project/app/.nvmrc", "26");
    assert_eq!(tree.pin("app").unwrap().1, "26");
}

#[cfg(unix)]
#[test]
fn each_version_manager_gives_its_node() {
    for place in [
        ".nvm/versions/node/v24.11.0/bin/node",
        ".local/share/fnm/node-versions/v24.11.0/installation/bin/node",
        "Library/Application Support/fnm/node-versions/v24.11.0/installation/bin/node",
        ".fnm/node-versions/v24.11.0/installation/bin/node",
        ".volta/tools/image/node/24.11.0/bin/node",
        ".local/share/mise/installs/node/24.11.0/bin/node",
        ".asdf/installs/nodejs/24.11.0/bin/node",
        "brew/Cellar/node@24/24.11.0_1/bin/node",
    ] {
        let tree = Tree::new("managers");
        let wanted = tree.node(place);
        tree.node(".nvm/versions/node/v24.9.0/bin/node");
        tree.node(".volta/tools/image/node/26.1.0/bin/node");
        for spec in ["24.11.0", "24.11", "v24", "lts/krypton"] {
            tree.write("project/.nvmrc", spec);
            assert_eq!(tree.found("none"), wanted, "{place} {spec}");
        }
    }
}

#[cfg(unix)]
#[test]
fn a_node_on_path_wins_when_it_fits_and_a_shim_never_counts() {
    let tree = Tree::new("path");
    tree.write("project/.nvmrc", "24");
    let newer = tree.node(".nvm/versions/node/v24.11.0/bin/node");
    let cellar = tree.node("brew/Cellar/node/24.2.0/bin/node");
    std::fs::create_dir_all(tree.0.join("bin")).unwrap();
    std::os::unix::fs::symlink(&cellar, tree.0.join("bin/node")).unwrap();
    assert_eq!(tree.found("bin"), tree.0.join("bin/node"));
    tree.write("project/.nvmrc", "24.11");
    assert_eq!(tree.found("bin"), newer);

    let volta = tree.node(".volta/bin/volta-shim");
    std::os::unix::fs::symlink(&volta, tree.0.join(".volta/bin/node")).unwrap();
    tree.node(".asdf/shims/node");
    for shims in [".volta/bin", ".asdf/shims"] {
        assert_eq!(tree.machine(shims).on_path(), [], "{shims}");
        // Without a pin the person's own choice runs.
        assert_eq!(
            tree.machine(shims).usual().binary,
            tree.0.join(shims).join("node")
        );
    }
}

#[cfg(unix)]
#[test]
fn an_alias_of_nvm_is_followed_and_its_default_is_the_last_resort() {
    let tree = Tree::new("alias");
    let wanted = tree.node(".nvm/versions/node/v22.18.0/bin/node");
    let newest = tree.node(".nvm/versions/node/v25.1.0/bin/node");
    tree.write(".nvm/alias/default", "ours\n");
    tree.write(".nvm/alias/ours", "lts/jod\n");
    tree.write(".nvm/alias/lts/jod", "v22.18.0\n");
    assert_eq!(tree.machine("none").usual().binary, wanted);
    for (spec, expected) in [("ours", &wanted), ("lts/*", &wanted), ("node", &newest)] {
        tree.write("project/.nvmrc", spec);
        assert_eq!(&tree.found("none"), expected, "{spec}");
    }
    tree.write("project/.nvmrc", "nonsense");
    assert!(tree.find("none").is_err());
    let empty = Tree::new("alias-empty");
    assert_eq!(empty.machine("none").usual().binary, PathBuf::from("node"));
}

#[cfg(unix)]
#[test]
fn an_absent_release_runs_the_same_major_or_names_the_command() {
    let tree = Tree::new("absent");
    tree.write("project/.nvmrc", "24.11.0");
    let near = tree.node(".local/share/fnm/node-versions/v24.9.0/installation/bin/node");
    let told = || {
        let machine = tree.machine("none");
        let pin = Pin::of(&mut Look::default(), &tree.0.join("project")).unwrap();
        let Found::Absent { want, near } = find(&machine, &pin, Vec::new()).unwrap() else {
            panic!("it is not installed")
        };
        absent(&machine, &pin, &want, near, "")
    };
    let node = told().unwrap();
    assert_eq!(node.binary, near);
    let note = node.note.unwrap();
    for part in [
        ".nvmrc asks for Node 24.11.0",
        "Node 24.9.0 (fnm) runs instead",
        "`fnm install 24.11.0`",
    ] {
        assert!(note.contains(part), "{note}");
    }
    tree.write("project/.nvmrc", "22.1.0");
    let Err(Error::Handler(refused)) = told() else {
        panic!("another major number must not run")
    };
    assert!(
        refused.message.contains("project/.nvmrc"),
        "{}",
        refused.message
    );
    assert!(
        refused.message.contains("`fnm install 22.1.0`"),
        "{}",
        refused.message
    );
}

#[test]
fn a_release_is_read_from_the_path_of_a_program() {
    for (path, expected) in [
        ("/n/.nvm/versions/node/v24.11.0/bin/node", Some([24, 11, 0])),
        (
            "/opt/homebrew/Cellar/node/26.1.0_1/bin/node",
            Some([26, 1, 0]),
        ),
        ("/opt/node-v22.1.0-linux-x64/bin/node", Some([22, 1, 0])),
        ("/nix/store/abc-nodejs-20.1.2/bin/node", Some([20, 1, 2])),
        ("/usr/bin/node", None),
    ] {
        assert_eq!(release_in(Path::new(path)), expected, "{path}");
    }
}

#[test]
fn engines_is_read_as_a_range_of_npm() {
    for (range, inside, outside) in [
        (">=20", "20.0.0", "19.9.0"),
        (">= 20.1 <23", "22.9.9", "23.0.0"),
        ("^20.19.0 || >=22.12.0", "20.19.1", "21.0.0"),
        ("^20.19.0 || >=22.12.0", "24.0.0", "22.11.0"),
        ("20.x", "20.4.0", "21.0.0"),
        ("~20.4", "20.4.9", "20.5.0"),
        ("18 - 20", "20.9.0", "21.0.0"),
        (">20", "21.0.0", "20.9.0"),
        ("<=20", "20.9.0", "21.0.0"),
        ("24", "24.1.0", "26.0.0"),
    ] {
        let fits = |text: &str| is_in_range(range, release(text).unwrap());
        assert_eq!(fits(inside), Some(true), "{range} {inside}");
        assert_eq!(fits(outside), Some(false), "{range} {outside}");
    }
    assert_eq!(is_in_range("*", [1, 2, 3]), Some(true));
    assert_eq!(is_in_range("latest", [1, 2, 3]), None);
}

#[test]
fn a_pin_never_names_a_file_outside_the_aliases() {
    for name in ["lts/iron", "lts/*", "stable", "_mine", "my-alias"] {
        assert!(is_alias(name), "{name} is an alias");
    }
    for name in [
        "",
        "/abs",
        "../x",
        "lts/",
        "lts/../x",
        "has space",
        "*",
        "a/b",
    ] {
        assert!(!is_alias(name), "{name} is no alias");
    }
}
