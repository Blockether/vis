//! The file and network policy of a member's isolated project.
use super::*;

/// The directories that hold the projects of members. They only grow: a removed
/// person never turns such a directory into an ordinary project.
static AREAS: Lock<Vec<PathBuf>> = Lock::new(Vec::new());

/// Reserve `area` for members. It does not have to exist yet, its parent does.
pub(crate) fn reserve(area: &Path) -> io::Result<()> {
    let missing = || io::Error::from(io::ErrorKind::InvalidInput);
    let parent = canonicalize(area.parent().ok_or_else(missing)?)?;
    let area = parent.join(area.file_name().ok_or_else(missing)?);
    let mut areas = AREAS.lock();
    if !areas.contains(&area) {
        areas.push(area);
    }
    Ok(())
}

/// The one owner of each member project. A session of another owner gets nothing there.
static PLACES: Lock<BTreeMap<PathBuf, String>> = Lock::new(BTreeMap::new());

/// Give the project at `root` to the store row `owner`. The host calls this after it
/// checked the person. The path must be real and inside a reserved directory.
pub(crate) fn bind(root: &Path, owner: &str) -> io::Result<()> {
    let is_inside = AREAS
        .lock()
        .iter()
        .any(|area| root != area && root.starts_with(area));
    if !is_inside || !root.is_dir() || canonicalize(root)? != root {
        return Err(not_real());
    }
    let mut places = PLACES.lock();
    // A folder around or inside the folder of another member would open that one too.
    let is_taken = places
        .iter()
        .any(|(place, held)| held != owner && (place.starts_with(root) || root.starts_with(place)));
    if is_taken {
        return Err(not_real());
    }
    places.insert(root.to_owned(), owner.to_owned());
    Ok(())
}

/// Whether the host gave exactly this folder to `owner`. The text of a bound path is
/// inside a reserved directory, so a later link there cannot make it an ordinary project.
pub(super) fn belongs(root: &str, owner: &str) -> bool {
    PLACES
        .lock()
        .get(Path::new(root))
        .is_some_and(|held| held == owner)
}

/// Whether the text of `root_dir` is a folder of a member. It does not read the disk, so
/// the store can ask. A start and a read of settings also check the real path.
pub(crate) fn names(root_dir: &Path) -> bool {
    AREAS.lock().iter().any(|area| root_dir.starts_with(area))
}

/// Whether `root_dir` belongs to a member, by its real path and by its given path.
pub(crate) fn owns(root_dir: &Path) -> bool {
    let real = canonicalize(root_dir);
    AREAS.lock().iter().any(|area| {
        root_dir.starts_with(area) || real.as_ref().is_ok_and(|real| real.starts_with(area))
    })
}

/// Refuse a member root that is not its own real path. After the path is
/// resolved nobody could tell that it was the project of a member.
pub(super) fn keep_real(given: &Path, real: &Path) -> io::Result<()> {
    if given != real && owns(given) {
        return Err(not_real());
    }
    Ok(())
}

fn not_real() -> io::Error {
    io::Error::new(
        io::ErrorKind::PermissionDenied,
        "The project of a member must be a real directory apart from the gateway state.",
    )
}

/// The fixed policy of a member: the jail is always on, only the files of the
/// project are open, and there is no network. No configuration takes part, so
/// neither a project file nor a machine setting can relax it.
pub(in crate::host) fn member_policy(
    state: &Path,
    home: &Path,
    root_dir: &Path,
) -> io::Result<Policy> {
    let root = canonicalize(root_dir)?;
    let (state, home) = (canonicalize(state)?, canonicalize(home)?);
    if root != root_dir
        || !root.is_dir()
        || root.starts_with(&state)
        || state.starts_with(&root)
        || home.starts_with(&root)
    {
        return Err(not_real());
    }
    let deny = Rule::literal(state).map_err(io::Error::other)?;
    Ok(Policy {
        enabled: true,
        read_write: vec![root],
        pin_roots: true,
        deny_read: vec![deny.clone()],
        deny_write: vec![deny],
        // An empty allowlist would open every public host.
        network: vis_policy::Network {
            denied_domains: vec!["*".into()],
            ..Default::default()
        },
        ..Policy::default()
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn no_configuration_opens_the_project_of_a_member() {
        let area = Area::new("member-config");
        reserve(&area.at("people")).unwrap();
        let (state, home) = (area.at("state"), area.at("home"));
        let raw = json!({"jail":{"enabled":false,"filesystem":{"read_write":[area.at("alice")]}}});
        let sandboxes = Sandboxes {
            host: Sandbox::read(&raw).unwrap(),
            session: Sandbox::read(&raw).unwrap(),
        };
        let policy = |root: &str| filesystem_policy(&state, &home, &area.at(root), &sandboxes);
        let own = policy("people/bob/files").unwrap();
        assert!(own.enabled);
        assert_eq!(own.read_write, [area.at("people/bob/files")]);
        assert!(own.read_only.is_empty() && own.network.allowed_domains.is_empty());
        // Another way to write the path changes nothing.
        #[cfg(unix)]
        {
            std::os::unix::fs::symlink(area.at("people/bob/files"), area.at("shortcut")).unwrap();
            assert!(owns(&area.at("shortcut")));
            assert!(policy("shortcut").is_err());
        }
        // An ordinary project keeps the settings of the owner.
        assert!(!owns(&area.at("alice")));
        assert!(!policy("alice").unwrap().enabled);
    }

    #[test]
    fn a_member_folder_has_one_owner() {
        let area = Area::new("member-owner");
        reserve(&area.at("people")).unwrap();
        let (bob, eve) = (area.at("people/bob/files"), area.at("people/eve/files"));
        let is_open = |root: &Path, owner: &str| belongs(root.to_str().unwrap(), owner);
        assert!(!is_open(&bob, "bob"), "a folder without an owner is open");
        bind(&bob, "bob").unwrap();
        bind(&bob, "bob").unwrap();
        bind(&eve, "eve").unwrap();
        assert!(is_open(&bob, "bob") && is_open(&eve, "eve"));
        assert!(!is_open(&bob, "eve") && !is_open(&eve, "bob"));
        assert!(bind(&bob, "eve").is_err());
        let inside = bob.join("inside");
        std::fs::create_dir_all(&inside).unwrap();
        for overlap in [&inside, &area.at("people/bob")] {
            assert!(bind(overlap, "eve").is_err(), "{}", overlap.display());
        }
        assert!(bind(&area.at("alice"), "bob").is_err());
        assert!(bind(&area.at("people"), "bob").is_err());
    }

    /// A link in the area of members must not turn into an ordinary project.
    #[cfg(unix)]
    #[test]
    fn a_link_out_of_the_member_area_starts_no_session() {
        let area = Area::new("member-escape");
        reserve(&area.at("people")).unwrap();
        let link = area.at("people/bob/escape");
        std::os::unix::fs::symlink(area.at("alice"), &link).unwrap();
        let start = prepare(
            &area.at("state"),
            Some(link),
            "member-escape".into(),
            &area.at("missing-resources"),
            &Sandboxes::default(),
        );
        let refusal = start.err().unwrap().to_string();
        assert!(refusal.contains("project of a member"), "{refusal}");
    }

    struct Area(PathBuf);
    impl Drop for Area {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    impl Area {
        fn new(name: &str) -> Self {
            let dir = std::env::temp_dir().join(format!("vis-{name}-{}", std::process::id()));
            for part in [
                "home/.npm",
                "state/council",
                "state/logs",
                "alice",
                "people/bob/files",
            ] {
                fs::create_dir_all(dir.join(part)).unwrap();
            }
            fs::create_dir_all(dir.join("people/eve/files")).unwrap();
            for file in [
                "home/notes.txt",
                "state/council/messages.db",
                "state/logs/gateway.log",
                "state/gateway.token",
                "state/state.yml",
                "alice/plan.md",
                "people/eve/files/eve.md",
                "people/bob/files/own.md",
            ] {
                fs::write(dir.join(file), "private").unwrap();
            }
            Self(canonicalize(dir).unwrap())
        }
        fn at(&self, path: &str) -> PathBuf {
            self.0.join(path)
        }
        fn policy(&self) -> io::Result<Policy> {
            member_policy(
                &self.at("state"),
                &self.at("home"),
                &self.at("people/bob/files"),
            )
        }
    }

    #[test]
    fn a_member_policy_opens_only_the_project() {
        let area = Area::new("member-policy");
        let policy = area.policy().unwrap();
        assert!(policy.enabled && !policy.keychain);
        assert_eq!(policy.read_write, [area.at("people/bob/files")]);
        assert!(policy.read_only.is_empty() && policy.process_read.is_empty());
        // The session proxy asks this policy, also for public hosts.
        for host in ["example.com", "1.1.1.1", "localhost"] {
            let asked = policy
                .network
                .decide(host, Some("GET"), Some("/"), Some(443));
            assert!(asked.is_err(), "{host}");
        }
        for root in ["state", "state/council", "", "missing"] {
            let refused = member_policy(&area.at("state"), &area.at("home"), &area.at(root));
            assert!(refused.is_err(), "{root}");
        }
        #[cfg(unix)]
        {
            let link = area.at("link");
            std::os::unix::fs::symlink(area.at("alice"), &link).unwrap();
            assert!(member_policy(&area.at("state"), &area.at("home"), &link).is_err());
        }
    }

    /// Run `script` in the real Seatbelt jail of `policy`.
    #[cfg(target_os = "macos")]
    fn jailed(area: &Area, policy: &Policy, script: &str) -> String {
        use std::io::Read as _;
        let resources = std::env::var_os("VIS_JAIL_TEST_RESOURCES")
            .map(PathBuf::from)
            .expect("Set VIS_JAIL_TEST_RESOURCES to the pinned release resources.");
        let root = area.at("people/bob/files");
        let work = area.at("work");
        fs::create_dir_all(&work).unwrap();
        let profile = policy
            .profile(
                std::slice::from_ref(&root),
                Some(&work),
                vis_policy::Egress::Off,
            )
            .unwrap();
        let scratch = area.at("jail");
        fs::create_dir_all(&scratch).unwrap();
        let launcher = vis_guest::jail::Launcher::new(
            Jail::load(&resources, &scratch).unwrap(),
            {
                let profile = profile.clone();
                move |_: &vis_guest::native::LaunchPurpose| Ok(profile.clone())
            },
            area.0.clone(),
            area.0.clone(),
        );
        let mut command = std::process::Command::new("/bin/sh");
        command
            .current_dir(&root)
            .env("AREA", &area.0)
            .env("WORK", &work)
            .args(["-c", script]);
        let mut pipe = launcher.spawn_pipe(command, &profile).unwrap();
        pipe.child.wait().unwrap();
        let mut out = Vec::new();
        let mut chunk = [0; 4096];
        loop {
            match pipe.stdout.read(&mut chunk) {
                Ok(0) => break,
                Ok(n) => out.extend_from_slice(&chunk[..n]),
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => break,
                Err(e) => panic!("{e}"),
            }
        }
        String::from_utf8(out).unwrap()
    }

    /// The next start resolves the path again. A member who could replace the
    /// project directory could point it at the files of another person.
    #[test]
    #[cfg(target_os = "macos")]
    #[ignore = "needs the pinned macOS jail release resources"]
    fn a_member_process_cannot_replace_the_project_directory() {
        use std::os::unix::fs::MetadataExt;
        let area = Area::new("member-swap");
        let root = area.at("people/bob/files");
        let id = |path: &Path| {
            let meta = path.symlink_metadata().unwrap();
            (meta.dev(), meta.ino(), meta.is_dir())
        };
        let before = id(&root);
        // 488 is renameatx_np, -2 the working directory and 2 an exchange.
        let script = r#"
            root="$AREA/people/bob/files"; other="$AREA/people/bob/FILES"
            try() { if "$@" >/dev/null 2>&1; then echo yes; else echo no; fi; }
            mkdir sub "$WORK/new" && printf x > sub/a && mv sub moved && rm -r moved && echo inside
            perl -e 'my ($a, $b) = ("a", "b"); mkdir $a; mkdir $b; exit(syscall(488, -2, $a, -2, $b, 2) == 0 ? 0 : 1)' && echo native
            try perl -e 'exit(syscall(488, -2, $ARGV[0], -2, $ARGV[1], 2) == 0 ? 0 : 1)' "$root" "$WORK/new"
            try perl -e 'exit(rename($ARGV[0], $ARGV[1]) ? 0 : 1)' "$root" "$WORK/old"
            try perl -e 'exit(rename($ARGV[0], $ARGV[1]) ? 0 : 1)' "$other" "$WORK/old"
            rm -rf "$root"/* "$root"/.[!.]* 2>/dev/null
            try rmdir "$other"
            try rmdir "$root"
            try perl -e 'exit(symlink($ARGV[0], $ARGV[1]) ? 0 : 1)' "$AREA/alice" "$root"
            echo done
        "#;
        let out = jailed(&area, &area.policy().unwrap(), script);
        println!("{out}");
        assert_eq!(id(&root), before);
        assert_eq!(out, "inside\nnative\nno\nno\nno\nno\nno\nno\ndone\n");
    }

    #[test]
    #[cfg(target_os = "macos")]
    #[ignore = "needs the pinned macOS jail release resources"]
    fn a_member_process_reaches_only_the_project() {
        let area = Area::new("member-jail");
        std::os::unix::fs::symlink(area.at("alice"), area.at("people/bob/files/link")).unwrap();
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        let nc = format!("/usr/bin/nc -z -w 2 127.0.0.1 {port}");
        let open = std::process::Command::new("/bin/sh")
            .args(["-c", &nc])
            .status();
        assert!(
            open.unwrap().success(),
            "the probe must work without a jail"
        );
        let script = format!(
            r#"
            try() {{ if ( eval "$1" ) >/dev/null 2>&1; then echo "$2=yes"; else echo "$2=no"; fi; }}
            try 'cat own.md' own_read
            try 'printf x > new.md' own_write
            try 'cat "$AREA/state/council/messages.db"' council_read
            try 'cat "$AREA/state/logs/gateway.log"' logs_read
            try 'cat "$AREA/state/gateway.token"' token_read
            try 'cat "$AREA/state/state.yml"' settings_read
            try 'ls "$AREA/state"' state_list
            try 'cat "$AREA/home/notes.txt"' home_read
            try 'printf x > "$AREA/home/.npm/x"' cache_write
            try 'cat "$AREA/alice/plan.md"' project_read
            try 'cat link/plan.md' link_read
            try 'printf x > link/new.md' link_write
            try 'ls "$AREA/people"' people_list
            try 'cat "$AREA/people/eve/files/eve.md"' other_member_read
            try 'printf x > /tmp/vis-member-probe-{port}' shared_tmp_write
            try '{nc}' loopback
            "#
        );
        // `VIS_MEMBER_PROBE` shows what the ordinary jail of a session leaves open.
        if std::env::var_os("VIS_MEMBER_PROBE").is_some() {
            let raw = Sandbox::read(&json!({"jail":{"enabled":true}})).unwrap();
            let both = Sandboxes {
                host: raw.clone(),
                session: raw,
            };
            let root = area.at("people/bob/files");
            let policy = filesystem_policy(&area.at("state"), &area.at("home"), &root, &both);
            println!("ORDINARY\n{}", jailed(&area, &policy.unwrap(), &script));
        }
        let out = jailed(&area, &area.policy().unwrap(), &script);
        println!("MEMBER\n{out}");
        let rows: Vec<_> = out.lines().collect();
        assert_eq!(rows.len(), 16, "{out}");
        assert_eq!(rows[..2], ["own_read=yes", "own_write=yes"]);
        assert!(rows[2..].iter().all(|row| row.ends_with("=no")), "{out}");
    }
}
