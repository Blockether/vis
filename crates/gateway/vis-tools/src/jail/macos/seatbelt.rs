//! Compile a live-path policy in the fixed Seatbelt rule order.

use crate::jail::abi::invalid;
use crate::jail::files::real_or_missing;
use std::{
    collections::BTreeSet,
    ffi::{CStr, CString},
    io,
    path::Path,
};
use vis_policy::{Egress, Profile, Rule};

pub(crate) const SYSTEM: &[&str] = &[
    "/usr",
    "/bin",
    "/sbin",
    "/System",
    "/Library",
    "/private/var/db/dyld",
    "/private/var/select",
    "/private/etc",
    "/opt/homebrew",
    "/usr/local",
    "/opt/local",
    // The /usr/bin developer shims (git, make, clang) find the tools here.
    "/private/var/db/xcode_select_link",
    "/Applications/Xcode.app",
    "/Applications/Xcode-beta.app",
];
const WORKER_SYSTEM: &[&str] = &[
    "/usr/lib",
    "/System/Library",
    "/private/var/db/dyld",
    "/private/etc",
];
const METADATA: &[&str] = &[
    "/",
    "/Users",
    "/Volumes",
    "/private",
    "/opt",
    "/etc",
    "/var",
    "/tmp",
    "/home",
    "/dev",
    "/Applications",
];
const MARK: &str = "com.blockether.vis.jail";
/// System services a headless host program such as Chromium looks up.
const PROGRAM_SERVICES: &[&str] = &[
    "com.apple.cfprefsd.daemon",
    "com.apple.cfprefsd.agent",
    "com.apple.system.opendirectoryd.libinfo",
    "com.apple.system.opendirectoryd.membership",
    "com.apple.fonts",
    "com.apple.FontObjectsServer",
    "com.apple.logd",
    "com.apple.system.logger",
    "com.apple.diagnosticd",
    "com.apple.system.notification_center",
    "com.apple.distributed_notifications@Uv3",
    "com.apple.lsd.mapdb",
    "com.apple.CoreServices.coreservicesd",
    "com.apple.coreservices.launchservicesd",
    "com.apple.SecurityServer",
    "com.apple.trustd",
    "com.apple.trustd.agent",
    "com.apple.ocspd",
    "com.apple.dnssd.service",
    "com.apple.SystemConfiguration.configd",
    "com.apple.SystemConfiguration.DNSConfiguration",
    "com.apple.networkd",
    "com.apple.symptomsd",
    "com.apple.usymptomsd",
    "com.apple.analyticsd",
    "com.apple.powerlog.plxpclogger.xpc",
    "com.apple.system.DirectoryService.libinfo_v1",
    "com.apple.bsd.dirhelper",
    "com.apple.containermanagerd",
    "com.apple.CoreDisplay.master",
    "com.apple.audio.audiohald",
    "com.apple.audio.coreaudiod",
];

/// A direct native operation is a leaf, not a session or a host program.
/// Do not inherit system.sb, session grants, shell rules or permission to fork.
pub(crate) fn leaf(entry: &Path, run: &Path, owner: &CStr) -> io::Result<CString> {
    let entry = quote(text(entry)?)?;
    let run = quote(text(run)?)?;
    let owner = quote(owner.to_str().map_err(io::Error::other)?)?;
    let rules = format!(
        r#"(version 1)(import "dyld-support.sb")(deny default)(deny process-fork)
        (deny sysctl-read)(deny process-info*)
        (allow mach-lookup (global-name "{MARK}")(global-name {owner}))
        (allow process-exec (literal {entry}))
        (allow file-map-executable (literal {entry})(subpath "/usr/lib")(subpath "/System/Library"))
        (allow file-read* (literal {entry})(subpath "/usr/lib")(subpath "/System/Library")
            (subpath "/private/var/db/dyld")(literal "/dev/urandom"))
        (allow file-read* file-write* (subpath {run})(literal "/dev/null"))"#
    );
    CString::new(rules).map_err(|_| invalid("Invalid leaf profile"))
}

pub(crate) fn compile(
    profile: &Profile,
    owner: &CStr,
    home: &Path,
    temp: &Path,
) -> io::Result<CString> {
    let mut sb = String::from(
        "(version 1)(import \"system.sb\")(deny default)(allow process-fork)(allow sysctl-read)(allow signal (target same-sandbox))(allow ipc-posix-sem)",
    );
    let system = if let Some(root) = &profile.exec_root {
        sb.push_str("(deny process-exec*)(allow process-exec");
        filters(&mut sb, "subpath", [text(root)?])?;
        for path in &profile.exec_files {
            filters(&mut sb, "literal", [text(path)?])?;
        }
        sb.push(')');
        WORKER_SYSTEM
    } else {
        sb.push_str("(allow process-exec)");
        SYSTEM
    };
    sb.push_str(&format!(
        "(allow mach-lookup (global-name {})(global-name {}))",
        quote(MARK)?,
        quote(owner.to_str().map_err(io::Error::other)?)?
    ));
    sb.push_str(r#"(allow file-ioctl (literal "/dev/tty")(regex #"^/dev/ttys[0-9]+$"))"#);
    if profile.program {
        program(&mut sb, profile.display, owner)?;
    }
    let mut metadata: BTreeSet<String> = METADATA.iter().map(|p| (*p).to_owned()).collect();
    if profile.program {
        metadata.insert("/private/tmp".to_owned());
    }
    metadata.extend([text(home)?.to_owned(), text(temp)?.to_owned()]);
    let (mut ro, mut rw, mut leaves) = (BTreeSet::new(), BTreeSet::new(), BTreeSet::new());
    for path in &profile.read_write {
        grant_path(path, true, &mut rw, &mut leaves, &mut metadata)?;
    }
    let user_keychain = home.join("Library/Keychains");
    let keychains = profile
        .keychain
        .then_some([user_keychain.as_path(), Path::new("/Library/Keychains")]);
    for path in profile
        .read_only
        .iter()
        .map(|p| p.as_path())
        .chain(keychains.into_iter().flatten())
    {
        grant_path(path, false, &mut ro, &mut leaves, &mut metadata)?;
    }
    if profile.keychain {
        sb.push_str(r#"(allow mach-lookup (global-name "com.apple.SecurityServer")(global-name "com.apple.ocspd")(global-name "com.apple.trustd.agent"))"#);
    }
    sb.push_str("(allow file-read-metadata");
    filters(&mut sb, "literal", &metadata)?;
    filters(
        &mut sb,
        "subpath",
        system
            .iter()
            .copied()
            .chain(ro.iter().chain(&rw).map(String::as_str)),
    )?;
    sb.push(')');
    sb.push_str("(allow file-read*");
    filters(
        &mut sb,
        "subpath",
        system.iter().copied().chain(ro.iter().map(String::as_str)),
    )?;
    filters(
        &mut sb,
        "literal",
        ["/dev/null", "/dev/zero", "/dev/random", "/dev/urandom"],
    )?;
    sb.push(')');
    sb.push_str("(allow file-read* file-write*");
    filters(
        &mut sb,
        "literal",
        ["/dev/null", "/dev/tty", "/dev/stdout", "/dev/stderr"]
            .into_iter()
            .chain(leaves.iter().map(String::as_str)),
    )?;
    filters(&mut sb, "subpath", &rw)?;
    sb.push(')');
    // The next start resolves a grant again. A process that could replace the
    // granted directory with a link would choose what that start opens.
    for root in &rw {
        let nested = Path::new(root)
            .ancestors()
            .skip(1)
            .any(|parent| parent.to_str().is_some_and(|parent| rw.contains(parent)));
        if profile.pin_roots && !nested && Path::new(root).is_dir() {
            sb.push_str("(deny file-write-unlink");
            filters(&mut sb, "literal", [root])?;
            sb.push(')');
        }
    }
    deny(
        &mut sb,
        "file-write*",
        profile.deny_write.iter().chain(&profile.deny_read),
    )?;
    deny(&mut sb, "file-read*", &profile.deny_read)?;
    deny(&mut sb, "process-exec*", &profile.deny_exec)?;
    network(&mut sb, profile)?;
    if !profile.unix_connect.is_empty() {
        sb.push_str("(allow network-outbound (remote unix-socket");
        for socket in &profile.unix_connect {
            let socket = socket
                .canonicalize()
                .map_err(|e| path_error("canonicalize socket", socket, &e))?;
            filters(&mut sb, "path", [text(&socket)?])?;
        }
        sb.push_str("))");
    }
    for dir in &profile.unix_socket_dirs {
        let dir = dir
            .canonicalize()
            .map_err(|e| path_error("canonicalize socket directory", dir, &e))?;
        let escaped = quote(text(&dir)?)?;
        sb.push_str(&format!("(allow network-bind (local unix-socket (subpath {escaped})))(allow network-outbound (remote unix-socket (subpath {escaped})))"));
    }
    CString::new(sb).map_err(|_| invalid("Jail profile contains a zero byte"))
}

/// Rules a host program needs on top of its file grants: shared memory, Mach services, IOKit.
fn program(sb: &mut String, display: bool, owner: &CStr) -> io::Result<()> {
    sb.push_str("(allow user-preference-read)(allow ipc-posix-shm*)(allow mach-register)(allow iokit-open)(allow iokit-get-properties)");
    if display {
        // The jail ends its processes by owner: it must keep the control name denied.
        let control = format!("{}.control", owner.to_str().map_err(io::Error::other)?);
        sb.push_str("(allow mach-lookup)(deny mach-lookup (global-name ");
        sb.push_str(&quote(&control)?);
        sb.push_str("))");
        return Ok(());
    }
    sb.push_str("(allow mach-lookup");
    for name in PROGRAM_SERVICES {
        sb.push_str(&format!("(global-name \"{name}\")"));
    }
    sb.push_str(r#"(global-name-regex #"^org\.chromium\."))"#);
    Ok(())
}

fn text(path: &Path) -> io::Result<&str> {
    if !path.is_absolute() {
        return Err(invalid("Jail profile path is not absolute"));
    }
    path.to_str()
        .ok_or_else(|| invalid("Jail profile path is not UTF-8"))
}

fn quote(value: &str) -> io::Result<String> {
    if value.chars().any(|c| c.is_control()) {
        return Err(invalid("Jail profile contains a control character"));
    }
    Ok(format!(
        "\"{}\"",
        value.replace('\\', "\\\\").replace('"', "\\\"")
    ))
}

fn filters(
    sb: &mut String,
    selector: &str,
    paths: impl IntoIterator<Item = impl AsRef<str>>,
) -> io::Result<()> {
    for path in paths {
        sb.push_str(&format!("({selector} {})", quote(path.as_ref())?));
    }
    Ok(())
}

fn ancestors(path: &Path, metadata: &mut BTreeSet<String>) -> io::Result<()> {
    for piece in path.ancestors().skip(1) {
        metadata.insert(text(piece)?.to_owned());
    }
    Ok(())
}

fn path_error(operation: &str, path: &Path, error: &io::Error) -> io::Error {
    io::Error::new(
        error.kind(),
        format!(
            "Seatbelt {operation} {}: {error}",
            path.to_string_lossy().escape_debug()
        ),
    )
}

fn grant_path(
    path: &Path,
    write: bool,
    roots: &mut BTreeSet<String>,
    leaves: &mut BTreeSet<String>,
    metadata: &mut BTreeSet<String>,
) -> io::Result<()> {
    text(path)?;
    if path
        .components()
        .any(|part| matches!(part, std::path::Component::ParentDir))
    {
        return Err(invalid("Jail grant path is not normalized"));
    }
    match path.canonicalize() {
        Ok(resolved) => {
            for link in path
                .ancestors()
                .filter(|part| part.symlink_metadata().is_ok_and(|m| m.is_symlink()))
            {
                metadata.insert(text(link)?.to_owned());
                ancestors(link, metadata)?;
            }
            ancestors(&resolved, metadata)?;
            roots.insert(text(&resolved)?.to_owned());
        }
        Err(error) if error.kind() == io::ErrorKind::NotFound && write => {
            if path.symlink_metadata().is_ok() {
                return Err(invalid("Cannot grant writes to a broken symbolic link"));
            }
            // Resolve an existing parent now. This rule allows only the missing leaf.
            let parent = path.parent().ok_or(error)?;
            let parent = parent
                .canonicalize()
                .map_err(|e| path_error("canonicalize write parent", parent, &e))?;
            let leaf = parent.join(
                path.file_name()
                    .ok_or_else(|| invalid("Jail grant has no final name"))?,
            );
            ancestors(&leaf, metadata)?;
            leaves.insert(text(&leaf)?.to_owned());
        }
        Err(error) if error.kind() == io::ErrorKind::NotFound => {}
        Err(error) => {
            let operation = if write {
                "canonicalize write grant"
            } else {
                "canonicalize read grant"
            };
            return Err(path_error(operation, path, &error));
        }
    }
    Ok(())
}

fn deny<'a>(
    sb: &mut String,
    operation: &str,
    rules: impl IntoIterator<Item = &'a Rule>,
) -> io::Result<()> {
    let mut targets = BTreeSet::new();
    for rule in rules {
        let resolved = real_or_missing(rule.root())
            .map_err(|e| path_error("resolve deny rule", rule.root(), &e))?;
        if rule.is_glob() {
            let tail = Path::new(rule.as_str())
                .strip_prefix(rule.root())
                .map_err(io::Error::other)?;
            let tail = tail
                .to_str()
                .ok_or_else(|| invalid("Jail deny pattern is not UTF-8"))?;
            for prefix in [rule.root(), &resolved] {
                let mut pattern =
                    format!("^{}/", regex_literal(text(prefix)?.trim_end_matches('/')));
                pattern.push_str(&glob(tail));
                pattern.push_str("($|/)");
                if pattern.chars().any(|c| c.is_control()) {
                    return Err(invalid("Jail deny pattern has a control character"));
                }
                targets.insert(format!("(regex #\"{}\")", pattern.replace('"', "\\\"")));
            }
        } else {
            targets.insert(format!("(subpath {})", quote(rule.as_str())?));
            targets.insert(format!("(subpath {})", quote(text(&resolved)?)?));
        }
    }
    if !targets.is_empty() {
        sb.push_str(&format!(
            "(deny {operation}{})",
            targets.into_iter().collect::<String>()
        ));
    }
    Ok(())
}

fn regex_literal(text: &str) -> String {
    let mut result = String::new();
    for c in text.chars() {
        if "\\.+^$|()[]{}*?".contains(c) {
            result.push('\\');
        }
        result.push(c);
    }
    result
}

fn glob(text: &str) -> String {
    let mut chars = text.chars().peekable();
    let mut result = String::new();
    let mut braces = false;
    while let Some(c) = chars.next() {
        match c {
            // `**/` matches zero or more whole directories.
            '*' if chars.next_if_eq(&'*').is_some() => {
                if chars.next_if_eq(&'/').is_some() {
                    result.push_str("(.*/)?");
                } else {
                    result.push_str(".*");
                }
            }
            '*' => result.push_str("[^/]*"),
            '?' => result.push_str("[^/]"),
            '{' => {
                braces = true;
                result.push('(');
            }
            '}' if braces => {
                braces = false;
                result.push(')');
            }
            ',' if braces => result.push('|'),
            '[' => {
                result.push('[');
                if chars.next_if_eq(&'!').is_some() {
                    result.push('^');
                }
                let mut first = true;
                for item in chars.by_ref() {
                    result.push(item);
                    if item == ']' && !first {
                        break;
                    }
                    first = false;
                }
            }
            '\\' => {
                if let Some(item) = chars.next() {
                    result.push_str(&regex_literal(&item.to_string()));
                }
            }
            _ => result.push_str(&regex_literal(&c.to_string())),
        }
    }
    result
}

fn network(sb: &mut String, profile: &Profile) -> io::Result<()> {
    if profile.egress == Egress::Open {
        sb.push_str("(allow network*)");
        return Ok(());
    }
    sb.push_str(r#"(deny network*)(allow network-bind (local ip))(allow network-inbound (local ip "localhost:*"))"#);
    let inbound = profile.inbound.iter().copied().collect::<BTreeSet<_>>();
    for port in inbound {
        if port == 0 {
            return Err(invalid("Jail inbound port must not be zero"));
        }
        sb.push_str(&format!("(allow network-inbound (local ip \"*:{port}\"))"));
    }
    if let Egress::Proxy {
        port,
        loopback,
        loopback_deny,
    } = &profile.egress
    {
        if *port == 0 {
            return Err(invalid("Jail proxy port must not be zero"));
        }
        sb.push_str(&format!(
            "(allow network-outbound (remote ip \"localhost:{port}\"))"
        ));
        if *loopback {
            sb.push_str(r#"(allow network-outbound (remote ip "localhost:*"))"#);
            for denied in loopback_deny.iter().filter(|denied| *denied != port) {
                sb.push_str(&format!(
                    "(deny network-outbound (remote ip \"localhost:{denied}\"))"
                ));
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{compile, glob};
    use vis_policy::Profile;

    #[test]
    fn grant_failure_names_operation_path_and_errno() {
        let temp = tempfile::tempdir().unwrap();
        let link = temp.path().join("loop\nname");
        std::os::unix::fs::symlink(&link, &link).unwrap();
        let error = super::grant_path(
            &link,
            false,
            &mut Default::default(),
            &mut Default::default(),
            &mut Default::default(),
        )
        .unwrap_err();
        let message = error.to_string();
        assert!(message.contains("canonicalize read grant"), "{message}");
        assert!(message.contains(&link.to_string_lossy().escape_debug().to_string()));
        assert!(!message.contains('\n'));
        assert!(message.contains(&format!("os error {}", libc::ELOOP)));
    }

    #[test]
    fn program_profiles_add_services_and_display_opens_every_service() {
        let temp = tempfile::tempdir().unwrap();
        let home = temp.path().canonicalize().unwrap();
        let owner = c"com.blockether.vis.jail.test";
        let plain = compile(&Profile::default(), owner, &home, &home).unwrap();
        let plain = plain.to_str().unwrap();
        assert!(!plain.contains("ipc-posix-shm") && !plain.contains("org\\.chromium"));
        let program = Profile {
            program: true,
            ..Profile::default()
        };
        let headless = compile(&program, owner, &home, &home).unwrap();
        let headless = headless.to_str().unwrap();
        for rule in [
            "(allow ipc-posix-shm*)",
            "(allow mach-register)",
            "(global-name \"com.apple.trustd\")",
            r#"(global-name-regex #"^org\.chromium\.")"#,
            "(literal \"/private/tmp\")",
        ] {
            assert!(headless.contains(rule), "{rule}");
        }
        assert!(!headless.contains("(allow mach-lookup)"));
        let display = Profile {
            display: true,
            ..program
        };
        let windows = compile(&display, owner, &home, &home).unwrap();
        let windows = windows.to_str().unwrap();
        // The jail finds its processes by this denied name, so every service but it opens.
        let opened = windows.find("(allow mach-lookup)").unwrap();
        let control = r#"(deny mach-lookup (global-name "com.blockether.vis.jail.test.control"))"#;
        assert!(
            windows.find(control).is_some_and(|at| at > opened),
            "{windows}"
        );
    }

    #[test]
    fn a_double_star_slash_matches_zero_or_more_directories() {
        for (pattern, expected) in [
            ("**/.env*", r"(.*/)?\.env[^/]*"),
            ("src/**/a?.txt", r"src/(.*/)?a[^/]\.txt"),
            ("cache/**", "cache/.*"),
        ] {
            assert_eq!(glob(pattern), expected, "{pattern}");
        }
    }
}
