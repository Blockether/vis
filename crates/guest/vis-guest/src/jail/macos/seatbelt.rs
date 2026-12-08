//! Compile a live-path policy in the fixed Seatbelt rule order.

use crate::jail::abi::invalid;
use crate::jail::files::real_or_missing;
use std::{
    collections::BTreeSet,
    ffi::{CStr, CString},
    fmt::Write,
    io,
    path::Path,
};
use vis_policy::{Egress, Profile, Rule};

const SYSTEM: &[&str] = &[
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
    write!(
        sb,
        "(allow mach-lookup (global-name {})(global-name {}))",
        quote(MARK)?,
        quote(owner.to_str().map_err(io::Error::other)?)?
    )
    .unwrap();
    sb.push_str(r#"(allow file-ioctl (literal "/dev/tty")(regex #"^/dev/ttys[0-9]+$"))"#);
    // xcrun keeps its lookup cache in the per-user temp folder, not in TMPDIR.
    sb.push_str(
        r#"(allow file-read* file-write* (regex #"^/private/var/folders/[^/]+/[^/]+/T/xcrun_db"))"#,
    );
    let mut metadata: BTreeSet<String> = METADATA.iter().map(|p| (*p).to_owned()).collect();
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
            let socket = socket.canonicalize()?;
            filters(&mut sb, "path", [text(&socket)?])?;
        }
        sb.push_str("))");
    }
    for dir in &profile.unix_socket_dirs {
        let dir = dir.canonicalize()?;
        let escaped = quote(text(&dir)?)?;
        write!(sb, "(allow network-bind (local unix-socket (subpath {escaped})))(allow network-outbound (remote unix-socket (subpath {escaped})))").unwrap();
    }
    CString::new(sb).map_err(|_| invalid("Jail profile contains a zero byte"))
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
        write!(sb, "({selector} {})", quote(path.as_ref())?).unwrap();
    }
    Ok(())
}

fn ancestors(path: &Path, metadata: &mut BTreeSet<String>) -> io::Result<()> {
    for piece in path.ancestors().skip(1) {
        metadata.insert(text(piece)?.to_owned());
    }
    Ok(())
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
            let parent = path.parent().ok_or(error)?.canonicalize()?;
            let leaf = parent.join(
                path.file_name()
                    .ok_or_else(|| invalid("Jail grant has no final name"))?,
            );
            ancestors(&leaf, metadata)?;
            leaves.insert(text(&leaf)?.to_owned());
        }
        Err(error) if error.kind() == io::ErrorKind::NotFound => {}
        Err(error) => return Err(error),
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
        if rule.is_glob() {
            let tail = Path::new(rule.as_str())
                .strip_prefix(rule.root())
                .map_err(io::Error::other)?;
            let tail = tail
                .to_str()
                .ok_or_else(|| invalid("Jail deny pattern is not UTF-8"))?;
            let prefix = real_or_missing(rule.root())?;
            for prefix in [rule.root(), &prefix] {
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
            let target = real_or_missing(rule.root())?;
            targets.insert(format!("(subpath {})", quote(rule.as_str())?));
            targets.insert(format!("(subpath {})", quote(text(&target)?)?));
        }
    }
    if !targets.is_empty() {
        write!(
            sb,
            "(deny {operation}{})",
            targets.into_iter().collect::<String>()
        )
        .unwrap();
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
        write!(sb, "(allow network-inbound (local ip \"*:{port}\"))").unwrap();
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
        write!(
            sb,
            "(allow network-outbound (remote ip \"localhost:{port}\"))"
        )
        .unwrap();
        if *loopback {
            sb.push_str(r#"(allow network-outbound (remote ip "localhost:*"))"#);
            for denied in loopback_deny.iter().filter(|denied| *denied != port) {
                write!(
                    sb,
                    "(deny network-outbound (remote ip \"localhost:{denied}\"))"
                )
                .unwrap();
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::glob;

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
