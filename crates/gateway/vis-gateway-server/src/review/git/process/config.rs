//! Git reads repository-local settings even with global settings disabled.
//! Accept data settings only; unknown settings fail closed.

pub(super) fn check(bytes: &[u8], rebases: bool) -> Result<(), String> {
    let text = std::str::from_utf8(bytes).map_err(|_| "Git configuration is not UTF-8")?;
    for row in text.split_terminator('\0') {
        let (key, value) = row.split_once('\n').unwrap_or((row, "true"));
        if (rebases && key.starts_with("merge.") && key.ends_with(".driver"))
            || !allowed(key, value)
        {
            // Do not echo values: remote URLs and config values can contain secrets.
            return Err("Git configuration is not supported by Review. Use Git directly for this repository.".into());
        }
    }
    Ok(())
}

fn allowed(key: &str, value: &str) -> bool {
    match key {
        "core.repositoryformatversion" => matches!(value, "0" | "1"),
        "core.bare" => matches!(value, "false" | "no" | "off" | "0"),
        "core.filemode" | "core.logallrefupdates" | "core.ignorecase" | "core.precomposeunicode"
        | "core.symlinks" | "core.autocrlf" | "core.eol" | "core.abbrev" | "core.safecrlf"
        // These settings are replaced on the command line.
        | "core.hookspath" | "core.fsmonitor" | "core.untrackedcache" | "commit.gpgsign"
        | "user.name" | "user.email" | "init.defaultbranch" | "pull.rebase" | "push.default"
        | "extensions.worktreeconfig" | "rerere.enabled" => true,
        "extensions.objectformat" => matches!(value, "sha1" | "sha256"),
        _ => subsection(key, value),
    }
}

fn subsection(key: &str, value: &str) -> bool {
    let Some((section, rest)) = key.split_once('.') else {
        return false;
    };
    let Some((name, setting)) = rest.rsplit_once('.') else {
        return false;
    };
    match (section, setting) {
        ("branch", "remote" | "pushremote") => value == "." || remote_name(value),
        ("branch", "merge" | "rebase" | "vscode-merge-base" | "description")
        | ("merge", "driver" | "name" | "recursive")
        | ("submodule", "active" | "url") => true,
        ("remote", "url" | "pushurl") => {
            remote_name(name) && !value.is_empty() && !value.chars().any(char::is_control)
        }
        ("remote", "fetch") => {
            remote_name(name) && value == format!("+refs/heads/*:refs/remotes/{name}/*")
        }
        _ => false,
    }
}

pub(in super::super) fn remote_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_alphanumeric())
        && name
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || b"._-".contains(&c))
}

pub(in super::super) fn remote_url(url: &str) -> bool {
    if url.is_empty()
        || url
            .bytes()
            .any(|b| b.is_ascii_control() || b.is_ascii_whitespace() || b == b'\\')
    {
        return false;
    }
    if let Some(address) = url.strip_prefix("https://") {
        return address
            .split_once('/')
            .is_some_and(|(host, path)| host_port(host) && !path.is_empty());
    }
    if let Some(address) = url.strip_prefix("ssh://") {
        return address
            .split_once('/')
            .is_some_and(|(host, path)| ssh_host(host) && !path.is_empty());
    }
    url.split_once(':')
        .is_some_and(|(host, path)| !path.starts_with(':') && !path.is_empty() && ssh_host(host))
}

fn ssh_host(host: &str) -> bool {
    if let Some((user, host)) = host.split_once('@') {
        remote_name(user) && host_port(host)
    } else {
        host_port(host)
    }
}

fn host_port(address: &str) -> bool {
    let host = if let Some((host, port)) = address.split_once(':') {
        if port.parse::<u16>().map_or(true, |port| port == 0) {
            return false;
        }
        host
    } else {
        address
    };
    remote_name(host)
}
