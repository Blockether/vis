use super::*;
use std::{
    env,
    fs::{self, DirBuilder},
    os::unix::fs::{DirBuilderExt, PermissionsExt},
};

const BASE: [&str; 6] = ["LANG", "LC_ALL", "LC_CTYPE", "TZ", "USER", "LOGNAME"];
const SYSTEM_PATH: [&str; 4] = ["/usr/bin", "/bin", "/usr/sbin", "/sbin"];
const XDG: [(&str, &str); 4] = [
    ("XDG_CONFIG_HOME", ".config"),
    ("XDG_CACHE_HOME", ".cache"),
    ("XDG_DATA_HOME", ".local/share"),
    ("XDG_STATE_HOME", ".local/state"),
];

fn private_dir(parent: &Path, name: &str) -> io::Result<PathBuf> {
    let path = parent.join(name);
    match DirBuilder::new().mode(0o700).create(&path) {
        Ok(()) => (),
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        Err(error) => return Err(error),
    }
    approval::real_dir(&path)?;
    if fs::metadata(&path)?.permissions().mode() & 0o777 != 0o700 {
        return Err(io::Error::other(format!(
            "Host program directory must have mode 0700: {}",
            path.display()
        )));
    }
    Ok(path)
}

fn cwd(approved: &Approved, host: &Path, requested: Option<&Path>) -> io::Result<PathBuf> {
    let fallback = approved.session_root.as_deref().unwrap_or(host);
    let real = fs::canonicalize(requested.unwrap_or(fallback))?;
    let roots = [
        Some(host),
        Some(approved.state.as_path()),
        approved.session_root.as_deref(),
    ];
    if real.is_dir()
        && roots
            .into_iter()
            .flatten()
            .filter_map(|root| fs::canonicalize(root).ok())
            .any(|root| real.starts_with(root))
    {
        return Ok(real);
    }
    Err(io::Error::other(
        "The host-exec working directory must be inside the session root, package state directory or private host directory.",
    ))
}

pub(super) fn command(
    approved: &Approved,
    pin: &UnjailedProgram,
    input: &Request,
) -> io::Result<Command> {
    let state = fs::canonicalize(&approved.state)?;
    let host = private_dir(&private_dir(&state, "host")?, &pin.name)?;
    let tmp = private_dir(&host, "tmp")?;
    let home = match pin.home {
        HomeMode::Private => private_dir(&host, "home")?,
        HomeMode::User => approved.user_home.clone(),
    };
    let parent = pin
        .path
        .parent()
        .ok_or_else(|| io::Error::other("Approved program has no parent directory."))?;
    let path =
        env::join_paths(std::iter::once(parent).chain(SYSTEM_PATH.into_iter().map(Path::new)))
            .map_err(io::Error::other)?;
    let inherited = BASE
        .into_iter()
        .chain(pin.env.iter().map(String::as_str))
        .filter_map(|key| env::var_os(key).map(|value| (key, value)));
    let mut command = Command::new(&pin.path);
    command
        .args(&input.args)
        .current_dir(cwd(approved, &host, input.cwd.as_deref())?)
        .env_clear()
        .env("HOME", &home)
        .env("PATH", path)
        .env("TMPDIR", tmp)
        .envs(XDG.map(|(key, subdir)| (key, home.join(subdir))))
        .envs(inherited)
        .envs(&input.env)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    Ok(command)
}
