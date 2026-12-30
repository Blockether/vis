use super::*;
use std::{
    env,
    fs::DirBuilder,
    os::unix::fs::{DirBuilderExt, MetadataExt, PermissionsExt},
};
use vis_codec::etag::Sha256Hex;
use vis_contract::env::Var;
use vis_contract::extension::HomeMode;

const BASE: [Var; 6] = [
    Var::Lang,
    Var::LcAll,
    Var::LcCtype,
    Var::Tz,
    Var::User,
    Var::LogName,
];
const SYSTEM_PATH: [&str; 4] = ["/usr/bin", "/bin", "/usr/sbin", "/sbin"];
fn private_dir(parent: &Path, name: &str) -> io::Result<PathBuf> {
    let path = parent.join(name);
    match DirBuilder::new().mode(0o700).create(&path) {
        Ok(()) => (),
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        Err(error) => return Err(error),
    }
    approval::real_dir(&path)?;
    let meta = fs::metadata(&path)?;
    // SAFETY: geteuid has no preconditions.
    if meta.permissions().mode() & 0o777 != 0o700 || meta.uid() != unsafe { libc::geteuid() } {
        return Err(io::Error::other(format!(
            "Host program directory must be private (mode 0700, owned by this user): {}",
            path.display()
        )));
    }
    Ok(path)
}

/// The private temporary directory of one program of one package, reused across
/// calls. A Unix socket path must stay under 104 bytes on macOS, so it lives in
/// `/tmp` with a short name derived from the private host directory.
pub(in super::super) fn private_tmp(host: &Path) -> io::Result<PathBuf> {
    let mut hash = Sha256Hex::default();
    hash.update(host.as_os_str().as_encoded_bytes());
    let digest = hash.finish();
    private_dir(
        &fs::canonicalize("/tmp")?,
        &format!("vis-{}", digest.get(..12).unwrap_or(&digest)),
    )
}

/// The directories of one approved program.
pub(in super::super) struct Dirs {
    pub host: PathBuf,
    pub home: PathBuf,
    pub tmp: PathBuf,
    /// Host-only call files; not inside the jail.
    pub io: PathBuf,
}

impl Dirs {
    pub(in super::super) fn open(approved: &Approved, pin: &Program) -> io::Result<Self> {
        let state = fs::canonicalize(&approved.state)?;
        let host = private_dir(&private_dir(&state, "host")?, &pin.name)?;
        let home = match pin.home {
            HomeMode::Private => private_dir(&host, "home")?,
            HomeMode::User => {
                fs::canonicalize(&approved.user_home).unwrap_or_else(|_| approved.user_home.clone())
            }
        };
        Ok(Self {
            tmp: private_tmp(&host)?,
            io: private_dir(&host, "io")?,
            home,
            host,
        })
    }
}

fn cwd(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    requested: Option<&Path>,
) -> io::Result<PathBuf> {
    let fallback = if pin.jail {
        &dirs.home
    } else {
        approved.session_root.as_ref().unwrap_or(&dirs.host)
    };
    let real = fs::canonicalize(requested.unwrap_or(fallback))?;
    let roots = [
        Some(dirs.host.as_path()),
        Some(dirs.home.as_path()),
        Some(dirs.tmp.as_path()),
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
        "The host-exec working directory must be inside the session root, package state directory or the program's private directories.",
    ))
}

/// The command of one call. It gets no variable of the gateway beyond the locale,
/// the user name and the names that the review approved.
pub(super) fn command(
    approved: &Approved,
    pin: &Program,
    dirs: &Dirs,
    input: &HostExec,
    network: &BTreeMap<String, String>,
) -> io::Result<Command> {
    let parent = pin
        .path
        .parent()
        .ok_or_else(|| io::Error::other("Approved program has no parent directory."))?;
    let path =
        env::join_paths(std::iter::once(parent).chain(SYSTEM_PATH.into_iter().map(Path::new)))
            .map_err(io::Error::other)?;
    let inherited = BASE
        .map(Var::name)
        .into_iter()
        .chain(pin.env.iter().map(String::as_str))
        .filter_map(|key| vis_contract::env::read(key).map(|value| (key, value)));
    let mut command = Command::new(&pin.path);
    command
        .args(input.args.iter().flatten())
        .current_dir(cwd(
            approved,
            pin,
            dirs,
            input.cwd.as_deref().map(Path::new),
        )?)
        .env_clear()
        .env(Var::Home, &dirs.home)
        .env(Var::Path, path)
        .env(Var::TmpDir, &dirs.tmp);
    // Chromium on macOS ignores TMPDIR and puts its singleton socket in the
    // per-user temp folder, which the jail does not grant.
    #[cfg(target_os = "macos")]
    command.env(Var::ChromiumTmpDir, &dirs.tmp);
    command
        .envs(crate::shell_profile::config_dirs(&dirs.home))
        .envs(inherited)
        .envs(input.env.iter().flatten())
        .envs(network);
    Ok(command)
}
