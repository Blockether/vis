//! Bind the distribution interpreter with a private, offline probe on Identity gateways.

use super::system::identity as distribution;
use super::{
    Candidate, Descriptor, InterpreterCache, Key, Kind, PROBE_TIMEOUT, Package, ProbeStamp, SYSTEM,
    SystemInterpreter, cached_interpreter, candidates, real_path, select, setting,
    system_interpreter,
};
use serde_json::Value;
use std::{
    io,
    path::Path,
    sync::{Arc, LazyLock, Mutex, PoisonError},
    time::Instant,
};
use vis_policy::Profile;
use vis_tools::jail::{Jail, Launcher};

static CACHE: LazyLock<Mutex<InterpreterCache>> = LazyLock::new(Mutex::default);

pub(super) fn supports(descriptor: &Descriptor) -> bool {
    descriptor.id == SYSTEM
        && descriptor.language == SYSTEM
        && descriptor.session.is_some()
        && descriptor
            .interpreter
            .as_ref()
            .is_some_and(|spec| spec.token == SYSTEM)
}

pub(super) fn bind(package: Arc<Package>, raw: &Value) -> io::Result<Arc<Package>> {
    let minimum = package
        .descriptor()
        .interpreter
        .as_ref()
        .and_then(vis_contract::package::Interpreter::minimum)
        .ok_or_else(|| io::Error::other("Invalid system interpreter minimum version."))?;
    let configured = setting(SYSTEM, raw)?;
    if let Some(path) = configured.as_deref()
        && !distribution::allowed_launcher(path)
    {
        return Err(distribution::untrusted_installation());
    }
    let key = Key {
        minimum,
        configured,
    };
    let mut cache = CACHE.lock().unwrap_or_else(PoisonError::into_inner);
    let interpreter = if let Some(cached) = cached_interpreter(&cache, &key) {
        Arc::clone(cached)
    } else {
        cache.remove(&key);
        let resources = super::super::gateway_resources()?;
        let (_, directory) = super::super::jailed_scratch()?;
        let scratch = super::super::ScratchDir(directory);
        let jail = Jail::load(&resources, &scratch.0)?;
        let launcher = Launcher::new(
            jail,
            |_: &_| Ok(Profile::default()),
            scratch.0.clone(),
            scratch.0.clone(),
        );
        let paths = candidates(key.configured.as_deref(), || {
            distribution::candidates()
                .into_iter()
                .map(|path| Candidate {
                    path,
                    launcher: false,
                })
                .collect()
        });
        let mut stamp = None;
        let interpreter = select(Kind::BuiltIn, SYSTEM, minimum, paths, |candidate| {
            stamp = ProbeStamp::read(&candidate.path, true);
            probe(&launcher, &scratch.0, candidate)
        })
        .map_err(io::Error::other)?;
        let interpreter = Arc::new(interpreter);
        if let Some(stamp) = stamp
            && stamp.binary.executable == interpreter.executable()
            && ProbeStamp::read(&stamp.binary.path, true).as_ref() == Some(&stamp)
        {
            cache.insert(key, (stamp, Arc::clone(&interpreter)));
        }
        interpreter
    };
    Ok(Arc::new(
        Arc::unwrap_or_clone(package).with_interpreter(interpreter),
    ))
}

fn probe(
    launcher: &Launcher,
    scratch: &Path,
    candidate: &Candidate,
) -> io::Result<Option<SystemInterpreter>> {
    let executable = match real_path(&candidate.path, Path::is_file) {
        Ok(path) => path,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    };
    let installation = distribution::Installation::of(executable)?;
    let mut command = installation.probe_command();
    command.env_clear().current_dir(scratch);
    let profile = Profile {
        read_only: vec![installation.read_only().to_owned()],
        exec_root: Some(installation.exec_root().to_owned()),
        exec_files: installation.exec_files().to_vec(),
        explicit_env: true,
        ..Profile::default()
    };
    let (output, status) = launcher.confined_output(
        command,
        &profile,
        Instant::now()
            .checked_add(PROBE_TIMEOUT)
            .ok_or_else(|| io::Error::other("Invalid interpreter probe deadline"))?,
        16 * 1024,
    )?;
    if !status.success() {
        return Err(io::Error::other(format!(
            "Jailed system interpreter probe returned {status}."
        )));
    }
    let probe_json = String::from_utf8(output).map_err(io::Error::other)?;
    let info = installation.decode_probe(&probe_json)?;
    Ok(Some(system_interpreter(info, probe_json)))
}
