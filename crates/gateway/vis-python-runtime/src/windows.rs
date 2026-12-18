use std::{io, path::Path};

/// Python 3.13 and newer give `os.mkdir(mode=0o700)`, and so `tempfile.mkdtemp`,
/// an ACL for the user alone. An AppContainer process then cannot use the
/// folder it made, which breaks pip and pytest. The shim keeps the default ACL.
/// No AppContainer may open the NUL device, so `os.devnull` names a file of
/// this process instead. Then the shim loads any other `sitecustomize`.
const PYTHON_SHIM: &str = "\
# Written by Vis for Python in the Windows jail.
import os, sys

_vis_mkdir = os.mkdir


def _mkdir(path, mode=0o777, *, dir_fd=None):
    return _vis_mkdir(path, 0o777 if mode == 0o700 else mode, dir_fd=dir_fd)


os.mkdir = _mkdir
_vis_here = os.path.dirname(os.path.abspath(__file__))
try:
    open(os.devnull, 'rb').close()
except OSError:
    import atexit
    os.devnull = os.path.join(_vis_here, 'devnull-%d' % os.getpid())
    atexit.register(lambda p=os.devnull: os.path.exists(p) and os.remove(p))
import importlib.machinery, importlib.util

_vis_spec = importlib.machinery.PathFinder.find_spec(
    'sitecustomize', [p for p in sys.path if os.path.abspath(p or '.') != _vis_here]
)
if _vis_spec is not None and _vis_spec.loader is not None:
    _vis_spec.loader.exec_module(importlib.util.module_from_spec(_vis_spec))
";

/// Write the Python shim below `scratch` and put it first on `PYTHONPATH`.
pub fn prepare_shell(
    scratch: &Path,
    env: &mut std::collections::BTreeMap<String, String>,
) -> io::Result<()> {
    let dir = scratch.join("vis-python");
    let file = dir.join("sitecustomize.py");
    if std::fs::read_to_string(&file).ok().as_deref() != Some(PYTHON_SHIM) {
        std::fs::create_dir_all(&dir)?;
        std::fs::write(&file, PYTHON_SHIM)?;
    }
    let dir = dir.to_string_lossy().into_owned();
    let key = env
        .keys()
        .find(|key| key.eq_ignore_ascii_case("PYTHONPATH"))
        .cloned()
        .unwrap_or_else(|| "PYTHONPATH".into());
    let value = match env.get(&key).filter(|value| !value.is_empty()) {
        Some(old) => format!("{dir};{old}"),
        None => dir,
    };
    env.insert(key, value);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    // Live report: pip in the Windows jail failed with "Permission denied"
    // in the folder tempfile.mkdtemp had just made.
    #[test]
    fn python_gets_the_shim_first_on_its_path() {
        let scratch = std::env::temp_dir().join(format!("vis-shim-{}", std::process::id()));
        let mut env = std::collections::BTreeMap::from([("PythonPath".into(), "C:\\lib".into())]);
        prepare_shell(&scratch, &mut env).unwrap();
        let shim = scratch.join("vis-python");
        let text = fs::read_to_string(shim.join("sitecustomize.py")).unwrap();
        let _ = fs::remove_dir_all(&scratch);
        assert!(text.contains("0o777 if mode == 0o700"));
        assert!(text.contains("os.devnull = "));
        assert!(!text.contains("sys.modules"));
        assert_eq!(env.len(), 1);
        assert_eq!(env["PythonPath"], format!("{};C:\\lib", shim.display()));
    }
}
