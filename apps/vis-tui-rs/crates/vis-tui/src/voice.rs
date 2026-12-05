//! Audio diagnostic. It does not open a device.

use std::{env, path::PathBuf};

pub fn check() {
    println!("providers=0\nmixers=0");
    println!(
        "target-line=unavailable: no built-in recorder\nsource-line=unavailable: no built-in player"
    );
    let mut path: Vec<PathBuf> =
        env::split_paths(&env::var_os("PATH").unwrap_or_default()).collect();
    if cfg!(target_os = "macos") {
        path.extend(["/opt/homebrew/bin".into(), "/usr/local/bin".into()]);
    }
    let backends: &[(&str, &str)] = match env::consts::OS {
        "macos" => &[("sox", "sox"), ("ffmpeg", "ffmpeg")],
        "linux" => &[("pipewire", "pw-record"), ("pulse", "parec")],
        _ => &[],
    };
    for (backend, command) in backends {
        let found = path.iter().map(|p| p.join(command)).find(|p| executable(p));
        println!(
            "{backend}={}",
            found
                .as_ref()
                .and_then(|p| p.to_str())
                .unwrap_or("unavailable")
        );
    }
}

fn executable(path: &std::path::Path) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        path.metadata()
            .is_ok_and(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
    }
    #[cfg(not(unix))]
    path.is_file()
}
