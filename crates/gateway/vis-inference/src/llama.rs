//! D1, D3 and generation use the same search order for the native libraries.
use std::path::PathBuf;
use vis_contract::env::Var;
use vis_gateway_core::ports::DecisionRefusal;

pub(crate) fn library_dir(var: Var) -> Result<PathBuf, DecisionRefusal> {
    if let Some(dir) = crate::env_path(var) {
        return Ok(dir);
    }
    let exe = std::env::current_exe().map_err(|_| DecisionRefusal::InvalidBundle)?;
    let dir = exe.with_file_name("inference");
    #[cfg(target_os = "macos")]
    return Ok(mac_path(dir));
    #[cfg(not(target_os = "macos"))]
    Ok(dir)
}

#[cfg(target_os = "macos")]
fn mac_path(dir: PathBuf) -> PathBuf {
    if !dir.join("libllama.dylib").is_file() {
        return PathBuf::from(if cfg!(target_arch = "aarch64") {
            "/opt/homebrew/opt/llama.cpp/lib"
        } else {
            "/usr/local/opt/llama.cpp/lib"
        });
    }
    dir
}

#[test]
#[cfg(target_os = "macos")]
fn mlx_helper_does_not_hide_homebrew_llama() {
    let dir = crate::assets::Scratch(std::env::temp_dir().join(crate::nonce().unwrap()));
    std::fs::create_dir(&dir.0).unwrap();
    std::fs::write(dir.0.join("vis-mlx"), []).unwrap();
    assert!(mac_path(dir.0.clone()).ends_with("opt/llama.cpp/lib"));
    std::fs::write(dir.0.join("libllama.dylib"), []).unwrap();
    assert_eq!(mac_path(dir.0.clone()), dir.0);
}
