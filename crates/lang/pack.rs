//! Pack only the sources the worker reads at run time.

use std::{env, fs, io::Error, path::PathBuf};

pub fn pack(paths: &[&str]) -> std::io::Result<()> {
    let out = PathBuf::from(
        env::var_os("OUT_DIR").ok_or_else(|| Error::other("Cargo did not set OUT_DIR"))?,
    );
    for path in paths {
        println!("cargo:rerun-if-changed={path}");
        let text = fs::read_to_string(path)?;
        let target = out.join(path);
        if let Some(parent) = target.parent() {
            fs::create_dir_all(parent)?;
        }
        fs::write(
            target,
            miniz_oxide::deflate::compress_to_vec(text.as_bytes(), 9),
        )?;
    }
    Ok(())
}
