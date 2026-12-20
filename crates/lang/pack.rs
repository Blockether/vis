//! Pack only the sources the worker reads at run time.

use std::{env, fs, path::PathBuf};

pub fn pack(paths: &[&str]) -> std::io::Result<()> {
    let out = PathBuf::from(env::var_os("OUT_DIR").expect("Cargo sets OUT_DIR"));
    for path in paths {
        println!("cargo:rerun-if-changed={path}");
        let text = fs::read_to_string(path)?;
        let target = out.join(path);
        fs::create_dir_all(target.parent().expect("file under OUT_DIR"))?;
        fs::write(
            target,
            miniz_oxide::deflate::compress_to_vec(text.as_bytes(), 9),
        )?;
    }
    Ok(())
}
