use std::{env, path::Path, process::Command};

fn git(args: &[&str]) -> Option<String> {
    let output = Command::new("git").args(args).output().ok()?;
    if !output.status.success() {
        return None;
    }
    let value = String::from_utf8(output.stdout).ok()?;
    Some(value.trim().into())
}

fn watch_git_path(name: &str) {
    if let Some(path) = git(&["rev-parse", "--git-path", name])
        && Path::new(&path).is_file()
    {
        println!("cargo:rerun-if-changed={path}");
    }
}

fn main() {
    println!("cargo:rerun-if-env-changed=VIS_BUILD_ID");
    println!("cargo:rerun-if-env-changed=VIS_SMALL_STD");
    println!("cargo:rustc-check-cfg=cfg(vis_small_std)");
    if env::var_os("VIS_SMALL_STD").is_some() {
        println!("cargo:rustc-cfg=vis_small_std");
    }
    if env::var_os("VIS_BUILD_ID").is_some() {
        return;
    }
    println!("cargo:rerun-if-env-changed=CI");
    // Local checks share a checkout whose HEAD moves between builds.
    // Installed dev binaries use the release profile.
    if env::var("PROFILE").as_deref() == Ok("debug") && env::var_os("CI").is_none() {
        println!("cargo:rustc-env=VIS_BUILD_ID=");
        return;
    }
    // Watch HEAD and its ref, including the linked-worktree layout.
    watch_git_path("HEAD");
    watch_git_path("packed-refs");
    if let Some(reference) = git(&["symbolic-ref", "-q", "HEAD"]) {
        watch_git_path(&reference);
    }
    if let Some(commit) = git(&["rev-parse", "--verify", "HEAD"]) {
        println!("cargo:rustc-env=VIS_BUILD_ID={commit}");
    } else {
        // Without git this run watches no git file, so Cargo would keep the build
        // unstamped for good. A path that never exists reruns it on every build.
        println!("cargo:rerun-if-changed=.vis-build-id-needs-git");
    }
}
