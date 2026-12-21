//! Exercise the transport through a reviewed package with its own interpreter.

use crate::host::runtime::{interpreter, scratch};
use serde_json::json;
use std::{fs, os::unix::fs::PermissionsExt, path::PathBuf, process::Command};
use vis_guest::native::{CommandKind, CommandPaths, Package, Target};

pub(super) struct Toy(PathBuf);

impl Drop for Toy {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

impl Toy {
    pub(super) fn new() -> Self {
        Self(scratch::create("vis-turn-").unwrap().1)
    }

    pub(super) fn command(&self, test: &str) -> std::io::Result<Command> {
        let binary = self.0.join("toy");
        fs::write(
            &binary,
            r#"#!/bin/sh
set -eu
if [ "$1" = --version ]; then
    echo "Toy v1.2.3"
    exit 0
fi
exec "$@" 3>&1 1>&2
"#,
        )?;
        fs::set_permissions(&binary, fs::Permissions::from_mode(0o700))?;
        let store = self.0.join("runtimes");
        let root = store.join("toy/1.0.0");
        fs::create_dir_all(&root)?;
        let mut descriptor =
            vis_testkit::load_fixture("runtime-package")["valid"]["Session role only"]["value"]
                .clone();
        descriptor
            .as_object_mut()
            .unwrap()
            .remove("protocol_version");
        descriptor["descriptor_version"] = json!(3);
        descriptor["protocols"] = json!({"session":2});
        descriptor["session"]["state"] = json!({"format_id":"fake","format_version":1});
        descriptor["interpreter"] =
            json!({"token":"toy","min_version":"1.0.0","version_prefix":"Toy v"});
        descriptor["commands"]["session"] = json!(["${toy}"]);
        fs::write(root.join("vis-runtime.json"), descriptor.to_string())?;
        let package = Package::read_at(&root, Target::host().unwrap())?;
        package.review(&store)?;
        let config = json!({"runtime_settings":{"toy":{"interpreter":binary}}});
        let bound = interpreter::bind(package, &config)?;
        let mut command = bound.command(CommandKind::Session, CommandPaths::default())?;
        command
            .arg(std::env::current_exe()?)
            .args(["--ignored", "--exact", test]);
        Ok(command)
    }
}
