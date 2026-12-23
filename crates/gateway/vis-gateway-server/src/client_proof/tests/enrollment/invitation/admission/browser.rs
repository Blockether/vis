//! Browser invitations and the local enrollment preview.
mod preview;
use super::*;
use serde_json::json;
use std::{
    io::{BufRead, BufReader, Write},
    process::{Command, Stdio},
};

fn workspace() -> std::path::PathBuf {
    std::env::current_dir()
        .unwrap()
        .ancestors()
        .find(|dir| dir.join("Cargo.toml").is_file() && dir.join("apps/vis-companion").is_dir())
        .unwrap()
        .to_owned()
}

#[test]
fn browser_requires_unpinned_person_and_exact_scan() {
    with_store(|p, db, _| {
        for (surface, pin) in [
            (Surface::Native, None),
            (Surface::Browser, Some(p.human.id())),
        ] {
            let (_, slot) = Offer::issue(p.gateway, db, pin, surface, Role::Member).unwrap();
            assert!(slot.browser_window().is_err());
        }
        let (_, slot) = Offer::issue(p.gateway, db, None, Surface::Browser, Role::Member).unwrap();
        assert!(
            slot.browser(p.gateway, db, "wrong", &[], &[], [1; 32])
                .is_err()
        );
    });
}
