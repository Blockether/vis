//! The AppArmor profile that lets the Linux jail make user namespaces.
//!
//! Ubuntu 23.10 and later can refuse user namespaces to a program that no
//! AppArmor profile allows. The jail of the installed engine needs one, so
//! `vis-agent apparmor` and `vis-agent install` can add a profile for it. Each
//! change to the system runs through sudo, after the person agrees.
use crate::{paths::Layout, ui::Ctx};
use std::{
    fs,
    io::{self, BufRead, Write},
    path::Path,
    process::{Command, Stdio},
};
use vis_guest::jail::userns;

/// What `vis-agent install` does about the profile.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Consent {
    /// Install it without a question (`--apparmor`).
    Yes,
    /// Do not install it (`--no-apparmor`).
    No,
    /// Ask on the terminal. Without a terminal, only tell what to do.
    Ask,
}

/// The profile for the engines of this installation.
pub(crate) fn expected(layout: &Layout) -> io::Result<String> {
    let home = fs::canonicalize(&layout.home).unwrap_or_else(|_| layout.home.clone());
    let engine = Layout::at(home)
        .bundle("bundle")
        .join(crate::paths::engine_file());
    let program = userns::program_pattern(&engine).ok_or_else(|| {
        io::Error::other(format!(
            "cannot write an AppArmor profile for {}: install Vis in a directory with a plain path",
            engine.display()
        ))
    })?;
    Ok(userns::profile(&program))
}

/// True when AppArmor restricts user namespaces and the installed profile is
/// missing or names other engines.
pub(crate) fn needed(sysctl: Option<&str>, installed: Option<&str>, expected: &str) -> bool {
    sysctl.is_some_and(userns::apparmor_restricts) && installed != Some(expected)
}

/// The answer to the question: only an explicit yes agrees.
pub(crate) fn agrees(answer: &str) -> bool {
    matches!(answer.trim().to_ascii_lowercase().as_str(), "y" | "yes")
}

/// Add the profile after `vis-agent install` when this Linux system needs it.
pub(crate) fn after_install(ctx: &Ctx, consent: Consent) -> io::Result<()> {
    if !cfg!(target_os = "linux") || consent == Consent::No {
        return Ok(());
    }
    let sysctl = fs::read_to_string(userns::RESTRICT_SYSCTL).ok();
    if !sysctl.as_deref().is_some_and(userns::apparmor_restricts) {
        return Ok(());
    }
    let text = expected(&ctx.layout)?;
    let installed = fs::read_to_string(userns::PROFILE_PATH).ok();
    if !needed(sysctl.as_deref(), installed.as_deref(), &text) {
        return Ok(());
    }
    ctx.say(
        "AppArmor on this system refuses the user namespace that the Vis jail needs. \
         Without it, session runtime tools cannot start.",
    );
    let agreed = match consent {
        Consent::Yes => true,
        Consent::No => false,
        Consent::Ask => ask(&format!(
            "Install an AppArmor profile that allows user namespaces only for the Vis \
             engine ({}) with sudo? [y/N] ",
            userns::PROFILE_PATH
        ))
        .is_some_and(|answer| agrees(&answer)),
    };
    if agreed {
        return load(ctx, &text);
    }
    ctx.say("Add the profile later: vis-agent apparmor (or run vis-agent doctor for each fix)");
    Ok(())
}

/// `vis-agent apparmor`: add or refresh the profile now.
pub(crate) fn command(ctx: &Ctx) -> io::Result<()> {
    if !cfg!(target_os = "linux") {
        ctx.say("AppArmor profiles are for Linux only. Nothing to do.");
        return Ok(());
    }
    if !Path::new("/etc/apparmor.d").is_dir() {
        ctx.say("This system has no AppArmor profiles folder. Nothing to do.");
        return Ok(());
    }
    load(ctx, &expected(&ctx.layout)?)
}

fn load(ctx: &Ctx, text: &str) -> io::Result<()> {
    ctx.say(&format!("writing {} with sudo", userns::PROFILE_PATH));
    let mut tee = Command::new("sudo")
        .args(["tee", userns::PROFILE_PATH])
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .spawn()?;
    if let Some(mut input) = tee.stdin.take() {
        input.write_all(text.as_bytes())?;
    }
    if !tee.wait()?.success() {
        return Err(io::Error::other(format!(
            "cannot write {}",
            userns::PROFILE_PATH
        )));
    }
    let loaded = Command::new("sudo")
        .args(["apparmor_parser", "-r", userns::PROFILE_PATH])
        .status()?;
    if !loaded.success() {
        return Err(io::Error::other(format!(
            "apparmor_parser did not load {}",
            userns::PROFILE_PATH
        )));
    }
    ctx.say("loaded the AppArmor profile. Restart a running gateway: vis-agent gateway stop");
    Ok(())
}

/// Ask on the terminal, also when standard input is a pipe (curl | sh).
fn ask(question: &str) -> Option<String> {
    let tty = fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open("/dev/tty")
        .ok()?;
    let mut out = tty.try_clone().ok()?;
    out.write_all(question.as_bytes()).ok()?;
    out.flush().ok()?;
    let mut answer = String::new();
    io::BufReader::new(tty).read_line(&mut answer).ok()?;
    Some(answer)
}

#[cfg(test)]
mod tests {
    use super::*;

    // The profile is for Linux paths.
    #[cfg(unix)]
    #[test]
    fn the_profile_names_every_bundle_of_this_home() {
        let layout = Layout::at("/home/ann/.vis".into());
        let text = expected(&layout).unwrap();
        assert!(
            text.contains("\"/home/ann/.vis/install/bundles/*/vis-agent-native\""),
            "{text}"
        );
    }

    #[test]
    fn only_a_restricted_system_without_this_profile_needs_it() {
        let text = "profile";
        for (enabled, profile, expected) in [
            (Some("1\n"), None, true),
            (Some("1\n"), Some("other"), true),
            (Some("1\n"), Some(text), false),
            (Some("0\n"), None, false),
            (None, None, false),
        ] {
            assert_eq!(
                needed(enabled, profile, text),
                expected,
                "{enabled:?} {profile:?}"
            );
        }
    }

    #[test]
    fn only_yes_agrees() {
        for (reply, expected) in [("y\n", true), (" YES ", true), ("\n", false), ("no", false)] {
            assert_eq!(agrees(reply), expected, "{reply:?}");
        }
    }
}
