//! Install a toolchain or a component that the project needs and rustup does not have.
//!
//! Nothing runs before Cargo. When rustup refuses a run, it says what is missing. One caller
//! then installs it, and the others wait. Each of them runs its own command again.
//! Cargo downloads crates itself, so there is no step for dependencies.
use crate::{checks::directory, errors::failed};
use std::{
    collections::HashMap,
    path::Path,
    sync::LazyLock,
    time::{Duration, Instant},
};
use tokio::sync::Mutex;
use vis_extension::{CallContext, Error};
use vis_lang::{Prepared, RunError, ToolRun, prepare::Argv, run};

/// The setting that allows installs.
pub(crate) const SETTING: &str = "install_rust_toolchains";
/// The code of the error that [`ready`] can repair.
const MISSING: &str = "rust-toolchain-missing";
const INSTALL_TIMEOUT: Duration = Duration::from_secs(1800);
/// How long a failed install does not start again.
const RETRY_AFTER: Duration = Duration::from_secs(60);

/// What rustup did not find.
#[derive(Debug, PartialEq)]
enum Missing {
    /// rustup can download it with this command.
    Download { what: String, install: Argv },
    /// It belongs to a toolchain that a person linked. rustup cannot change that one.
    Linked { what: String },
}

fn words(argv: &[&str]) -> Argv {
    argv.iter().map(|&word| word.to_owned()).collect()
}

impl Missing {
    /// Read what rustup printed in place of the program.
    fn read(err: &str) -> Option<Self> {
        let project = || Self::Download {
            what: "the toolchain of this project".into(),
            install: words(&["rustup", "toolchain", "install", "--no-self-update"]),
        };
        for line in err.lines() {
            // rustup tried to install by itself. Another run that did the same can have stopped it.
            if ["info: syncing channel updates", "info: downloading "]
                .iter()
                .any(|start| line.starts_with(start))
            {
                return Some(project());
            }
            let Some(line) = line.strip_prefix("error: ") else {
                continue;
            };
            if let Some(name) = quoted(line, "toolchain '", "' is not installed") {
                return Some(if err.contains("`rustup toolchain install`") {
                    project()
                } else if err.contains("`rustup toolchain install ") {
                    Self::Download {
                        what: format!("the toolchain {name}"),
                        install: words(&[
                            "rustup",
                            "toolchain",
                            "install",
                            "--no-self-update",
                            name,
                        ]),
                    }
                } else {
                    Self::Linked {
                        what: format!("the toolchain {name}"),
                    }
                });
            }
            let (program, rest) = line.strip_prefix('\'')?.split_once('\'')?;
            let component = match program {
                "cargo-clippy" | "clippy-driver" => "clippy",
                "cargo-fmt" | "rustfmt" => "rustfmt",
                _ => return None,
            };
            if let Some(name) = quoted(rest, " is not installed for the custom toolchain '", "'") {
                return Some(Self::Linked {
                    what: format!("{component} of the toolchain {name}"),
                });
            }
            let name = quoted(rest, " is not installed for the toolchain '", "'")?;
            return Some(Self::Download {
                what: format!("{component} of the toolchain {name}"),
                install: words(&["rustup", "component", "add", "--toolchain", name, component]),
            });
        }
        None
    }
}

fn quoted<'a>(text: &'a str, before: &str, after: &str) -> Option<&'a str> {
    let (name, _) = text.strip_prefix(before)?.split_once(after)?;
    Some(name)
}

/// Turn a run that rustup refused into the error that [`ready`] repairs.
pub(crate) fn checked(done: ToolRun) -> Result<ToolRun, Error> {
    // rustup refuses before the program starts, so nothing is on stdout.
    if !done.is_ok() && done.out.is_empty() && Missing::read(&done.err).is_some() {
        return Err(Error::fault(MISSING, done.err, None));
    }
    Ok(done)
}

/// Do `attempt`. If rustup lacks something, install it and do `attempt` once more.
pub(crate) async fn ready<T>(
    cx: &CallContext,
    cwd: &str,
    attempt: impl AsyncFn() -> Result<T, Error>,
) -> Result<(T, Prepared), Error> {
    let started = Instant::now();
    let error = match attempt().await {
        Ok(done) => return Ok((done, Prepared::Ready)),
        Err(error) => error,
    };
    let Error::Handler(fault) = &error else {
        return Err(error);
    };
    let missing = (fault.code == MISSING).then(|| Missing::read(&fault.message));
    let Some(missing) = missing.flatten() else {
        return Err(error);
    };
    let cwd = directory(cx, cwd).await?;
    let is_on = cx.setting_or(SETTING, true).await?;
    let place = cwd.to_string_lossy();
    let execute = async |argv: Argv| run(cx, argv).cwd(&cwd).timeout(INSTALL_TIMEOUT).await;
    let prepared = install(missing, &place, started, is_on, execute).await?;
    Ok((attempt().await?, prepared))
}

/// Install a component that `folder` of a toolchain lacks. rustup names a toolchain after its
/// folder in `toolchains`.
pub(crate) async fn component(
    cx: &CallContext,
    cwd: &Path,
    folder: &Path,
    component: &str,
) -> Result<Prepared, Error> {
    let started = Instant::now();
    let name = folder.ancestors().find_map(|at| {
        let is_toolchain = at.parent()?.file_name()? == "toolchains";
        is_toolchain.then(|| at.file_name())?
    });
    let Some(name) = name.map(|name| name.to_string_lossy().into_owned()) else {
        return Err(failed(format!(
            "{} has no {component}, and rustup did not install this Rust. Install the LLVM tools the way this Rust was installed.",
            folder.display()
        )));
    };
    let missing = Missing::Download {
        what: format!("{component} of the toolchain {name}"),
        install: words(&[
            "rustup",
            "component",
            "add",
            "--toolchain",
            &name,
            component,
        ]),
    };
    let is_on = cx.setting_or(SETTING, true).await?;
    let place = cwd.to_string_lossy();
    let execute = async |argv: Argv| run(cx, argv).cwd(cwd).timeout(INSTALL_TIMEOUT).await;
    install(missing, &place, started, is_on, execute).await
}

/// The end of the last install, and why it failed.
struct Last {
    ended: Instant,
    refusal: Option<String>,
}
/// All sessions run in one gateway, so this lock is enough. The key has the directory:
/// `rustup toolchain install` reads the `rust-toolchain.toml` there.
static INSTALLS: LazyLock<Mutex<HashMap<(String, Argv), Last>>> = LazyLock::new(Mutex::default);

/// Install what is missing, unless another call did it after `started`.
async fn install(
    missing: Missing,
    cwd: &str,
    started: Instant,
    is_on: bool,
    execute: impl AsyncFn(Argv) -> Result<ToolRun, RunError>,
) -> Result<Prepared, Error> {
    let (what, argv) = match missing {
        Missing::Linked { what } => {
            return Err(failed(format!(
                "Missing: {what}. A person linked this toolchain by hand, so rustup cannot add to it. Vis changed nothing. Install it the way that toolchain was made."
            )));
        }
        Missing::Download { what, install } => (what, install),
    };
    let command = argv.join(" ");
    if !is_on {
        return Err(failed(format!(
            "Missing: {what}. The setting {SETTING} is off, so Vis did not install it. Run `{command}`."
        )));
    }
    let mut installs = INSTALLS.lock().await;
    let key = (cwd.to_owned(), argv.clone());
    if let Some(last) = installs.get(&key) {
        match &last.refusal {
            None if last.ended > started => return Ok(Prepared::Ready),
            Some(refusal) if last.ended.elapsed() < RETRY_AFTER => {
                return Err(failed(refusal.clone()));
            }
            None | Some(_) => {}
        }
    }
    let begun = Instant::now();
    let refusal = match execute(argv).await {
        Ok(done) if done.is_ok() => None,
        Ok(done) => Some(done.err.trim().to_owned()),
        Err(error) => Some(error.to_string()),
    };
    let refusal = refusal.map(|said| {
        format!(
            "Missing: {what}. `{command}` failed. A jailed session can read the toolchains but not change them: run the command in your own terminal.\n{said}"
        )
    });
    let last = Last {
        ended: Instant::now(),
        refusal: refusal.clone(),
    };
    installs.insert(key, last);
    if let Some(refusal) = refusal {
        return Err(failed(refusal));
    }
    Ok(Prepared::Installed(format!(
        "Installed {what} with rustup in {:.1} s.",
        begun.elapsed().as_secs_f64()
    )))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::RefCell;

    const NO_CLIPPY: &str = "error: 'cargo-clippy' is not installed for the toolchain '1.91.1-aarch64-apple-darwin'.\nhelp: run `rustup component add --toolchain 1.91.1-aarch64-apple-darwin clippy` to install it\n";
    const LINKED: &str = "error: 'cargo-fmt' is not installed for the custom toolchain 'vis-dev'.\nnote: this is a custom toolchain, which cannot use `rustup component add`\nhelp: if you built this toolchain from source, and used `rustup toolchain link`, then you may be able to build the component with `x.py`\n";

    fn refused(err: &str) -> ToolRun {
        ToolRun {
            exit_code: 1,
            err: err.into(),
            ..ToolRun::default()
        }
    }

    #[test]
    fn the_words_of_rustup_name_the_install() {
        let command = |err: &str| match Missing::read(err) {
            Some(Missing::Download { install, .. }) => install.join(" "),
            other => format!("{other:?}"),
        };
        assert_eq!(
            command(NO_CLIPPY),
            "rustup component add --toolchain 1.91.1-aarch64-apple-darwin clippy"
        );
        let absent = "error: toolchain '1.90.0-aarch64-apple-darwin' is not installed\nhelp: run ";
        assert_eq!(
            command(&format!(
                "{absent}`rustup toolchain install 1.90.0-aarch64-apple-darwin` to install it"
            )),
            "rustup toolchain install --no-self-update 1.90.0-aarch64-apple-darwin"
        );
        // This one is in rust-toolchain.toml. Without a name rustup reads its components too.
        let project = "rustup toolchain install --no-self-update";
        assert_eq!(
            command(&format!("{absent}`rustup toolchain install` to install it")),
            project
        );
        assert_eq!(
            command(
                "info: syncing channel updates for 1.90.0-aarch64-apple-darwin\nerror: could not create temp file /h/.rustup/tmp/a_file: Operation not permitted (os error 1)"
            ),
            project
        );
        for err in [LINKED, "error: toolchain 'nope' is not installed\n"] {
            assert!(matches!(Missing::read(err), Some(Missing::Linked { .. })));
        }
    }

    #[test]
    fn a_run_that_cargo_started_is_not_a_missing_toolchain() {
        for err in ["", "error: could not compile `a` (lib)\n", "error: 'x' y"] {
            assert!(checked(refused(err)).is_ok(), "{err}");
        }
        assert!(checked(refused(NO_CLIPPY)).is_err());
        // A test can print the same words.
        let mut printed = refused(NO_CLIPPY);
        printed.out = "running 1 test\n".into();
        assert!(checked(printed).is_ok());
    }

    /// Install with a fake rustup. Returns the outcome and the commands that ran.
    async fn go(
        err: &str,
        cwd: &str,
        started: Instant,
        is_on: bool,
        fails: bool,
    ) -> (Result<Prepared, String>, Vec<String>) {
        let ran = RefCell::new(Vec::new());
        let missing = Missing::read(err).unwrap();
        let done = install(missing, cwd, started, is_on, async |argv: Argv| {
            ran.borrow_mut().push(argv.join(" "));
            tokio::time::sleep(Duration::from_millis(5)).await;
            Ok(if fails {
                refused("error: Operation not permitted")
            } else {
                ToolRun::default()
            })
        })
        .await;
        let done = done.map_err(|error| match error {
            Error::Handler(fault) => fault.message,
            other => other.to_string(),
        });
        (done, ran.into_inner())
    }

    #[tokio::test]
    async fn callers_that_failed_together_install_once() {
        let started = Instant::now();
        let one = || go(NO_CLIPPY, "/once", started, true, false);
        let (a, b, c) = tokio::join!(one(), one(), one());
        assert_eq!([a.1.len(), b.1.len(), c.1.len()], [1, 0, 0]);
        let note = a.0.unwrap();
        let note = note.note().unwrap();
        assert!(
            note.starts_with("Installed clippy of the toolchain 1.91.1"),
            "{note}"
        );
        assert_eq!((b.0, c.0), (Ok(Prepared::Ready), Ok(Prepared::Ready)));
        // It is missing again later.
        assert_eq!(
            go(NO_CLIPPY, "/once", Instant::now(), true, false)
                .await
                .1
                .len(),
            1
        );
    }

    #[tokio::test]
    async fn a_refusal_names_the_command_and_does_not_repeat() {
        for ran in [1, 0] {
            let (done, commands) = go(NO_CLIPPY, "/jail", Instant::now(), true, true).await;
            let said = done.unwrap_err();
            assert!(said.contains("in your own terminal") && said.contains("not permitted"));
            assert!(said.contains("`rustup component add --toolchain 1.91.1"));
            assert_eq!(commands.len(), ran);
        }
    }

    #[tokio::test]
    async fn a_linked_toolchain_and_the_setting_run_nothing() {
        for (err, is_on, expected) in [
            (LINKED, true, "rustfmt of the toolchain vis-dev. A person"),
            (NO_CLIPPY, false, "install_rust_toolchains is off"),
        ] {
            let (done, commands) = go(err, "/off", Instant::now(), is_on, false).await;
            let said = done.unwrap_err();
            assert!(said.contains(expected) && commands.is_empty(), "{said}");
        }
    }
}
