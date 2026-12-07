//! Messages. Each line starts with `vis-agent:`; paths under the home folder show as `~`.
use crate::paths::{Env, Layout, tilde};
use std::io::{self, Write};

/// What every command needs: the environment, the state folders and the edition of this binary.
#[derive(Debug)]
pub(crate) struct Ctx {
    pub(crate) env: Env,
    pub(crate) layout: Layout,
    pub(crate) edition: &'static str,
}

impl Ctx {
    pub(crate) fn say(&self, text: &str) {
        let _ = writeln!(io::stdout().lock(), "vis-agent: {}", tilde(&self.env, text));
    }

    pub(crate) fn warn(&self, text: &str) {
        let _ = writeln!(io::stderr().lock(), "vis-agent: {}", tilde(&self.env, text));
    }

    /// Text on standard output exactly as given, for scripts and machine output.
    pub(crate) fn print_raw(&self, text: &str) {
        let _ = io::stdout().lock().write_all(text.as_bytes());
    }

    /// Plain text on standard output, for lists and help.
    pub(crate) fn print(&self, text: &str) {
        let _ = io::stdout()
            .lock()
            .write_all(tilde(&self.env, text).as_bytes());
    }
}

/// An error with a first line and indented hints.
pub(crate) fn fail(lines: &[String]) -> io::Error {
    io::Error::other(lines.join("\n  "))
}

pub(crate) fn fail1(line: impl Into<String>) -> io::Error {
    io::Error::other(line.into())
}

/// A failure that the command already explained. `report` prints nothing for it.
pub(crate) fn silent() -> io::Error {
    io::Error::other(String::new())
}

pub(crate) fn report(env: &Env, error: &io::Error) {
    if error.to_string().is_empty() {
        return;
    }
    let _ = writeln!(
        io::stderr().lock(),
        "vis-agent: {}",
        tilde(env, &error.to_string())
    );
}
