//! The environment variables that Vis sets for its guests and their commands.

use std::ffi::OsStr;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Var {
    Home,
    Path,
    TmpDir,
    /// The state folder of a guest.
    VisHome,
    /// The home folder of the person, also when `HOME` is another folder.
    UserHome,
    /// The build of the gateway that started the guest.
    HostBuild,
    /// The approved programs of an extension: a JSON object with their paths by name.
    Executables,
    /// The folder where a language REPL meets its extension.
    LangRendezvous,
    /// The files that get the output of a language command.
    LangOut,
    LangErr,
}

impl Var {
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Self::Home => "HOME",
            Self::Path => "PATH",
            Self::TmpDir => "TMPDIR",
            Self::VisHome => "VIS_HOME",
            Self::UserHome => "VIS_USER_HOME",
            Self::HostBuild => "VIS_HOST_BUILD",
            Self::Executables => "VIS_EXTENSION_EXECUTABLES",
            Self::LangRendezvous => "VIS_LANG_RENDEZVOUS",
            Self::LangOut => "VIS_LANG_OUT",
            Self::LangErr => "VIS_LANG_ERR",
        }
    }
}

impl AsRef<OsStr> for Var {
    fn as_ref(&self) -> &OsStr {
        OsStr::new(self.name())
    }
}

impl From<Var> for String {
    fn from(var: Var) -> Self {
        var.name().to_owned()
    }
}
