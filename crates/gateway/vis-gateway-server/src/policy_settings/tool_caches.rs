//! Built-in package and toolchain cache roots. They are host policy: the jail
//! grants each one that exists, like the Vis state directory, so a confined
//! build can reuse what it already downloaded. When the program of a cache is on `PATH`,
//! the host makes the folder, so that the first install works too. Search skips them.

use std::{
    ffi::OsString,
    path::{Path, PathBuf},
};
use vis_contract::env::Var;

/// One cache root before the host checks that it exists.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Cache {
    pub path: PathBuf,
    pub read_only: bool,
    /// The program that makes this folder at its first run.
    pub program: Option<&'static str>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Os {
    Macos,
    Windows,
    Other,
}

impl Os {
    pub(crate) const HOST: Self = if cfg!(target_os = "macos") {
        Self::Macos
    } else if cfg!(windows) {
        Self::Windows
    } else {
        Self::Other
    };
}

/// The folders that one candidate list starts from.
struct Base<'a> {
    home: &'a Path,
    os: Os,
    env: &'a dyn Fn(Var) -> Option<OsString>,
    xdg_cache: PathBuf,
    xdg_data: PathBuf,
    local: PathBuf,
}

impl<'a> Base<'a> {
    fn new(home: &'a Path, os: Os, env: &'a dyn Fn(Var) -> Option<OsString>) -> Self {
        let mut base = Self {
            home,
            os,
            env,
            xdg_cache: home.join(".cache"),
            xdg_data: home.join(".local/share"),
            local: home.join("AppData/Local"),
        };
        if let Some(path) = base.var(Var::XdgCacheHome) {
            base.xdg_cache = path;
        }
        if let Some(path) = base.var(Var::XdgDataHome) {
            base.xdg_data = path;
        }
        if let Some(path) = base.var(Var::LocalAppData) {
            base.local = path;
        }
        base
    }

    /// An absolute path from a nonblank environment variable.
    fn var(&self, var: Var) -> Option<PathBuf> {
        (self.env)(var)
            .filter(|value| !value.is_empty())
            .map(PathBuf::from)
            .filter(|path| path.is_absolute())
    }

    /// The per-user cache folder of a tool that follows the platform rules.
    fn platform(&self, mac: &str, windows: &str, xdg: &str) -> PathBuf {
        match self.os {
            Os::Macos => self.home.join("Library/Caches").join(mac),
            Os::Windows => self.local.join(windows),
            Os::Other => self.xdg_cache.join(xdg),
        }
    }

    fn javascript(&self) -> Vec<(&'static str, PathBuf)> {
        let home = self.home;
        vec![
            (
                "npm",
                self.var(Var::NpmCache)
                    .or_else(|| self.var(Var::UpperNpmCache))
                    .unwrap_or_else(|| match self.os {
                        Os::Windows => self.local.join("npm-cache"),
                        Os::Macos | Os::Other => home.join(".npm"),
                    }),
            ),
            (
                "pnpm",
                self.var(Var::PnpmStore)
                    .or_else(|| self.var(Var::PnpmStoreDir))
                    .unwrap_or_else(|| match self.os {
                        Os::Macos => home.join("Library/pnpm/store"),
                        Os::Windows => self.local.join("pnpm/store"),
                        Os::Other => self.xdg_data.join("pnpm/store"),
                    }),
            ),
            ("pnpm", self.platform("pnpm", "pnpm-cache", "pnpm")),
            (
                "yarn",
                self.var(Var::YarnCacheFolder)
                    .unwrap_or_else(|| self.platform("Yarn", "Yarn/Cache", "yarn")),
            ),
            (
                "yarn",
                self.var(Var::YarnGlobalFolder)
                    .unwrap_or_else(|| match self.os {
                        Os::Windows => self.local.join("Yarn/Berry"),
                        Os::Macos | Os::Other => home.join(".yarn/berry"),
                    }),
            ),
            (
                "bun",
                self.var(Var::BunInstallCacheDir)
                    .or_else(|| {
                        self.var(Var::BunInstall)
                            .map(|bun| bun.join("install/cache"))
                    })
                    .unwrap_or_else(|| home.join(".bun/install/cache")),
            ),
            (
                "deno",
                self.var(Var::DenoDir)
                    .unwrap_or_else(|| self.platform("deno", "deno", "deno")),
            ),
            ("deno", home.join(".deno")),
        ]
    }

    fn packages(&self) -> Vec<(&'static str, PathBuf)> {
        let cargo = self
            .var(Var::CargoHome)
            .unwrap_or_else(|| self.home.join(".cargo"));
        let gopath = (self.env)(Var::GoPath)
            .and_then(|paths| std::env::split_paths(&paths).next())
            .filter(|path| path.is_absolute())
            .unwrap_or_else(|| self.home.join("go"));
        vec![
            (
                "uv",
                self.var(Var::UvCacheDir).unwrap_or_else(|| match self.os {
                    Os::Windows => self.local.join("uv/cache"),
                    Os::Macos | Os::Other => self.xdg_cache.join("uv"),
                }),
            ),
            (
                "pip3",
                self.var(Var::PipCacheDir)
                    .unwrap_or_else(|| self.platform("pip", "pip/Cache", "pip")),
            ),
            // It also holds the virtualenvs that Poetry keeps outside a project.
            (
                "poetry",
                self.var(Var::PoetryCacheDir)
                    .unwrap_or_else(|| self.platform("pypoetry", "pypoetry/Cache", "pypoetry")),
            ),
            (
                "pipenv",
                self.var(Var::PipenvCacheDir)
                    .unwrap_or_else(|| self.platform("pipenv", "pipenv/pipenv/Cache", "pipenv")),
            ),
            ("cargo", cargo.join("registry")),
            ("cargo", cargo.join("git")),
            (
                "go",
                self.var(Var::GoModCache)
                    .unwrap_or_else(|| gopath.join("pkg/mod")),
            ),
            ("java", self.home.join(".m2/repository")),
            ("java", self.home.join(".m2/wrapper")),
            (
                "clojure",
                self.var(Var::GitLibs)
                    .unwrap_or_else(|| self.home.join(".gitlibs")),
            ),
            ("lein", self.lein().join("self-installs")),
            (
                "gradle",
                self.var(Var::GradleUserHome)
                    .unwrap_or_else(|| self.home.join(".gradle"))
                    .join("caches"),
            ),
        ]
    }

    /// The home of Leiningen, by the rules of its start script.
    fn lein(&self) -> PathBuf {
        let usual = self.home.join(".lein");
        self.var(Var::LeinHome).unwrap_or_else(|| {
            let is_xdg = self.os != Os::Windows && !usual.is_dir();
            match self.var(Var::XdgCacheHome) {
                Some(cache) if is_xdg => cache.join("leiningen"),
                Some(_) | None => usual,
            }
        })
    }

    /// The home of nvm. The Windows program has another variable and folder.
    fn nvm(&self) -> PathBuf {
        match self.os {
            Os::Windows => self
                .var(Var::NvmHome)
                .unwrap_or_else(|| self.roaming("nvm")),
            Os::Macos | Os::Other => self
                .var(Var::NvmDir)
                .unwrap_or_else(|| self.home.join(".nvm")),
        }
    }

    fn roaming(&self, name: &str) -> PathBuf {
        self.var(Var::AppData)
            .unwrap_or_else(|| self.home.join("AppData/Roaming"))
            .join(name)
    }

    /// Folders of installed tool versions. A session reads and runs them. It must not change
    /// them, because the user runs the same files outside the jail.
    fn versions(&self) -> Vec<PathBuf> {
        let home = self.home;
        let shared = |variable: Var, windows: &str, name: &str| {
            self.var(variable).unwrap_or_else(|| match self.os {
                Os::Windows => self.local.join(windows),
                Os::Macos | Os::Other => self.xdg_data.join(name),
            })
        };
        let mut found = vec![
            self.var(Var::RustupHome)
                .unwrap_or_else(|| home.join(".rustup")),
            // `nvm.sh` and `profiles.clj` are here. The user runs them in each terminal.
            self.nvm(),
            self.lein(),
            self.var(Var::PyenvRoot)
                .unwrap_or_else(|| home.join(".pyenv")),
            self.var(Var::AsdfDataDir)
                .unwrap_or_else(|| home.join(".asdf")),
            self.var(Var::SdkmanDir)
                .unwrap_or_else(|| home.join(".sdkman"))
                .join("candidates"),
            shared(Var::MiseDataDir, "mise", "mise"),
            self.var(Var::VoltaHome).unwrap_or_else(|| match self.os {
                Os::Windows => self.local.join("Volta"),
                Os::Macos | Os::Other => home.join(".volta"),
            }),
        ];
        let fnm = self.var(Var::FnmDir).map(|fnm| vec![fnm]);
        found.extend(fnm.unwrap_or_else(|| match self.os {
            Os::Windows => vec![self.roaming("fnm")],
            Os::Macos => vec![
                self.xdg_data.join("fnm"),
                home.join("Library/Application Support/fnm"),
                home.join(".fnm"),
            ],
            Os::Other => vec![self.xdg_data.join("fnm"), home.join(".fnm")],
        }));
        found
    }

    /// Whether `program` is on `PATH`.
    fn has(&self, program: &str) -> bool {
        let suffixes: &[&str] = match self.os {
            Os::Windows => &[".exe", ".cmd", ".bat"],
            Os::Macos | Os::Other => &[""],
        };
        (self.env)(Var::Path).is_some_and(|path| {
            std::env::split_paths(&path)
                .filter(|dir| dir.is_absolute())
                .any(|dir| {
                    suffixes
                        .iter()
                        .any(|suffix| dir.join(format!("{program}{suffix}")).is_file())
                })
        })
    }
}

/// Whether the host has the program that makes `cache` at its first run.
pub(crate) fn is_wanted(cache: &Cache, env: &dyn Fn(Var) -> Option<OsString>) -> bool {
    cache
        .program
        .is_some_and(|program| Base::new(Path::new(""), Os::HOST, env).has(program))
}

/// The user cache folders the jail always grants: `~/.cache`, and `XDG_CACHE_HOME` when it
/// names another absolute folder. Many tools write to `~/.cache` and ignore XDG.
pub(crate) fn user_caches(home: &Path, env: &dyn Fn(Var) -> Option<OsString>) -> Vec<Cache> {
    let default = home.join(".cache");
    let xdg = env(Var::XdgCacheHome)
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
        .filter(|path| path.is_absolute() && *path != default);
    std::iter::once(default)
        .chain(xdg)
        .map(|path| Cache {
            path,
            read_only: false,
            program: None,
        })
        .collect()
}

/// The candidate roots for `home`. `env` reads the gateway environment.
pub(crate) fn candidates(home: &Path, os: Os, env: &dyn Fn(Var) -> Option<OsString>) -> Vec<Cache> {
    let base = Base::new(home, os, env);
    let written = |program, path| Cache {
        path,
        read_only: false,
        program,
    };
    // A folder with write access comes before its parent: the first grant wins.
    base.javascript()
        .into_iter()
        .chain(base.packages())
        .map(|(program, path)| written(Some(program), path))
        // What `nvm install` writes.
        .chain(["versions", "alias", ".cache"].map(|name| written(None, base.nvm().join(name))))
        .chain(base.versions().into_iter().map(|path| Cache {
            path,
            read_only: true,
            program: None,
        }))
        .collect()
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::collections::BTreeMap;

    fn paths(os: Os, vars: &[(&str, &str)]) -> Vec<(String, bool)> {
        let vars: BTreeMap<String, OsString> = vars
            .iter()
            .map(|(k, v)| ((*k).to_owned(), OsString::from(v)))
            .collect();
        candidates(Path::new("/h"), os, &|var| vars.get(var.name()).cloned())
            .into_iter()
            .map(|c| (c.path.to_string_lossy().replace('\\', "/"), c.read_only))
            .collect()
    }

    #[test]
    fn each_os_has_its_cache_folders_and_rustup_is_read_only() {
        let mac = paths(Os::Macos, &[]);
        for name in ["pip", "pypoetry", "pipenv"] {
            assert!(mac.contains(&(format!("/h/Library/Caches/{name}"), false)));
        }
        for name in [".gitlibs", ".m2/wrapper", ".nvm/versions", ".nvm/.cache"] {
            assert!(mac.contains(&(format!("/h/{name}"), false)), "{name}");
        }
        for name in [".nvm", ".lein", ".pyenv", ".asdf", ".volta"] {
            assert!(mac.contains(&(format!("/h/{name}"), true)), "{name}");
        }
        assert!(mac.contains(&("/h/.rustup".to_owned(), true)));
        let linux = paths(Os::Other, &[("XDG_CACHE_HOME", "/x")]);
        for (path, read_only) in [
            ("/x/pip", false),
            ("/x/leiningen/self-installs", false),
            ("/x/leiningen", true),
            ("/h/.local/share/mise", true),
            ("/h/.local/share/fnm", true),
        ] {
            assert!(linux.contains(&(path.to_owned(), read_only)), "{path}");
        }
        let windows = paths(Os::Windows, &[("LOCALAPPDATA", "/l")]);
        for (path, read_only) in [
            ("/l/pip/Cache", false),
            ("/l/Yarn/Berry", false),
            ("/h/.lein/self-installs", false),
            ("/h/AppData/Roaming/nvm", true),
            ("/l/Volta", true),
        ] {
            assert!(windows.contains(&(path.to_owned(), read_only)), "{path}");
        }
    }

    #[test]
    fn environment_overrides_replace_the_default_folders() {
        let rows = paths(
            Os::Macos,
            &[
                ("npm_config_cache", "/c/npm"),
                ("UV_CACHE_DIR", "/c/uv"),
                ("CARGO_HOME", "/c/cargo"),
                ("RUSTUP_HOME", "/c/rustup"),
                ("GOMODCACHE", "/c/gomod"),
                ("GRADLE_USER_HOME", "/c/gradle"),
                ("NVM_DIR", "/c/nvm"),
                ("LEIN_HOME", "/c/lein"),
                ("GITLIBS", "/c/gitlibs"),
                ("POETRY_CACHE_DIR", "/c/poetry"),
                ("PIPENV_CACHE_DIR", "/c/pipenv"),
                ("PIP_CACHE_DIR", "relative/is/ignored"),
            ],
        );
        for path in [
            "/c/npm",
            "/c/uv",
            "/c/cargo/registry",
            "/c/cargo/git",
            "/c/gomod",
            "/c/gradle/caches",
            "/c/nvm/versions",
            "/c/lein/self-installs",
            "/c/gitlibs",
            "/c/poetry",
            "/c/pipenv",
            "/h/Library/Caches/pip",
        ] {
            assert!(rows.contains(&(path.to_owned(), false)), "{path}: {rows:?}");
        }
        assert!(rows.contains(&("/c/rustup".to_owned(), true)));
        assert!(
            !rows
                .iter()
                .any(|(p, _)| p == "/h/.npm" || p == "/h/.cargo/git")
        );
    }
}
