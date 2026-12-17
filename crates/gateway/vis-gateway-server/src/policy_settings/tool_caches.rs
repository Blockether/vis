//! Built-in package and toolchain cache roots. They are host policy: the jail
//! grants each one that exists, like the Vis state directory, so a confined
//! build can reuse what it already downloaded. Search skips them.

use std::{
    ffi::OsString,
    path::{Path, PathBuf},
};

/// One cache root before the host checks that it exists.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Cache {
    pub path: PathBuf,
    pub read_only: bool,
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
    env: &'a dyn Fn(&str) -> Option<OsString>,
    xdg_cache: PathBuf,
    xdg_data: PathBuf,
    local: PathBuf,
}

impl Base<'_> {
    /// An absolute path from a nonblank environment variable.
    fn var(&self, name: &str) -> Option<PathBuf> {
        (self.env)(name)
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

    fn javascript(&self) -> Vec<PathBuf> {
        let home = self.home;
        vec![
            self.var("npm_config_cache")
                .or_else(|| self.var("NPM_CONFIG_CACHE"))
                .unwrap_or_else(|| match self.os {
                    Os::Windows => self.local.join("npm-cache"),
                    Os::Macos | Os::Other => home.join(".npm"),
                }),
            self.var("npm_config_store_dir")
                .or_else(|| self.var("PNPM_STORE_DIR"))
                .unwrap_or_else(|| match self.os {
                    Os::Macos => home.join("Library/pnpm/store"),
                    Os::Windows => self.local.join("pnpm/store"),
                    Os::Other => self.xdg_data.join("pnpm/store"),
                }),
            self.var("YARN_CACHE_FOLDER")
                .unwrap_or_else(|| self.platform("Yarn", "Yarn/Cache", "yarn")),
            home.join(".yarn/berry/cache"),
            self.var("BUN_INSTALL_CACHE_DIR")
                .or_else(|| self.var("BUN_INSTALL").map(|bun| bun.join("install/cache")))
                .unwrap_or_else(|| home.join(".bun/install/cache")),
            self.var("DENO_DIR")
                .unwrap_or_else(|| self.platform("deno", "deno", "deno")),
            home.join(".deno"),
        ]
    }

    fn packages(&self) -> Vec<PathBuf> {
        let cargo = self
            .var("CARGO_HOME")
            .unwrap_or_else(|| self.home.join(".cargo"));
        let gopath = (self.env)("GOPATH")
            .and_then(|paths| std::env::split_paths(&paths).next())
            .filter(|path| path.is_absolute())
            .unwrap_or_else(|| self.home.join("go"));
        vec![
            self.var("UV_CACHE_DIR").unwrap_or_else(|| match self.os {
                Os::Windows => self.local.join("uv/cache"),
                Os::Macos | Os::Other => self.xdg_cache.join("uv"),
            }),
            self.var("PIP_CACHE_DIR")
                .unwrap_or_else(|| self.platform("pip", "pip/Cache", "pip")),
            cargo.join("registry"),
            cargo.join("git"),
            self.var("GOMODCACHE")
                .unwrap_or_else(|| gopath.join("pkg/mod")),
            self.home.join(".m2/repository"),
            self.var("GRADLE_USER_HOME")
                .unwrap_or_else(|| self.home.join(".gradle"))
                .join("caches"),
        ]
    }
}

/// The user cache folders the jail always grants: `~/.cache`, and `XDG_CACHE_HOME` when it
/// names another absolute folder. Many tools write to `~/.cache` and ignore XDG.
pub(crate) fn user_caches(home: &Path, env: &dyn Fn(&str) -> Option<OsString>) -> Vec<Cache> {
    let default = home.join(".cache");
    let xdg = env("XDG_CACHE_HOME")
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
        .filter(|path| path.is_absolute() && *path != default);
    std::iter::once(default)
        .chain(xdg)
        .map(|path| Cache {
            path,
            read_only: false,
        })
        .collect()
}

/// The candidate roots for `home`. `env` reads the gateway environment.
pub(crate) fn candidates(
    home: &Path,
    os: Os,
    env: &dyn Fn(&str) -> Option<OsString>,
) -> Vec<Cache> {
    let mut base = Base {
        home,
        os,
        env,
        xdg_cache: home.join(".cache"),
        xdg_data: home.join(".local/share"),
        local: home.join("AppData/Local"),
    };
    if let Some(path) = base.var("XDG_CACHE_HOME") {
        base.xdg_cache = path;
    }
    if let Some(path) = base.var("XDG_DATA_HOME") {
        base.xdg_data = path;
    }
    if let Some(path) = base.var("LOCALAPPDATA") {
        base.local = path;
    }
    let toolchain = base
        .var("RUSTUP_HOME")
        .unwrap_or_else(|| home.join(".rustup"));
    base.javascript()
        .into_iter()
        .chain(base.packages())
        .map(|path| Cache {
            path,
            read_only: false,
        })
        .chain([Cache {
            path: toolchain,
            read_only: true,
        }])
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
        candidates(Path::new("/h"), os, &|name| vars.get(name).cloned())
            .into_iter()
            .map(|c| (c.path.to_string_lossy().replace('\\', "/"), c.read_only))
            .collect()
    }

    #[test]
    fn each_os_has_its_cache_folders_and_rustup_is_read_only() {
        let mac = paths(Os::Macos, &[]);
        for path in [
            "/h/.npm",
            "/h/Library/pnpm/store",
            "/h/Library/Caches/Yarn",
            "/h/.bun/install/cache",
            "/h/.cache/uv",
            "/h/Library/Caches/pip",
            "/h/.cargo/registry",
            "/h/.cargo/git",
            "/h/go/pkg/mod",
            "/h/.m2/repository",
            "/h/.gradle/caches",
            "/h/.deno",
            "/h/Library/Caches/deno",
        ] {
            assert!(mac.contains(&(path.to_owned(), false)), "{path}: {mac:?}");
        }
        assert!(mac.contains(&("/h/.rustup".to_owned(), true)));
        let linux = paths(Os::Other, &[("XDG_CACHE_HOME", "/x")]);
        for path in [
            "/x/yarn",
            "/x/uv",
            "/x/pip",
            "/x/deno",
            "/h/.local/share/pnpm/store",
        ] {
            assert!(
                linux.contains(&(path.to_owned(), false)),
                "{path}: {linux:?}"
            );
        }
        let windows = paths(Os::Windows, &[("LOCALAPPDATA", "/l")]);
        for path in [
            "/l/npm-cache",
            "/l/pnpm/store",
            "/l/Yarn/Cache",
            "/l/uv/cache",
            "/l/pip/Cache",
        ] {
            assert!(
                windows.contains(&(path.to_owned(), false)),
                "{path}: {windows:?}"
            );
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
