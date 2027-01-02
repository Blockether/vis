//! Session-scoped Vis Browser. A private pipe carries the existing client tool protocol.
use serde::{Deserialize, Serialize};
use std::io::{self, BufRead, BufReader, Write};
use std::process::{Child, ChildStdout, Command, Stdio};
use vis_contract::{
    extensions::{
        ClientCall, ClientCallError, ClientCallResult, ClientCallResultFailure,
        ClientCallResultSuccess,
    },
    open::Any,
};

type Outcome<T> = Result<T, String>;

use vis_contract::extensions::{BrowserEngine as Engine, BrowserMethod as Method};

#[derive(Clone, Debug, Serialize, Eq, PartialEq)]
struct Tab {
    id: String,
    profile: String,
    engine: Engine,
}

#[derive(Clone, Debug)]
struct State {
    engine: Engine,
    profiles: Vec<String>,
    tabs: Vec<Tab>,
    sequence: u64,
    epoch: u128,
}

impl State {
    fn new(engine: Engine, profiles: Vec<String>) -> Self {
        Self {
            engine,
            profiles,
            tabs: Vec::new(),
            sequence: 0,
            epoch: std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap_or_default()
                .as_nanos(),
        }
    }

    fn index(&self, id: &str) -> Outcome<usize> {
        self.tabs
            .iter()
            .position(|tab| tab.id == id)
            .ok_or_else(|| "Unknown tab".into())
    }

    fn allocate(&mut self, profile: &str) -> Outcome<Tab> {
        if !self.profiles.iter().any(|name| name == profile) {
            return Err("Unknown profile".into());
        }
        self.sequence += 1;
        Ok(Tab {
            id: format!("tab-{:x}-{}", self.epoch, self.sequence),
            profile: profile.to_owned(),
            engine: self.engine,
        })
    }

    fn open(&mut self, profile: &str) -> Outcome<Tab> {
        if self.tabs.len() >= 16 {
            return Err("Too many tabs".into());
        }
        let tab = self.allocate(profile)?;
        self.tabs.push(tab.clone());
        Ok(tab)
    }

    fn switch(&mut self, id: &str, profile: &str) -> Outcome<Tab> {
        let index = self.index(id)?;
        let current = self.tabs.get(index).ok_or("Unknown tab")?;
        if current.profile == profile {
            return Ok(current.clone());
        }
        let tab = self.allocate(profile)?;
        *self.tabs.get_mut(index).ok_or("Unknown tab")? = tab.clone();
        Ok(tab)
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Selection {
    tab: String,
    profile: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Target {
    tab: String,
}

#[derive(Serialize)]
#[serde(tag = "operation", rename_all = "snake_case")]
enum Driver<'a> {
    Open { page: &'a Tab },
    Switch { previous: &'a str, page: &'a Tab },
    Close { tab: &'a str },
    ScanSafari { tab: &'a str },
    Scan { tab: &'a str },
}

#[derive(Debug)]
struct Adapter {
    directory: std::path::PathBuf,
    child: Child,
    output: BufReader<ChildStdout>,
}

fn safari_enabled(names: &std::path::Path) -> bool {
    names
        .parent()
        .and_then(std::path::Path::parent)
        .is_some_and(|root| root.join("safari-x.enabled").is_file())
}

impl Adapter {
    fn start(script: &std::ffi::OsStr, root: &std::ffi::OsStr) -> io::Result<Self> {
        let mut child = Command::new("node")
            .env_clear()
            .envs(
                [
                    "HOME",
                    "PATH",
                    "TMPDIR",
                    "SystemRoot",
                    "USERPROFILE",
                    "LOCALAPPDATA",
                    "TEMP",
                ]
                .into_iter()
                .filter_map(|k| std::env::var_os(k).map(|v| (k, v))),
            )
            .arg(script)
            .arg(root)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()?;
        let output = BufReader::new(
            child
                .stdout
                .take()
                .ok_or_else(|| io::Error::other("Missing driver pipe"))?,
        );
        Ok(Self {
            directory: std::path::Path::new(root).join("names"),
            child,
            output,
        })
    }
    fn run(&mut self, op: Driver<'_>) -> Outcome<Any> {
        let line = vis_codec::json::to_string(&op).map_err(|e| e.to_string())?;
        writeln!(
            self.child.stdin.as_mut().ok_or("Missing driver pipe")?,
            "{line}"
        )
        .map_err(|e| e.to_string())?;
        let mut response = String::new();
        self.output
            .read_line(&mut response)
            .map_err(|e| e.to_string())?;
        match serde_json::from_str::<ClientCallResult>(&response)
            .map_err(|_| "Browser driver disconnected")?
        {
            ClientCallResult::Success(ok) => Ok(ok.result.unwrap_or_default()),
            ClientCallResult::Failure(err) => Err(err.error.message),
        }
    }
}

impl Drop for Adapter {
    fn drop(&mut self) {
        drop(self.child.stdin.take());
        let _ = self.child.wait();
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Profile {
    profile: String,
}

fn profile_key(name: &str) -> Outcome<String> {
    if name.is_empty()
        || name.trim() != name
        || name.len() > 96
        || name.chars().any(char::is_control)
    {
        return Err("Invalid profile name".into());
    }
    Ok(vis_codec::etag::hex(name.as_bytes()))
}

fn handle(state: &mut State, driver: &mut Adapter, call: ClientCall) -> Outcome<Any> {
    if !call.args.is_empty() {
        return Err("Expected bound arguments".into());
    }
    let method = call
        .name
        .strip_prefix("browser.")
        .and_then(Method::from_wire)
        .ok_or("Unknown Browser method")?;
    let empty = call.kwargs.is_empty();
    let args = Any::Object(call.kwargs);
    let mut next = state.clone();
    let result = match method {
        Method::TabsList if empty => serde_json::to_value(&state.tabs),
        Method::ProfilesCreate => {
            let Profile { profile } =
                serde_json::from_value(args).map_err(|_| "Expected profile")?;
            let key = profile_key(&profile)?;
            if next.profiles.len() >= 32
                || next
                    .profiles
                    .iter()
                    .any(|name| name.eq_ignore_ascii_case(&profile))
            {
                return Err("Duplicate profile or profile limit reached".into());
            }
            let mut file = std::fs::File::create_new(driver.directory.join(key))
                .map_err(|_| "Cannot create profile")?;
            file.write_all(profile.as_bytes())
                .map_err(|_| "Cannot save profile")?;
            next.profiles.push(profile);
            serde_json::to_value(&next.profiles)
        }
        Method::ProfilesList => {
            if !empty {
                let Target { tab } = serde_json::from_value(args).map_err(|_| "Expected tab")?;
                state.index(&tab)?;
            }
            serde_json::to_value(&state.profiles)
        }
        Method::TabsOpen if empty => {
            let page = next.open("Default")?;
            driver.run(Driver::Open { page: &page })?;
            serde_json::to_value(page)
        }
        Method::ProfilesUse => {
            let Selection { tab, profile } =
                serde_json::from_value(args).map_err(|_| "Expected tab and profile")?;
            let page = next.switch(&tab, &profile)?;
            if tab != page.id {
                driver.run(Driver::Switch {
                    previous: &tab,
                    page: &page,
                })?;
            }
            serde_json::to_value(page)
        }
        Method::ScanX | Method::TabsClose => {
            let Target { tab } = serde_json::from_value(args).map_err(|_| "Expected tab")?;
            let index = next.index(&tab)?;
            if matches!(method, Method::ScanX) {
                if cfg!(target_os = "macos")
                    && next.tabs.get(index).is_some_and(|page| page.profile == "X")
                    && safari_enabled(&driver.directory)
                {
                    return driver.run(Driver::ScanSafari { tab: &tab });
                }
                return driver.run(Driver::Scan { tab: &tab });
            }
            driver.run(Driver::Close { tab: &tab })?;
            next.tabs.remove(index);
            Ok(Any::Null)
        }
        _ => return Err("Unexpected parameters".into()),
    }
    .map_err(|e| e.to_string())?;
    *state = next;
    Ok(result)
}

/// Keep the engine connection and the session's tab set together.
#[derive(Debug)]
pub struct Browser {
    state: State,
    driver: Adapter,
}

impl Browser {
    pub fn start(
        script: &std::ffi::OsStr,
        root: &std::ffi::OsStr,
        engine: Engine,
    ) -> io::Result<Self> {
        let directory = std::path::Path::new(root).join("names");
        let mut builder = std::fs::DirBuilder::new();
        #[cfg(unix)]
        {
            use std::os::unix::fs::DirBuilderExt;
            builder.mode(0o700);
        }
        builder.recursive(true).create(&directory)?;
        let mut profiles = vec!["Default".to_owned(), "X".to_owned()];
        for item in std::fs::read_dir(directory)? {
            let item = item?;
            let metadata = item.metadata()?;
            if !metadata.is_file() || metadata.len() > 96 {
                continue;
            }
            let name = std::fs::read_to_string(item.path())?;
            if profile_key(&name).ok().as_deref() == item.file_name().to_str()
                && !profiles.contains(&name)
            {
                profiles.push(name);
            }
        }
        if let Some(extra) = profiles.get_mut(2..) {
            extra.sort();
        }
        Ok(Self {
            state: State::new(engine, profiles),
            driver: Adapter::start(script, root)?,
        })
    }

    /// Validate the session handle before delegating the fixed search to the Mac host.
    pub fn shared_scan(&self, call: &ClientCall) -> bool {
        if !cfg!(target_os = "macos")
            || safari_enabled(&self.driver.directory)
            || call.name != "browser.scan_x"
            || !call.args.is_empty()
        {
            return false;
        }
        let Ok(Target { tab }) = serde_json::from_value(Any::Object(call.kwargs.clone())) else {
            return false;
        };
        self.state
            .tabs
            .iter()
            .any(|page| page.id == tab && page.profile == "X")
    }

    pub fn execute(&mut self, call: ClientCall) -> ClientCallResult {
        match handle(&mut self.state, &mut self.driver, call) {
            Ok(value) => ClientCallResultSuccess::new(Some(value)).into(),
            Err(message) => ClientCallResultFailure::new(ClientCallError {
                r#type: "BrowserError".into(),
                message,
            })
            .into(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn safari_requires_gateway_opt_in() {
        let home = tempfile::tempdir().unwrap();
        let names = home.path().join("session").join("names");
        assert!(!safari_enabled(&names));
        std::fs::write(home.path().join("safari-x.enabled"), []).unwrap();
        assert!(safari_enabled(&names));
    }

    #[test]
    fn switching_retires_the_handle_and_rejects_unknown_profiles() {
        let mut state = State::new(Engine::Webkit, vec!["Default".into(), "X".into()]);
        let tab = state.open("Default").unwrap();
        assert!(state.switch(&tab.id, "missing").is_err());
        let next = state.switch(&tab.id, "X").unwrap();
        assert_ne!(tab.id, next.id);
        assert!(state.index(&tab.id).is_err());
        assert_eq!(state.tabs, vec![next]);
    }
}
