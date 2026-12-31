//! Select the read policy of the session named by the route or ticket.

use super::runtime;
use crate::store::NativeStore;
use serde_json::Value;
use std::{io, path::PathBuf, sync::Arc};
use vis_config::{Config, ConfigSources};
use vis_contract::{env::Var, worker::Namespace};
use vis_gateway_core::{
    ApiError, Request, Response,
    ports::BoxFuture,
    services::{ApiFuture, Configuration, FileCall, FileContent, FileHost, FileReply},
    store::{SessionScope, Store},
};
use vis_policy::{Policy, Rule};
use vis_tools::native::index;
use vis_tools::native::{FileGrant, Scope};

pub(super) struct SessionFiles {
    pub store: Arc<NativeStore>,
    pub configuration: Configuration,
}

impl SessionFiles {
    async fn picker(&self) -> Result<FileGrant, ApiError> {
        let state = PathBuf::from(&self.configuration.paths.home);
        let root = self.configuration.paths.root.clone();
        let config = Config::read(
            self.configuration.files.clone(),
            self.configuration.paths.clone(),
            ConfigSources::default(),
        )
        .await
        .map_err(|_| denied())?;
        let host = config.host_sandbox().map_err(|_| denied())?;
        crate::host::spawn_blocking(move || {
            let (state, home) = runtime::host_roots(&state)?;
            let root = root.map(PathBuf::from).unwrap_or_else(|| home.clone());
            let root_dir = crate::server::canonical(&root)?;
            // The person chooses a folder of the home. No variable of the login shell changes
            // that, so the first choice does not wait for the shell.
            let mut policy =
                crate::policy_settings::policy_with(&host, &root_dir, &home, &state, &Var::now)?;
            policy.enabled = true;
            policy.read_write.push(home.clone());
            file_grant(String::new(), root_dir, home, state, policy)
        })
        .await
        .map_err(|_| unavailable())?
        .map_err(|_| denied())
    }

    async fn grant(&self, sid: String) -> Result<FileGrant, ApiError> {
        grant(&self.store, &self.configuration, sid).await
    }
}

pub(super) async fn grant(
    store: &NativeStore,
    configuration: &Configuration,
    sid: String,
) -> Result<FileGrant, ApiError> {
    let facts = session_scope(store, &sid).await?;
    grant_for(store, configuration, sid, facts).await
}

async fn session_scope(store: &dyn Store, sid: &str) -> Result<SessionScope, ApiError> {
    store
        .session_scope(sid.to_owned())
        .await?
        .ok_or_else(|| ApiError::new(404, "session-not-found", "No such session."))
}

async fn grant_for(
    store: &NativeStore,
    configuration: &Configuration,
    sid: String,
    facts: SessionScope,
) -> Result<FileGrant, ApiError> {
    runtime::check_open_project(store, facts.binding())
        .await
        .map_err(|_| denied())?;
    let identity = store.has_identity();
    let is_member = facts.is_member();
    let root_dir = facts.root.ok_or_else(unavailable)?;
    let mut paths = configuration.paths.clone();
    // The host never reads a settings file that a member can write.
    paths.root = (!is_member).then(|| root_dir.clone());
    let config = Config::read(configuration.files.clone(), paths, ConfigSources::default())
        .await
        .map_err(|_| denied())?;
    let state = PathBuf::from(&configuration.paths.home);
    let sandboxes = config.sandboxes().map_err(|_| denied())?;
    let raw = config.raw();
    crate::host::spawn_blocking(move || {
        let (state, home) = runtime::host_roots(&state)?;
        let root_dir = PathBuf::from(root_dir);
        if crate::server::canonical(&root_dir)? != root_dir {
            return Err(io::ErrorKind::PermissionDenied.into());
        }
        if !is_member {
            search_settings(&state, &root_dir, &raw);
        }
        let policy = runtime::session_policy(&state, &home, &root_dir, &sandboxes, identity)?;
        file_grant(sid, root_dir, home, state, policy)
    })
    .await
    .map_err(|_| unavailable())?
    .map_err(|error| match error.kind() {
        io::ErrorKind::NotFound => unavailable(),
        _ => denied(),
    })
}

/// Give the file index of `root_dir` its `grep` settings and keep the
/// frecency history in the state folder.
pub(super) fn search_settings(state: &std::path::Path, root_dir: &std::path::Path, raw: &Value) {
    index::open_frecency(&state.join("search").join("frecency"));
    index::configure(root_dir, index::Settings::from_config(raw));
}

#[inline(never)]
fn file_grant(
    sid: String,
    root_dir: PathBuf,
    home: PathBuf,
    state: PathBuf,
    mut policy: Policy,
) -> io::Result<FileGrant> {
    policy
        .deny_read
        .push(Rule::literal(state).map_err(io::Error::other)?);
    Ok(FileGrant {
        scope: Scope {
            session: sid.clone(),
            namespace: Namespace(sid),
            root: root_dir,
            scratch: None,
            home,
        },
        live: Arc::new(runtime::WorkerAuthority::new(policy, None)),
    })
}

fn unavailable() -> ApiError {
    ApiError::new(409, "root-unavailable", "Session root is unavailable.")
}

fn denied() -> ApiError {
    ApiError::new(
        403,
        "file-access-denied",
        "The session may not read that file.",
    )
}

fn file_error(error: ApiError) -> ApiError {
    match error.status {
        403 => denied(),
        404 => ApiError::new(404, "not-a-file", "no such file"),
        _ => error,
    }
}

impl FileHost for SessionFiles {
    fn check_reference<'a>(
        &'a self,
        _: &'a Request,
        sid: String,
        path: String,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            self.grant(sid)
                .await?
                .check_reference(path)
                .await
                .map_err(file_error)
        })
    }

    fn content<'a>(
        &'a self,
        req: &'a Request,
        sid: String,
        call: FileContent,
    ) -> ApiFuture<'a, Response> {
        Box::pin(async move {
            self.grant(sid)
                .await?
                .content(req, call)
                .await
                .map_err(file_error)
        })
    }

    fn prewarm(&self, sid: String) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            // The host does not index the folder of a member on its own.
            let Ok(Some(facts)) = self.store.session_scope(sid.clone()).await else {
                return;
            };
            if facts.is_member() {
                return;
            }
            let grant = grant_for(&self.store, &self.configuration, sid, facts).await;
            if let Ok(grant) = grant {
                index::prewarm(grant.scope.root);
            }
        })
    }

    fn files<'a>(
        &'a self,
        request: &'a Request,
        sid: Option<String>,
        call: FileCall,
    ) -> ApiFuture<'a, FileReply> {
        Box::pin(async move {
            if matches!(
                call,
                FileCall::Browse { .. } | FileCall::CreateFolder { .. }
            ) {
                if request.is_remote_host() {
                    let folders = request.pick_host_folder(call).await?;
                    return Ok(FileReply::Remote(folders));
                }
                return self.picker().await?.pick(call).await;
            }
            let sid = sid.ok_or_else(unavailable)?;
            let facts = session_scope(&*self.store, &sid).await?;
            // These programs run on the gateway host, outside the jail.
            if facts.is_member() && matches!(call, FileCall::Open { .. } | FileCall::Openers) {
                return Err(denied());
            }
            let grant = grant_for(&self.store, &self.configuration, sid, facts).await?;
            match call {
                FileCall::Sdk(action) => grant.sdk_action(action).await,
                FileCall::Suggest { .. } => {
                    let root = grant.scope.root.clone();
                    let mut reply = grant.read_action(call).await.map_err(file_error)?;
                    crate::host::spawn_blocking(move || {
                        if let FileReply::Suggestions(files) = &mut reply {
                            crate::review::file_badges(&root, files);
                        }
                        reply
                    })
                    .await
                    .map_err(|_| unavailable())
                }
                _ => grant.read_action(call).await.map_err(file_error),
            }
        })
    }
}
