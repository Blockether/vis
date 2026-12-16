//! Select the read policy of the session named by the route or ticket.

use super::runtime;
use serde_json::Value;
use std::{io, path::PathBuf, rc::Rc, sync::Arc};
use vis_config::{Config, ConfigSources};
use vis_gateway_core::{
    ApiError, Request, Response,
    ports::LocalBoxFuture,
    services::{ApiFuture, Configuration, FileCall, FileContent, FileHost},
    store::Store,
};
use vis_guest::Namespace;
use vis_guest::jail::files::resolve_rule;
use vis_policy::{Access, Grants, Policy, Rule};
use vis_tools::native::index;
use vis_tools::native::{FileGrant, Scope};

pub(super) struct SessionFiles {
    pub store: Rc<dyn Store>,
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
        let global = config.global_raw();
        crate::host::spawn_blocking(move || {
            let (state, home) = runtime::host_roots(&state)?;
            let root = root.map(PathBuf::from).unwrap_or_else(|| home.clone());
            let root_dir = crate::server::canonical(&root)?;
            let mut policy = crate::policy_settings::policy(&global, &root_dir, &home, &state)?;
            policy.enabled = true;
            policy.read_write.push(home.clone());
            file_grant(String::new(), root_dir, home, state, policy)
        })
        .await
        .map_err(|_| unavailable())?
        .map_err(|_| denied())
    }

    async fn grant(&self, sid: String) -> Result<FileGrant, ApiError> {
        grant(&*self.store, &self.configuration, sid).await
    }
}

pub(super) async fn grant(
    store: &dyn Store,
    configuration: &Configuration,
    sid: String,
) -> Result<FileGrant, ApiError> {
    let facts = store
        .session_scope(sid.clone())
        .await?
        .ok_or_else(|| ApiError::new(404, "session-not-found", "No such session."))?;
    let root_dir = facts.root.ok_or_else(unavailable)?;
    let files = store
        .agent_get(sid.clone())
        .await?
        .map(|mut row| row["files"].take());
    let mut paths = configuration.paths.clone();
    paths.root = Some(root_dir.clone());
    let config = Config::read(configuration.files.clone(), paths, ConfigSources::default())
        .await
        .map_err(|_| denied())?;
    let state = PathBuf::from(&configuration.paths.home);
    let global = config.global_raw();
    let raw = config.raw();
    crate::host::spawn_blocking(move || {
        let (state, home) = runtime::host_roots(&state)?;
        let root_dir = PathBuf::from(root_dir);
        if crate::server::canonical(&root_dir)? != root_dir {
            return Err(io::ErrorKind::PermissionDenied.into());
        }
        search_settings(&state, &root_dir, &raw);
        let mut policy = runtime::filesystem_policy(&state, &home, &root_dir, &global, &raw)?;
        if let Some(files) = &files {
            policy = policy.restrict(grants(files, &root_dir, &home)?, &root_dir);
        }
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

pub(super) fn grants(
    files: &Value,
    root: &std::path::Path,
    home: &std::path::Path,
) -> io::Result<Grants> {
    let rules = |key| {
        files[key]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(Value::as_str)
            .map(|rule| resolve_rule(rule, root, home))
            .collect::<io::Result<Vec<_>>>()
    };
    Ok(Grants {
        write: rules("write")?,
        read_only: rules("read_only")?,
        deny: rules("deny")?,
    })
}

impl vis_gateway_core::council::Host for SessionFiles {
    fn check_files<'a>(
        &'a self,
        actor: &'a str,
        _child: Option<&'a str>,
        files: Option<&'a Value>,
    ) -> ApiFuture<'a, ()> {
        Box::pin(async move {
            let Some(files) = files.filter(|files| {
                files.as_object().is_some_and(|fields| {
                    fields
                        .values()
                        .any(|rules| rules.as_array().is_some_and(|rules| !rules.is_empty()))
                })
            }) else {
                return Ok(());
            };
            let grant = self.grant(actor.to_owned()).await?;
            let files = files.clone();
            crate::host::spawn_blocking(move || {
                let root = &grant.scope.root;
                let invalid = |message| ApiError::new(400, "invalid-request", message);
                let grants = grants(&files, root, &grant.scope.home)
                    .map_err(|_| invalid("Invalid subagent file rule."))?;
                let policy = grant.live.policy();
                let scope = vis_policy::Scope {
                    root,
                    scratch: None,
                };
                // The native jail opens literal writable roots. It cannot narrow
                // a root to a write glob, so do not open it for that request.
                if grants.write.iter().any(Rule::is_glob) {
                    return Err(invalid(
                        "The native jail requires literal child write rules.",
                    ));
                }
                if grants.write.iter().any(|rule| {
                    policy
                        .file_refusal(scope, rule.root(), Access::Write, false)
                        .is_some()
                }) {
                    return Err(invalid(
                        "files.write cannot grant a rule outside the parent's write access.",
                    ));
                }
                Ok(())
            })
            .await
            .map_err(|_| unavailable())?
        })
    }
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

    fn prewarm(&self, sid: String) -> LocalBoxFuture<'_, ()> {
        Box::pin(async move {
            if let Ok(grant) = self.grant(sid).await {
                index::prewarm(grant.scope.root);
            }
        })
    }

    fn files<'a>(
        &'a self,
        _: &'a Request,
        sid: Option<String>,
        call: FileCall,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            if matches!(
                call,
                FileCall::Browse { .. } | FileCall::CreateFolder { .. }
            ) {
                return self.picker().await?.pick(call).await;
            }
            let grant = self.grant(sid.ok_or_else(unavailable)?).await?;
            match call {
                FileCall::Sdk(action) => grant.sdk_action(action).await,
                FileCall::Suggest { .. } => {
                    let root = grant.scope.root.clone();
                    let mut rows = grant.read_action(call).await.map_err(file_error)?;
                    crate::host::spawn_blocking(move || {
                        crate::review::file_badges(&root, &mut rows);
                        rows
                    })
                    .await
                    .map_err(|_| unavailable())
                }
                _ => grant.read_action(call).await.map_err(file_error),
            }
        })
    }
}
