use crate::native::{Session, files::denied};
use serde_json::Value;
use std::{path::PathBuf, sync::Arc};
use vis_gateway_core::{
    ApiError, Request,
    services::{ApiFuture, ShellCall, ShellHost, WorkAnswer, WorkCall},
};

/// The host maps a live SDK lease to its own session actor and grant roots.
/// The trusted root list is extension write grants plus session scratch.
#[derive(Clone, Debug)]
pub struct SdkSession {
    pub actor: Arc<Session>,
    pub extension_write_roots: Vec<PathBuf>,
}

#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct SdkShell<F>(pub F);
impl<F> ShellHost for SdkShell<F>
where
    F: Fn(&Request, &str) -> Result<SdkSession, ApiError> + Send + Sync,
{
    fn shell<'a>(
        &'a self,
        request: &'a Request,
        session: String,
        call: ShellCall,
    ) -> ApiFuture<'a, Value> {
        Box::pin(async move {
            let admitted = (self.0)(request, &session)?;
            if admitted.actor.session_id() != session {
                return Err(denied());
            }
            if let ShellCall::Start(body) = &call
                && !body.allow_read_write.is_empty()
            {
                if !body.is_jailed {
                    return Err(denied());
                }
                for path in &body.allow_read_write {
                    let path = Some(PathBuf::from(path))
                        .filter(|p| p.is_absolute())
                        .ok_or_else(denied)?;
                    let path =
                        vis_guest::jail::files::real_or_missing(&path).map_err(|_| denied())?;
                    if !admitted
                        .extension_write_roots
                        .iter()
                        .any(|root| path.starts_with(root))
                    {
                        return Err(denied());
                    }
                }
            }
            admitted.actor.sdk_shell(call).await
        })
    }
}

/// Combine SDK admission and the host's session registry on the same port.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct ManagedShell<B, F> {
    pub sdk: B,
    pub lookup: F,
}

impl<B, F> ShellHost for ManagedShell<B, F>
where
    B: ShellHost,
    F: Fn(&str) -> Option<Arc<Session>> + Send + Sync,
{
    fn shell<'a>(
        &'a self,
        request: &'a Request,
        session: String,
        call: ShellCall,
    ) -> ApiFuture<'a, Value> {
        self.sdk.shell(request, session, call)
    }

    fn work<'a>(&'a self, session: String, call: WorkCall) -> ApiFuture<'a, WorkAnswer> {
        Box::pin(async move {
            match (self.lookup)(&session) {
                Some(actor) if actor.session_id() == session => actor.managed_work(call).await,
                _ => call.offline(),
            }
        })
    }
}
