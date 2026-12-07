use super::*;

pub(super) fn branches<'a>(
    g: &'a Gateway,
    _: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let facts = facts(g, &id).await?;
        let root = root_of(&facts)?;
        answer(200, g.services().sessions.branches(root, None).await?)
    })
}

/// The cached version-control state. It never waits for a version-control process.
pub(super) fn vc<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let facts = facts(g, &id).await?;
        let Some(sid) = facts.as_ref().map(|f| f.session.id.clone()) else {
            return Err(not_found("session", &id));
        };
        let root = root_of(&facts)?;
        answer(200, g.services().sessions.session_vc(sid, root).await?)
    })
}

pub(super) fn switch<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let body = req.body_json().await?;
        let facts = facts(g, &id).await?;
        if facts
            .as_ref()
            .is_some_and(|f| f.session.archived_at.is_some())
        {
            return Err(
                ApiError::new(409, "session-archived", "session is archived")
                    .extra("session_id", id),
            );
        }
        if g.services().events.working(&id) {
            return Err(ApiError::new(
                409,
                "session-busy",
                "this session is still working - switch the branch once its turn is done",
            )
            .extra("session_id", id));
        }
        let branch = body
            .get("branch")
            .and_then(Value::as_str)
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| invalid("branch must be a non-blank string"))?;
        let root = root_of(&facts)?;
        answer(
            200,
            g.services()
                .sessions
                .branches(root, Some(branch.into()))
                .await?,
        )
    })
}

pub(super) fn root<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let Some(facts) = facts(g, &id).await? else {
            return answer(200, json!({"workspace":null}));
        };
        let body = req.body_json().await?;
        let path = body
            .get("path")
            .and_then(Value::as_str)
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .ok_or_else(|| invalid("Path is blank"))?;
        let root = g
            .services()
            .sessions
            .resolve_root(facts.workspace.map(|w| w.root), path.into())
            .await?;
        let id = facts.session.id;
        let next = g
            .services()
            .store
            .session_change_root(id.clone(), root)
            .await?;
        g.services().sessions.release_session(id).await;
        answer(
            200,
            json!({"workspace":stored_workspace(next.as_ref().and_then(|f| f.workspace.as_ref()))}),
        )
    })
}

async fn facts(g: &Gateway, id: &str) -> Result<Option<SessionFacts>, ApiError> {
    if !valid_uuid(id) {
        return Err(not_found("session", id));
    }
    lookup(g, id).await
}

fn root_of(facts: &Option<SessionFacts>) -> Result<String, ApiError> {
    facts
        .as_ref()
        .and_then(|f| f.workspace.as_ref())
        .map(|w| w.root.clone())
        .ok_or_else(|| {
            ApiError::new(
                409,
                "workspace-unavailable",
                "Session workspace is unavailable.",
            )
        })
}
