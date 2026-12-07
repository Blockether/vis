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

/// Move a session to another root folder. The store files it under the project of the new root.
pub(super) async fn change_root(
    g: &Gateway,
    facts: SessionFacts,
    path: &str,
) -> Result<SessionFacts, ApiError> {
    let root = g
        .services()
        .sessions
        .resolve_root(facts.root, path.into())
        .await?;
    let id = facts.session.id;
    let next = g
        .services()
        .store
        .session_change_root(id.clone(), root)
        .await?;
    g.services().sessions.release_session(id.clone()).await;
    next.ok_or_else(|| not_found("session", &id))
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
        .and_then(|f| f.root.clone())
        .ok_or_else(|| ApiError::new(409, "root-unavailable", "Session root is unavailable."))
}
