use super::*;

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
