//! Automatic session titles: the native host part. The rules are in
//! `vis_engine::title`.

use super::NativeTurns;

impl NativeTurns {
    /// Title the session at the start of a normal model turn. Local only.
    pub(super) async fn title_at_start(&self, sid: &str, request: &str, model_turn: bool) {
        if let Some(gw) = self.gateway().filter(|_| model_turn) {
            self.0.titling.at_start(&gw, sid, request).await;
        }
    }

    /// After a successful turn, ask a model for a better title. The turn does
    /// not wait for it.
    pub(super) fn title_after_turn(&self, sid: &str, request: String, succeeded: bool) {
        let Some(gw) = self.gateway().filter(|_| succeeded) else {
            return;
        };
        let work =
            self.0
                .titling
                .after_turn(gw, self.0.factories.titler(), sid.to_owned(), request);
        self.0.tasks.borrow_mut().spawn_local(work);
    }
}
