//! Automatic session titles: the native host part. The rules are in
//! `vis_engine::title`.

use std::rc::Rc;

use super::NativeTurns;

impl NativeTurns {
    /// Title the session at the start of a normal model turn. Local only.
    pub(super) async fn title_at_start(&self, sid: &str, request: &str, model_turn: bool) {
        if let Some(gw) = self.gateway().filter(|_| model_turn) {
            self.0.titling.at_start(&gw, sid, request).await;
        }
    }

    pub(super) fn predict(
        &self,
        sid: &str,
        tid: &str,
        sample: vis_engine::title::ThreadSample,
    ) -> Option<tokio::task::AbortHandle> {
        let gw = self.gateway()?;
        let mut titler = self.0.factories.titler()?;
        titler.provider = super::guard::guarded(titler.provider, Rc::downgrade(&gw), sid);
        let events = self.0.events.clone();
        let sid = sid.to_owned();
        let tid = tid.to_owned();
        Some(self.0.tasks.borrow_mut().spawn_local(async move {
            if let Some(text) = sample.next_prompt(&titler, &tid).await {
                let fields = vis_events::Fields::from_iter([
                    ("turn_id".into(), tid.into()),
                    ("text".into(), text.into()),
                ]);
                let _ = events
                    .publish(
                        &sid,
                        vis_events::Kind::SessionPromptSuggested,
                        fields,
                        false,
                        false,
                    )
                    .await;
            }
        }))
    }

    /// After a successful turn, ask a model for a better title. The turn does
    /// not wait for it.
    pub(super) fn title_after_turn(
        &self,
        sid: &str,
        request: String,
        reply: String,
        succeeded: bool,
    ) {
        let Some(gw) = self.gateway().filter(|_| succeeded) else {
            return;
        };
        // The title call is masked with the secrets of the session, as a turn is.
        let titler = self.0.factories.titler().map(|mut titler| {
            titler.provider = super::guard::guarded(titler.provider, Rc::downgrade(&gw), sid);
            titler
        });
        let work = self
            .0
            .titling
            .after_turn(gw, titler, sid.to_owned(), request, reply);
        self.0.tasks.borrow_mut().spawn_local(work);
    }
}
