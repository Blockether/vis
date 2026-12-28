//! Automatic session titles: the native host part. The rules are in
//! `vis_engine::title`.

use std::sync::Arc;

use super::NativeTurns;
use vis_contract::event::{Payload, PromptSuggested};

impl NativeTurns {
    /// Title the session at the start of a normal model turn. Local only.
    pub(super) async fn title_at_start(&self, sid: &str, request: &str, model_turn: bool) {
        if let Some(gw) = self.gateway().filter(|_| model_turn) {
            let epoch = self.0.runs.lock().active.get(sid).map_or_else(
                || crate::host::project_work::generation(sid),
                |run| run.project_epoch,
            );
            self.0
                .titling
                .at_start(
                    &gw,
                    (sid, epoch),
                    request,
                    crate::host::project_work::accepts,
                )
                .await;
        }
    }

    pub(super) fn predict(
        &self,
        sid: &str,
        epoch: u64,
        tid: &str,
        sample: vis_engine::title::ThreadSample,
    ) -> Option<tokio::task::AbortHandle> {
        let gw = self.gateway()?;
        let mut titler = self.0.factories.titler()?;
        titler.provider = super::guard::guarded(titler.provider, Arc::downgrade(&gw), sid, epoch);
        let events = self.0.events.clone();
        let sid = sid.to_owned();
        let tid = tid.to_owned();
        Some(self.0.tasks.lock().spawn(async move {
            if let Some(text) = sample.next_prompt(&titler, &tid).await {
                let suggested = Payload::SessionPromptSuggested(PromptSuggested {
                    turn_id: tid.into(),
                    text,
                });
                let _ = events
                    .publish_if(&sid, suggested, false, |_| {
                        crate::host::project_work::accepts(&sid, epoch)
                    })
                    .await;
            }
        }))
    }

    /// After a successful turn, ask a model for a better title. The turn does
    /// not wait for it.
    pub(super) fn title_after_turn(
        &self,
        sid: &str,
        epoch: u64,
        request: String,
        reply: String,
        succeeded: bool,
    ) {
        let Some(gw) = self.gateway().filter(|_| succeeded) else {
            return;
        };
        // The title call is masked with the secrets of the session, as a turn is.
        let titler = self.0.factories.titler().map(|mut titler| {
            titler.provider =
                super::guard::guarded(titler.provider, Arc::downgrade(&gw), sid, epoch);
            titler
        });
        let work = self.0.titling.after_turn(
            gw,
            titler,
            (sid.to_owned(), epoch),
            request,
            reply,
            crate::host::project_work::accepts,
        );
        self.0.tasks.lock().spawn(work);
    }
}
