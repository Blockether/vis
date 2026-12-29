use super::{answer, lookup, not_found, path_id};
use crate::{
    Gateway, Param, Params, QueryKey, Request, Response,
    devices::{answer_banner, question_banner},
    services::ApiFuture,
    store::{TranscriptAttachments, TranscriptQuery},
};
use vis_contract::{
    content,
    sessions::{AlertReason, SessionAlert},
    steps::StepLimit,
    turns::RequestKind,
};

pub(super) fn route<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let reason = r.query_word(QueryKey::Reason)?;
        let id = path_id(p, Param::Sid);
        let facts = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        if reason == Some(AlertReason::Question) {
            let forms = g.views().inputs(&facts.session.id);
            let form = forms.first();
            let (title, body) = question_banner(
                form.map(|form| form.title.as_str()),
                form.and_then(|form| form.description.as_deref()),
            );
            return answer(200, SessionAlert { title, body });
        }
        let page = g
            .services()
            .store
            .transcript(
                facts.session.id,
                TranscriptQuery {
                    limit: Some(1),
                    // The alert shows the answer and no step.
                    step_limit: Some(StepLimit { steps: 1, bytes: 0 }),
                    attachments: TranscriptAttachments::Descriptors,
                    ..Default::default()
                },
            )
            .await
            .ok();
        let prose = page
            .and_then(|mut p| p.rows.pop())
            .filter(|row| row.turn.request_kind != RequestKind::Council)
            .map(|row| content::text(&row.turn.content));
        let (title, body) = answer_banner(facts.session.title.as_deref(), prose.as_deref(), false);
        answer(200, SessionAlert { title, body })
    })
}
