use super::{answer, lookup, not_found, path_id};
use crate::{
    Gateway, Params, Request, Response,
    devices::{answer_banner, question_banner},
    services::ApiFuture,
    store::{TranscriptAttachments, TranscriptQuery},
};
use serde_json::json;
use vis_contract::content::{self, Block};

pub(super) fn route<'a>(g: &'a Gateway, r: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        let facts = lookup(g, &id)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        if r.query_str("reason").as_deref() == Some("question") {
            let forms = g.views().inputs(&facts.session.id);
            let form = forms.first();
            let (title, body) = question_banner(
                form.map(|form| form.title.as_str()),
                form.and_then(|form| form.description.as_deref()),
            );
            return answer(200, json!({"title":title,"body":body}));
        }
        let page = g
            .services()
            .store
            .transcript(
                facts.session.id,
                TranscriptQuery {
                    limit: Some(1),
                    attachments: TranscriptAttachments::Descriptors,
                    ..Default::default()
                },
            )
            .await
            .ok();
        let prose = page
            .and_then(|mut p| p.rows.pop())
            .filter(|row| row.fields["request_kind"] != "council")
            .and_then(|mut row| Block::read_all(row.fields["content"].take()))
            .map(|blocks| content::text(&blocks));
        let (title, body) = answer_banner(facts.session.title.as_deref(), prose.as_deref(), false);
        answer(200, json!({"title":title,"body":body}))
    })
}
