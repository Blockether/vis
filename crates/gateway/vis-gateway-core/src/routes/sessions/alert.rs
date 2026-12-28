use super::{answer, lookup, not_found, path_id};
use crate::{
    Gateway, Params, Request, Response,
    devices::{answer_banner, question_banner},
    services::ApiFuture,
    store::{TranscriptAttachments, TranscriptQuery},
};
use serde::Deserialize;
use serde_json::Value;
use vis_contract::{
    content::{self, Block},
    foreign,
    sessions::SessionAlert,
};

/// The part of a turn that an alert shows.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Answered {
    #[serde(deserialize_with = "foreign::filled")]
    request_kind: Option<String>,
    content: Value,
}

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
            return answer(200, SessionAlert { title, body });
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
            .map(|row| foreign::view::<Answered>(row.fields))
            .filter(|turn| turn.request_kind.as_deref() != Some("council"))
            .and_then(|turn| Block::read_all(turn.content))
            .map(|blocks| content::text(&blocks));
        let (title, body) = answer_banner(facts.session.title.as_deref(), prose.as_deref(), false);
        answer(200, SessionAlert { title, body })
    })
}
