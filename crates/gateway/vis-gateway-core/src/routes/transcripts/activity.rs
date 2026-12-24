use super::*;
use crate::{
    Body,
    ports::BoxFuture,
    store::{ActivityPage, ActivityQuery, Store, StoreError, StoreResult},
};
use futures_core::Stream;
use std::{
    pin::Pin,
    sync::Arc,
    task::{Context, Poll},
};
use vis_contract::activity::Projection;

mod text;

const ROW_LIMIT: usize = 32;
const SEARCH_LIMIT: usize = 512;
const INCOMPLETE: &[u8] = b"\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n";

fn integer(req: &Request, key: &str) -> Result<Option<i64>, ApiError> {
    req.query_raw(key)
        .map(|s| {
            s.parse()
                .map_err(|_| bad("Activity page parameters must be integers"))
        })
        .transpose()
}

fn bad(message: &'static str) -> ApiError {
    ApiError::new(400, "invalid_activity_page", message).public(message)
}

fn missing() -> ApiError {
    ApiError::new(
        404,
        "activity_not_found",
        "Activity history not found in this session",
    )
}

async fn load(
    g: &Gateway,
    req: &Request,
    p: Params<'_>,
    full: bool,
) -> Result<(String, String, ActivityPage), ApiError> {
    let (sid, aid) = (path_id(p.clone(), "sid"), path_id(p, "aid"));
    let loaded = if valid_uuid(&sid) && valid_uuid(&aid) {
        let after = if full {
            0
        } else {
            integer(req, "after")?.unwrap_or_default()
        };
        let limit = if full {
            ROW_LIMIT as i64
        } else {
            integer(req, "limit")?.unwrap_or(ROW_LIMIT as i64)
        };
        let search = if full { None } else { req.query_raw("q") };
        if after < 0
            || !(1..=ROW_LIMIT as i64).contains(&limit)
            || search
                .as_ref()
                .is_some_and(|s| s.encode_utf16().count() > SEARCH_LIMIT)
        {
            return Err(bad("Invalid Activity page parameters"));
        }
        g.services()
            .store
            .activity_page(
                sid.to_ascii_lowercase(),
                aid.to_ascii_lowercase(),
                ActivityQuery {
                    after,
                    limit: limit as usize,
                    search,
                },
            )
            .await?
    } else {
        None
    };
    let revision = integer(req, "revision")?;
    let page = loaded.ok_or_else(missing)?;
    if revision.is_some_and(|r| r != page.revision) {
        const MESSAGE: &str = "Activity changed; reload the history and retry";
        return Err(ApiError::new(409, "activity_changed", MESSAGE).public(MESSAGE));
    }
    Ok((sid.to_ascii_lowercase(), aid.to_ascii_lowercase(), page))
}

fn rows(page: &ActivityPage) -> StoreResult<Projection> {
    Projection::deserialize(&page.projection).map_err(|_| StoreError::Failed)
}

pub(super) fn page<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move { answer(200, load(g, req, p, false).await?.2.projection) })
}

pub(super) fn export<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let (sid, aid, page) = load(g, req, p, true).await?;
        let first = text::chunk(&rows(&page)?, true);
        let mut response = Response::empty(200);
        response
            .headers
            .insert("content-type", "text/plain; charset=utf-8");
        response.headers.insert(
            "content-disposition",
            format!("attachment; filename=\"activity-{aid}.txt\""),
        );
        response
            .headers
            .insert("x-vis-activity-revision", page.revision.to_string());
        response.body = Body::Stream(Box::pin(Export {
            store: g.services().store.clone(),
            sid,
            aid,
            revision: page.revision,
            next: page.next_after,
            first: Some(first),
            pending: None,
        }));
        Ok(response)
    })
}

type ReadPage = BoxFuture<'static, StoreResult<Option<ActivityPage>>>;

struct Export {
    store: Arc<dyn Store>,
    sid: String,
    aid: String,
    revision: i64,
    next: Option<i64>,
    first: Option<Vec<u8>>,
    pending: Option<ReadPage>,
}

impl Stream for Export {
    type Item = Vec<u8>;

    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        if let Some(first) = self.first.take() {
            return Poll::Ready(Some(first));
        }
        let Some(after) = self.next else {
            return Poll::Ready(None);
        };
        let mut future = self.pending.take().unwrap_or_else(|| {
            let (store, sid, aid) = (self.store.clone(), self.sid.clone(), self.aid.clone());
            Box::pin(async move {
                store
                    .activity_page(
                        sid,
                        aid,
                        ActivityQuery {
                            after,
                            limit: ROW_LIMIT,
                            search: None,
                        },
                    )
                    .await
            })
        });
        let Poll::Ready(result) = future.as_mut().poll(cx) else {
            self.pending = Some(future);
            return Poll::Pending;
        };
        self.next = None;
        if let Ok(Some(page)) = result
            && page.revision == self.revision
            && page.after == after
            && page.next_after.is_none_or(|next| next > after)
            && let Ok(rows) = rows(&page)
        {
            self.next = page.next_after;
            return Poll::Ready(Some(text::chunk(&rows, false)));
        }
        Poll::Ready(Some(INCOMPLETE.to_vec()))
    }
}
