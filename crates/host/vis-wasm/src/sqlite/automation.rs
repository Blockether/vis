//! Generation-27 automation commands over the OPFS worker.
use super::{SqliteStore, json_column, statement};
use crate::sql::*;
use serde_json::{Value, json};
use vis_core::{
    automation::{Automation, Owner, Run, RunFilter},
    store::{StoreError, StoreFuture, StoreResult},
};

fn owner(v: &Value) -> Option<Owner> {
    Some(Owner {
        extension: v["owner_extension"].as_str()?.into(),
        key: v["owner_key"].as_str()?.into(),
        root: v["owner_root"].as_str().unwrap_or_default().into(),
    })
}
fn row(mut v: Value) -> StoreResult<Automation> {
    let o = owner(&v);
    v["definition"] = json_column(&v, "definition")?.ok_or(StoreError::Failed)?;
    v["enabled"] = json!(v["enabled"].as_i64() == Some(1));
    v["owner"] = json!(o);
    serde_json::from_value(v).map_err(|_| StoreError::Failed)
}
fn run(mut v: Value) -> StoreResult<Run> {
    v["is_silent"] = json!(v["is_silent"].as_i64() == Some(1));
    serde_json::from_value(v).map_err(|_| StoreError::Failed)
}

impl SqliteStore {
    pub(super) fn autos(&self, id: Option<String>) -> StoreFuture<'_, Vec<Automation>> {
        Box::pin(async move {
            let (query, values) = id.map_or((AUTO_LIST, json!([])), |id| (AUTO_GET, json!([id])));
            self.query(query, values)
                .await?
                .into_iter()
                .map(row)
                .collect()
        })
    }
    pub(super) fn auto_put(&self, a: Automation) -> StoreFuture<'_, ()> {
        Box::pin(async move {
            self.query(
                AUTO_PUT,
                json!([
                    a.id,
                    a.name,
                    i64::from(a.enabled),
                    a.definition.to_string(),
                    a.webhook_secret,
                    a.callback_secret,
                    a.created_at,
                    a.updated_at
                ]),
            )
            .await?;
            Ok(())
        })
    }
    pub(super) fn auto_delete(&self, id: String) -> StoreFuture<'_, bool> {
        Box::pin(async move { self.auto_changed(AUTO_DELETE, json!([id])).await })
    }
    pub(super) fn auto_runs(&self, f: RunFilter) -> StoreFuture<'_, Vec<Run>> {
        Box::pin(async move {
            self.query(
                AUTO_RUNS,
                json!([
                    f.automation_id,
                    f.status,
                    f.session_id,
                    f.limit.unwrap_or(50)
                ]),
            )
            .await?
            .into_iter()
            .map(run)
            .collect()
        })
    }
    pub(super) fn auto_run(&self, id: String) -> StoreFuture<'_, Option<Run>> {
        Box::pin(async move {
            self.query(AUTO_RUN_GET, json!([id]))
                .await?
                .pop()
                .map(run)
                .transpose()
        })
    }
    pub(super) fn auto_claim(&self, r: Run) -> StoreFuture<'_, Option<Run>> {
        Box::pin(async move {
            let mut rows = self
                .queries(&[
                    statement(
                        AUTO_CLAIM,
                        json!([
                            r.id,
                            r.automation_id,
                            r.trigger_kind,
                            r.trigger_key,
                            r.status,
                            r.reason,
                            r.request,
                            r.scheduled_at,
                            r.created_at,
                            r.started_at,
                            r.finished_at,
                            r.session_id,
                            r.turn_id,
                            r.answer,
                            r.error,
                            i64::from(r.is_silent),
                            null,
                            null
                        ]),
                    ),
                    statement(AUTO_RUN_GET, json!([r.id])),
                ])
                .await?;
            rows[1]
                .as_array_mut()
                .ok_or(StoreError::Failed)?
                .pop()
                .map(run)
                .transpose()
        })
    }
    pub(super) fn auto_update(&self, r: Run, expected: String) -> StoreFuture<'_, bool> {
        Box::pin(async move {
            self.auto_changed(
                AUTO_UPDATE,
                json!([
                    r.id,
                    r.status,
                    r.reason,
                    r.started_at,
                    r.finished_at,
                    r.session_id,
                    r.turn_id,
                    r.answer,
                    r.error,
                    i64::from(r.is_silent),
                    expected
                ]),
            )
            .await
        })
    }
    async fn auto_changed(&self, sql: &str, args: Value) -> StoreResult<bool> {
        let answer = self
            .queries(&[
                statement(sql, args),
                statement("SELECT changes() n", json!([])),
            ])
            .await?;
        Ok(answer[1][0]["n"].as_i64().ok_or(StoreError::Failed)? > 0)
    }
}

use vis_core::automation::Delivery;
impl SqliteStore {
    pub(super) fn auto_delivery_put(&self, d: Delivery) -> StoreFuture<'_, bool> {
        Box::pin(async move {
            self.auto_changed(
                AUTO_DELIVERY_PUT,
                json!([
                    d.id,
                    d.run_id,
                    d.event,
                    d.payload,
                    d.status,
                    d.attempts,
                    d.next_attempt_at,
                    d.last_error,
                    d.created_at,
                    d.updated_at
                ]),
            )
            .await
        })
    }
    pub(super) fn auto_delivery_due(&self, now: i64, limit: i64) -> StoreFuture<'_, Vec<Delivery>> {
        Box::pin(async move {
            self.query(AUTO_DELIVERY_DUE, json!([now, limit]))
                .await?
                .into_iter()
                .map(|v| serde_json::from_value(v).map_err(|_| StoreError::Failed))
                .collect()
        })
    }
    pub(super) fn auto_delivery_update(&self, d: Delivery) -> StoreFuture<'_, bool> {
        Box::pin(async move {
            self.auto_changed("UPDATE automation_delivery SET status=?2,attempts=?3,next_attempt_at=?4,last_error=?5,updated_at=?6 WHERE id=?1",json!([d.id,d.status,d.attempts,d.next_attempt_at,d.last_error,d.updated_at])).await
        })
    }
}
