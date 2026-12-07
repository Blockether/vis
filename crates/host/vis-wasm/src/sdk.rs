//! Named SDK state in the browser database. The route checks the client lease.
use crate::sqlite::{SqliteStore, statement};
use serde_json::{Map, Value, json};
use vis_core::{
    services::ApiFuture,
    store::{StoreError::Failed, StoreResult},
    turns::{State, Turns},
};

pub(crate) struct SdkState(pub SqliteStore);

impl Turns for SdkState {
    fn sdk_state(&self, owner: String, op: State) -> ApiFuture<'_, Value> {
        Box::pin(async move { Ok(apply(&self.0, owner, op).await?) })
    }
}

const READ: &str = "SELECT value FROM sdk_state WHERE owner=?1 AND key=?2";
const WRITE: &str = "INSERT INTO sdk_state VALUES(?1,?2,?3)
    ON CONFLICT(owner,key) DO UPDATE SET value=excluded.value";
const REMOVE: &str = "DELETE FROM sdk_state WHERE owner=?1 AND key=?2";

fn decode(row: &Value) -> StoreResult<Value> {
    serde_json::from_str(row["value"].as_str().ok_or(Failed)?).map_err(|_| Failed)
}

pub(crate) async fn apply(store: &SqliteStore, owner: String, op: State) -> StoreResult<Value> {
    let (statements, result) = match op {
        State::List => {
            let rows = store
                .sidecar(&[statement(
                    "SELECT key,value FROM sdk_state WHERE owner=?1 ORDER BY key",
                    json!([owner]),
                )])
                .await?;
            let mut list = Map::new();
            for row in rows[0].as_array().ok_or(Failed)? {
                list.insert(row["key"].as_str().ok_or(Failed)?.to_owned(), decode(row)?);
            }
            return Ok(json!({"value":list}));
        }
        State::Get(key) => {
            let rows = store
                .sidecar(&[statement(READ, json!([owner, key]))])
                .await?;
            return Ok(if let Some(row) = rows[0].get(0) {
                json!({"found":true,"value":decode(row)?})
            } else {
                json!({"found":false,"value":null})
            });
        }
        State::Set(key, value) => (
            vec![statement(WRITE, json!([owner, key, value.to_string()]))],
            None,
        ),
        State::Update(values) => (
            values
                .into_iter()
                .map(|(key, value)| statement(WRITE, json!([owner, key, value.to_string()])))
                .collect(),
            None,
        ),
        State::Delete(key) => (vec![statement(REMOVE, json!([owner, key]))], None),
        State::Clear => (
            vec![statement(
                "DELETE FROM sdk_state WHERE owner=?1",
                json!([owner]),
            )],
            None,
        ),
        State::Pop(key, default) => (
            vec![statement(
                "DELETE FROM sdk_state WHERE owner=?1 AND key=?2 RETURNING value",
                json!([owner, key]),
            )],
            Some(default),
        ),
    };
    let rows = store.sidecar(&statements).await?;
    let value = match result {
        Some(default) => rows[0].get(0).map(decode).transpose()?.unwrap_or(default),
        None => Value::Null,
    };
    Ok(json!({"value":value}))
}
