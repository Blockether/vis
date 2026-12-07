//! Restore snapshot rows in one worker transaction.
#[path = "../../../../../store/vis-store-sqlite/src/snapshot_plan.rs"]
mod plan;

use super::{
    ApiError, BrowserClock, Clock, S, SessionFacts, SnapshotImport, SqliteStore, json, snapshot,
    statement,
};
use crate::ports::BrowserRandom;
use plan::{Fields, INVALID, Invalid, Plan, s, set};
use serde_json::{Map, Value};
use vis_codec::{etag::sha256_hex, storage::base64_encode};
use vis_core::{ports::Random, store::StoreError};

impl From<Invalid> for ApiError {
    fn from(Invalid(reason): Invalid) -> Self {
        ApiError::new(400, "session/invalid-snapshot", reason).public(reason)
    }
}

fn uuid() -> Result<String, ApiError> {
    BrowserRandom
        .uuid()
        .ok_or_else(|| StoreError::Failed.into())
}

fn too_large() -> ApiError {
    let message = "The session snapshot exceeds the browser store limit";
    ApiError::new(413, "session/snapshot-too-large", message).public(message)
}

fn row(table: &'static str, fields: Fields) -> Result<Value, ApiError> {
    let values = fields
        .into_iter()
        .map(|(key, value)| {
            let wire = match value {
                S::Null => Value::Null,
                S::Bool(v) => json!(u8::from(v)),
                S::Integer(v) if v.unsigned_abs() >= (1 << 53) => {
                    json!({"$vis":"integer","value":v.to_string()})
                }
                S::Integer(v) => json!(v),
                S::I8(v) => json!(v),
                S::I16(v) => json!(v),
                S::I32(v) => json!(v),
                S::F64(v) => json!(f64::from_bits(v)),
                S::String(v) => json!(v),
                S::Bytes(v) => json!({"$vis":"bytes","value":base64_encode(&v)}),
                _ => return Err(ApiError::from(INVALID)),
            };
            Ok((key, wire))
        })
        .collect::<Result<Map<_, _>, ApiError>>()?;
    Ok(json!([table, values]))
}

pub(super) async fn restore(
    store: &SqliteStore,
    bytes: Vec<u8>,
    limit: usize,
    options: SnapshotImport,
) -> Result<(SessionFacts, bool), ApiError> {
    let now = BrowserClock.wall_ms() as i64;
    let is_atif = bytes
        .first()
        .is_some_and(|b| matches!(b, b' ' | b'\t' | b'\n' | b'\r' | b'{' | b'['));
    let tree = if is_atif {
        snapshot::decode_atif(&bytes, now, limit)?
    } else {
        snapshot::decode(&bytes, limit)?
    };
    let plan = Plan::read(&tree)?;
    let key = options.key.filter(|key| !key.is_empty());
    let root = match (&options.root, &options.group_id) {
        (Some(root), _) => root.clone(),
        (None, Some(group)) => {
            let rows = store.queries(&[statement("SELECT p.workspace_root FROM session_group g JOIN project p ON g.project_id=p.id WHERE g.id=?1", json!([group]))]).await?;
            rows[0][0]["workspace_root"]
                .as_str()
                .unwrap_or("/browser")
                .to_owned()
        }
        _ => "/browser".into(),
    };
    let (sid, state, workspace) = (uuid()?, uuid()?, uuid()?);
    let now = S::Integer(now);
    let mut imported = json!({"session_id":plan.original});
    let hash_key = if is_atif {
        if let Some(model) = plan.atif_model_name() {
            imported["atif_model_name"] = json!(model);
        }
        "atif_sha256"
    } else {
        "snapshot_sha256"
    };
    imported[hash_key] = json!(sha256_hex(&bytes));
    if let Some(key) = &key {
        imported["key"] = json!(key);
    }
    let mut soul = plan.soul();
    set(
        &mut soul,
        &[
            ("id", s(&sid)),
            ("claimed_at", now.clone()),
            ("owner_id", s("local")),
            ("imported_from", s(&imported.to_string())),
        ],
    );
    let mut state_row = plan.state();
    if is_atif {
        state_row
            .entry("llm_root_model".into())
            .or_insert_with(|| s(""));
    }
    set(
        &mut state_row,
        &[
            ("id", s(&state)),
            ("session_soul_id", s(&sid)),
            ("workspace_id", s(&workspace)),
            ("version", S::Integer(0)),
        ],
    );
    let mut rows = vec![
        row("session_soul", soul)?,
        row(
            "workspace",
            Fields::from([
                ("id".into(), s(&workspace)),
                ("root".into(), s(&root)),
                ("repo_id".into(), s(&sha256_hex(root.as_bytes()))),
                ("created_at".into(), now),
            ]),
        )?,
        row("session_state", state_row)?,
    ];
    let mut remaining = limit;
    plan.turns(&state, uuid, |table, fields| {
        let values = row(table, fields)?;
        remaining = remaining
            .checked_sub(values.to_string().len() + 1)
            .ok_or_else(too_large)?;
        rows.push(values);
        Ok::<(), ApiError>(())
    })?;
    let call =
        json!({"op":"restore-snapshot","key":key,"rows":rows,"sid":sid,"group":options.group_id});
    if call.to_string().len() > super::LIMIT {
        return Err(too_large());
    }
    let result = store.rpc(call).await?;
    let id = result["sid"].as_str().ok_or(StoreError::Failed)?;
    let created = result["created"].as_bool().ok_or(StoreError::Failed)?;
    let facts = store.facts(id, true).await?.ok_or(StoreError::Failed)?;
    Ok((facts, created))
}
