//! Admission receipts use one aggregate scope.

use super::{NativeStore, StoreFuture, Value, db, json};
use vis_codec::storage::StoredValue as S;

const EXTENSION: &str = "com.blockether.vis.internal.gateway.voice";
const FIELDS: &[&str] = &[
    "voice_session_id",
    "utterance_id",
    "idempotency_key",
    "text",
    "revision",
    "turn_id",
    "status",
    "error",
];

fn scope(sid: String) -> db::AggregateScope {
    db::AggregateScope {
        session_soul_id: Some(sid),
        ..Default::default()
    }
}

fn receipt(content: S) -> Option<Value> {
    let S::Map(entries) = content else {
        return None;
    };
    let data: serde_json::Map<String, Value> = entries
        .into_iter()
        .filter_map(|(key, value)| {
            let S::String(key) = key else { return None };
            if !FIELDS.contains(&key.as_str()) {
                return None;
            }
            let value = match value {
                S::String(s) => s.into(),
                S::Integer(n) => n.into(),
                _ => return None,
            };
            Some((key, value))
        })
        .collect();
    Some(Value::Object(data))
}

impl NativeStore {
    pub(crate) fn put_voice_admission(&self, sid: String, data: Value) -> StoreFuture<'_, ()> {
        self.call(move |worker| {
            let voice = data["voice_session_id"]
                .as_str()
                .ok_or(db::Error::Invalid("Missing voice session ID"))?;
            let id = data["utterance_id"]
                .as_i64()
                .ok_or(db::Error::Invalid("Missing utterance ID"))?;
            let entries = FIELDS
                .iter()
                .filter_map(|&key| {
                    let value = match data.get(key)? {
                        Value::String(text) => S::String(text.clone()),
                        Value::Number(number) => S::Integer(number.as_i64()?),
                        _ => return None,
                    };
                    Some((S::String(key.into()), value))
                })
                .collect();
            worker.db.extension_aggregate_put(&db::NewAggregate {
                extension_id: EXTENSION.into(),
                aggregate_key: S::Vector(vec![S::String(voice.into()), S::Integer(id)]),
                kind: S::String("admission".into()),
                index_data: Some(json!({"voice_session_id": voice})),
                content: Some(S::Map(entries)),
                scope: scope(sid),
            })?;
            Ok(())
        })
    }

    pub(crate) fn voice_admissions(
        &self,
        sid: String,
        voice: String,
    ) -> StoreFuture<'_, Vec<Value>> {
        self.call(move |worker| {
            let mut rows: Vec<_> = worker
                .db
                .extension_aggregate_list(&db::AggregateFilter {
                    extension_id: Some(EXTENSION.into()),
                    kind: Some(S::String("admission".into())),
                    scope: scope(sid),
                    index_data: [("voice_session_id".into(), voice.clone())].into(),
                    limit: Some(1024),
                    ..Default::default()
                })?
                .into_iter()
                .filter_map(|row| row.content.and_then(receipt))
                .filter(|row| row["voice_session_id"] == voice && row["utterance_id"].is_u64())
                .collect();
            rows.sort_unstable_by_key(|row| row["utterance_id"].as_u64());
            Ok(rows)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn admissions_survive_restart_and_stay_in_their_scope() {
        let home = super::super::tests::Shadow::new();
        let database = home.0.join("state.db").to_string_lossy().into_owned();
        let (store, opened, worker) = NativeStore::start(database.clone(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let (sid, other) = store
            .call(|w| {
                let session = |root: &str| {
                    let workspace = w.db.workspace_insert(&db::NewWorkspace {
                        root: root.into(),
                        repo_id: root.into(),
                        ..Default::default()
                    })?;
                    w.db.session_create(&db::NewSession {
                        workspace_id: workspace.id,
                        ..Default::default()
                    })
                };
                Ok((session("/work")?, session("/other")?))
            })
            .await
            .unwrap();
        let voice = "88888888-0000-4000-8000-000000000001".to_owned();
        let accepted = json!({"voice_session_id": voice, "utterance_id": 2, "idempotency_key":
            format!("voice/{voice}/2"), "turn_id": "active", "text": "Continue.", "revision": 9,
            "status": "accepted"});
        let rejected = json!({"voice_session_id": voice, "utterance_id": 1,
            "status": "rejected", "error": "turn_not_steerable"});
        let mut extra = accepted.clone();
        extra["private"] = json!("ignored");
        store
            .put_voice_admission(sid.clone(), extra.clone())
            .await
            .unwrap();
        store.put_voice_admission(sid.clone(), extra).await.unwrap();
        store
            .put_voice_admission(sid.clone(), rejected.clone())
            .await
            .unwrap();
        drop(store);
        worker.join().unwrap();
        let (store, opened, worker) = NativeStore::start(database, home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        assert_eq!(
            store
                .voice_admissions(sid.clone(), voice.clone())
                .await
                .unwrap(),
            vec![rejected, accepted]
        );
        assert!(
            store
                .voice_admissions(other, voice)
                .await
                .unwrap()
                .is_empty()
        );
        assert!(
            store
                .voice_admissions(sid, "not-a-lease".into())
                .await
                .unwrap()
                .is_empty()
        );
        drop(store);
        worker.join().unwrap();
    }
}
