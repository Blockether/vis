//! Voice admission receipts and gateway-wide dictation counts.

use super::{BTreeMap, NativeStore, StoreFuture, Value, db, json};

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

const LANGUAGES: &str = "dictation_languages";

fn language_counts(store: &dyn db::Store) -> db::Result<BTreeMap<String, u64>> {
    let row = store.extension_aggregate_get(&db::AggregateFilter {
        extension_id: Some(EXTENSION.into()),
        aggregate_key: Some(json!(LANGUAGES)),
        kind: Some(json!("counts")),
        exact_scope: true,
        ..Default::default()
    })?;
    match row.and_then(|r| r.content) {
        Some(value) => serde_json::from_value(value)
            .map_err(|_| db::Error::Invalid("Invalid dictation language counts")),
        None => Ok(BTreeMap::new()),
    }
}

// A tie leaves the choice to the session title or automatic detection.
pub(super) fn preferred_language(store: &dyn db::Store) -> db::Result<Option<String>> {
    let counts = language_counts(store)?;
    let Some(max) = counts.values().max() else {
        return Ok(None);
    };
    let mut leaders = counts.iter().filter(|(_, n)| *n == max);
    let first = leaders.next();
    Ok(first
        .filter(|_| leaders.next().is_none())
        .map(|(code, _)| code.clone()))
}

// The single store worker serializes the whole read-modify-write.
pub(super) fn count_language(store: &dyn db::Store, language: String) -> db::Result<()> {
    let mut counts = language_counts(store)?;
    let count = counts.entry(language).or_default();
    *count = count.saturating_add(1);
    store.extension_aggregate_put(&db::NewAggregate {
        extension_id: EXTENSION.into(),
        aggregate_key: json!(LANGUAGES),
        kind: json!("counts"),
        content: Some(json!(counts)),
        index_data: None,
        scope: Default::default(),
    })?;
    Ok(())
}

fn scope(sid: String) -> db::AggregateScope {
    db::AggregateScope {
        session_soul_id: Some(sid),
        ..Default::default()
    }
}

fn receipt(content: Value) -> Option<Value> {
    let Value::Object(entries) = content else {
        return None;
    };
    let data: serde_json::Map<String, Value> = entries
        .into_iter()
        .filter(|(key, value)| {
            FIELDS.contains(&key.as_str()) && (value.is_string() || value.is_i64())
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
                    let value = data.get(key).filter(|v| v.is_string() || v.is_i64())?;
                    Some((key.to_owned(), value.clone()))
                })
                .collect();
            worker.db.extension_aggregate_put(&db::NewAggregate {
                extension_id: EXTENSION.into(),
                aggregate_key: json!([voice, id]),
                kind: json!("admission"),
                index_data: Some(json!({"voice_session_id": voice})),
                content: Some(Value::Object(entries)),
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
                    kind: Some(json!("admission")),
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
                    w.db.session_create(&db::NewSession {
                        root: root.into(),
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
