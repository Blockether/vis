//! Voice admission receipts and gateway-wide dictation counts.

use super::{BTreeMap, NativeStore, StoreFuture, db, json};
use vis_contract::voice::VoiceReceipt;

const EXTENSION: &str = "com.blockether.vis.internal.gateway.voice";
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

impl NativeStore {
    pub(crate) fn put_voice_admission(
        &self,
        sid: String,
        receipt: VoiceReceipt,
    ) -> StoreFuture<'_, ()> {
        self.call(move |worker| {
            let voice = receipt.voice_session_id.as_str();
            worker.db.extension_aggregate_put(&db::NewAggregate {
                extension_id: EXTENSION.into(),
                aggregate_key: json!([voice, receipt.utterance_id]),
                kind: json!("admission"),
                index_data: Some(json!({"voice_session_id": voice})),
                content: Some(json!(receipt)),
                scope: scope(sid),
            })?;
            Ok(())
        })
    }

    pub(crate) fn voice_admissions(
        &self,
        sid: String,
        voice: String,
    ) -> StoreFuture<'_, Vec<VoiceReceipt>> {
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
                .filter_map(|row| serde_json::from_value::<VoiceReceipt>(row.content?).ok())
                .filter(|row| row.voice_session_id.as_str() == voice)
                .collect();
            rows.sort_unstable_by_key(|row| row.utterance_id);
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
        let receipt = |id: u64| {
            let key = format!("voice/{voice}/{id}");
            VoiceReceipt::new(voice.as_str().into(), id, key, "Continue.".into(), 9)
        };
        let accepted = VoiceReceipt {
            turn_id: Some("active".into()),
            status: Some("running".into()),
            ..receipt(2)
        };
        let rejected = VoiceReceipt {
            error: Some("admission-failed".into()),
            ..receipt(1)
        };
        // The same receipt twice is one row.
        for _ in 0..2 {
            store
                .put_voice_admission(sid.clone(), accepted.clone())
                .await
                .unwrap();
        }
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
