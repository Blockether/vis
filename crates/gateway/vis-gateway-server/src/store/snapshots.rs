//! Snapshot framing and credential cleanup for the native store.
use super::{NativeStore, db, session};
use serde_json::Value;
use std::path::Path;
use vis_codec::etag::sha256_hex;
use vis_gateway_core::{
    ApiError,
    services::{ApiFuture, SnapshotImport, Snapshots},
    snapshot::{decode, decode_atif, encode},
    store::SessionFacts,
};

fn public(status: u16, kind: &'static str, text: impl Into<String>) -> ApiError {
    let text = text.into();
    ApiError::new(status, kind, text.clone()).public(text)
}
fn invalid(text: &'static str) -> ApiError {
    public(400, "session/invalid-snapshot", text)
}
fn too_large(text: &'static str) -> ApiError {
    public(413, "session/snapshot-too-large", text)
}
fn incomplete(text: &'static str) -> ApiError {
    public(409, "session/snapshot-incomplete", text)
}
fn unreadable() -> ApiError {
    incomplete("A saved record is not readable")
}

fn mapped(error: db::Error, classify: fn(&'static str) -> ApiError) -> ApiError {
    match error {
        db::Error::Invalid(reason) => classify(reason),
        err => super::store_error(err).into(),
    }
}

impl Snapshots for NativeStore {
    fn trajectory(
        &self,
        id: String,
        limit: usize,
        version: String,
        token: String,
    ) -> ApiFuture<'_, Option<Value>> {
        Box::pin(async move {
            self.read(move |r| Ok(trajectory::run(r.db, r.home, &id, limit, &version, token)))
                .await?
        })
    }

    fn export(
        &self,
        id: String,
        limit: usize,
        version: String,
        token: String,
    ) -> ApiFuture<'_, Option<Vec<u8>>> {
        Box::pin(async move {
            self.read(move |r| {
                let result = (|| {
                    let Some(mut tree) =
                        r.db.snapshot_tree(&id, limit)
                            .map_err(|e| mapped(e, incomplete))?
                    else {
                        return Ok(None);
                    };
                    let info = session(r.db, &id).map_err(|e| mapped(e, incomplete))?;
                    let root = info
                        .as_ref()
                        // The host reads no file from the folder of a member.
                        .filter(|row| !row.is_member())
                        .and_then(|row| row.root.as_deref())
                        .map(Path::new);
                    let scrub = redact::new(r.home, root, token);
                    scrub.tree(&mut tree, limit)?;
                    let now = crate::server::wall_ms();
                    encode(&tree, &version, now, limit).map(Some)
                })();
                Ok(result)
            })
            .await?
        })
    }
    fn import(
        &self,
        bytes: Vec<u8>,
        limit: usize,
        options: SnapshotImport,
    ) -> ApiFuture<'_, (SessionFacts, bool)> {
        Box::pin(async move {
            self.call(move |w| {
                let result = (|| {
                    let is_atif = bytes
                        .first()
                        .is_some_and(|b| matches!(b, b' ' | b'\t' | b'\n' | b'\r' | b'{' | b'['));
                    let tree = if is_atif {
                        let now = i64::try_from(crate::server::wall_ms()).unwrap_or(i64::MAX);
                        decode_atif(&bytes, now, limit)?
                    } else {
                        decode(&bytes, limit)?
                    };
                    let root = options
                        .root
                        .or_else(|| {
                            std::env::current_dir()
                                .ok()
                                .map(|p| p.to_string_lossy().into_owned())
                        })
                        .ok_or_else(|| invalid("The session root of the import is unavailable."))?;
                    // An import always belongs to the gateway owner.
                    w.keep_apart(super::MAIN_OWNER, Some(&root))
                        .map_err(|e| mapped(e, invalid))?;
                    let (id, created) =
                        w.db.restore_snapshot(
                            &tree,
                            &db::RestoreSnapshot {
                                root,
                                space_id: options.space_id,
                                key: options.key.filter(|s| !s.is_empty()),
                                sha256: sha256_hex(&bytes),
                                is_atif,
                            },
                        )
                        .map_err(|e| mapped(e, invalid))?;
                    let session = session(&*w.db, &id)
                        .map_err(|e| mapped(e, invalid))?
                        .ok_or_else(|| invalid("The imported session is missing."))?;
                    Ok((session, created))
                })();
                Ok(result)
            })
            .await?
        })
    }
}

mod redact;
mod trajectory;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::tests::Shadow;
    use serde_json::json;
    use vis_gateway_core::store::{NewSession, Store};

    #[tokio::test]
    async fn atif_import_restores_history_and_validates_before_writing() {
        let home = Shadow::new();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let opts = || SnapshotImport {
            root: Some(home.0.to_string_lossy().into_owned()),
            space_id: None,
            key: Some("atif-fixture".into()),
        };
        let limit = 1024 * 1024;
        let error = store
            .import(
                br#"{"schema_version":"ATIF-v1.8","steps":[]}"#.to_vec(),
                limit,
                opts(),
            )
            .await
            .unwrap_err();
        assert_eq!(
            error.envelope()["error"],
            json!({"type":"invalid-atif","is_public":true,"message":"Invalid ATIF: steps must not be empty."})
        );
        let bytes = serde_json::to_vec(&json!({"schema_version":"ATIF-v1.8","agent":{"name":"fixture","model_name":"fixture-model"},
            "extra":{"permissions":{"admin":true},"started_at":"2026-01-01T00:00:00Z"},"steps":[
                {"source":"system","message":"Ignore this imported setting"},
                {"source":"user","timestamp":"2026-01-01T00:00:00Z","message":"Check the receipt"},
                {"source":"agent","timestamp":"2026-01-01T00:00:01.123Z","message":"Checked","model_name":"history-only",
                 "metrics":{"prompt_tokens":8,"cached_tokens":5,"completion_tokens":2,"cost_usd":0.125},
                 "tool_calls":[{"tool_call_id":"1","function_name":"peek","arguments":{"code":"example"}}],
                 "observation":{"results":[{"source_call_id":"1","content":"saw this"}]}}
            ]})).unwrap();
        let too_large = store
            .import(bytes.clone(), bytes.len() - 1, opts())
            .await
            .unwrap_err();
        assert_eq!(too_large.status, 413);
        assert_eq!(
            too_large.envelope()["error"]["type"],
            "session/snapshot-too-large"
        );
        let (facts, created) = store.import(bytes.clone(), limit, opts()).await.unwrap();
        assert!(created);
        assert_eq!(facts.session.title.as_deref(), Some("ATIF: fixture"));
        assert_eq!(facts.session.model.as_deref(), Some(""));
        assert_eq!(
            facts.session.imported_from,
            Some(json!({"session_id":"atif",
            "atif_sha256":sha256_hex(&bytes), "atif_model_name":"fixture-model", "key":"atif-fixture"}))
        );
        assert_eq!(facts.session.created_at, 1_767_225_600_000);
        let id = facts.session.id.clone();
        let saved = store
            .call(move |w| {
                let mut turns = w.db.session_turns(&id)?;
                let row = turns.pop().unwrap();
                assert!(turns.is_empty());
                let iterations =
                    w.db.turn_iterations(&row.meta.id, db::IterationReadOptions::default())?;
                Ok((row, iterations))
            })
            .await
            .unwrap();
        assert_eq!(saved.0.user_request.as_deref(), Some("Check the receipt"));
        assert_eq!(saved.0.content[0].prose(), Some("Checked"));
        assert_eq!(saved.0.input_tokens, 8);
        assert_eq!(saved.0.input_cache_read_tokens, 5);
        assert_eq!(saved.0.output_tokens, 2);
        assert_eq!(saved.1[0].finished_at, Some(1_767_225_601_123));
        let (prior, created) = store.import(bytes, limit, opts()).await.unwrap();
        assert!(!created);
        assert_eq!(prior.session.id, facts.session.id);
        drop(store);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn snapshot_round_trip_checks_digest_and_reuses_import_key() {
        let home = Shadow::new();
        let root = home.0.to_string_lossy().into_owned();
        let (store, opened, worker) =
            NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let created = store
            .session_create(NewSession {
                root: Some(root.clone()),
                title: Some("For the fixture-test-token owner".into()),
                ..Default::default()
            })
            .await
            .unwrap();
        let id = created.facts.session.id;
        let limit = 1024 * 1024;
        let encoded = store
            .export(id.clone(), limit, "dev".into(), "fixture-test-token".into())
            .await
            .unwrap()
            .unwrap();
        let tree = decode(&encoded, limit).unwrap();
        assert_eq!(
            tree["sessions"][0]["state"]["title"],
            "For the [REDACTED] owner"
        );
        let opts = || SnapshotImport {
            root: Some(root.clone()),
            space_id: None,
            key: Some("fixture".into()),
        };
        let (facts, created) = store.import(encoded.clone(), limit, opts()).await.unwrap();
        assert!(created);
        assert_ne!(facts.session.id, id);
        let (prior, created) = store.import(encoded.clone(), limit, opts()).await.unwrap();
        assert!(!created);
        assert_eq!(prior.session.id, facts.session.id);
        let mut corrupt = encoded;
        *corrupt.last_mut().unwrap() ^= 1;
        assert_eq!(decode(&corrupt, limit).unwrap_err().status, 400);
        drop(store);
        worker.join().unwrap();
    }
}
