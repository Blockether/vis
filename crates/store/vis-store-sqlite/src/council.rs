use crate::sql;
use crate::types::*;
use crate::{Error, Result, SqliteStore, blob_json, blob_text, one, rows};
use rusqlite::{Connection, Row, params, params_from_iter, types::Value as Sql};
use serde_json::Value;
use std::collections::BTreeMap;
use vis_codec::storage::{StoredValue, pack};

fn entry(r: &Row<'_>) -> rusqlite::Result<CouncilEntry> {
    let id = r.get("id")?;
    Ok(CouncilEntry {
        entry_id: id,
        thread_id: r.get::<_, Option<i64>>("thread_id")?.unwrap_or(id),
        group_id: r.get("group_id")?,
        author_session_id: r.get("author_sid")?,
        content: blob_text(r, "content")?.unwrap_or_default(),
        created_at: r.get("created_at")?,
        source: r.get("source")?,
        source_ref: blob_json(r, "source_ref")?,
        ping: vec![],
        replies: None,
        title: r.get("title")?,
        reply_to: r.get("reply_to")?,
        reply_required: r.get("reply_required")?,
    })
}
fn marks(n: usize) -> String {
    std::iter::repeat_n("?", n).collect::<Vec<_>>().join(",")
}
fn hydrate(db: &Connection, mut entries: Vec<CouncilEntry>) -> Result<Vec<CouncilEntry>> {
    for batch in entries.chunks_mut(500) {
        let pings = rows(
            db,
            &format!(
                "{} WHERE entry_id IN ({}) ORDER BY entry_id,recipient_sid",
                sql::COUNCIL_PINGS,
                marks(batch.len())
            ),
            params_from_iter(batch.iter().map(|e| e.entry_id)),
            |r| {
                Ok((
                    r.get::<_, i64>(0)?,
                    CouncilReply {
                        session_id: r.get(1)?,
                        state: r.get(2)?,
                        reply_entry_id: r.get(3)?,
                    },
                ))
            },
        )?;
        let mut by_entry = BTreeMap::<i64, Vec<_>>::new();
        for (id, p) in pings {
            by_entry.entry(id).or_default().push(p);
        }
        for e in batch {
            let pings = by_entry.remove(&e.entry_id).unwrap_or_default();
            e.ping = pings.iter().map(|p| p.session_id.clone()).collect();
            e.replies = e.reply_required.then_some(pings);
        }
    }
    Ok(entries)
}
fn get(db: &Connection, id: i64) -> Result<Option<CouncilEntry>> {
    Ok(hydrate(db, rows(db, sql::COUNCIL_GET, [id], entry)?)?.pop())
}
fn replay(db: &Connection, sid: &str, key: &str) -> Result<Option<CouncilReplay>> {
    let Some((fingerprint, e)) = one(db, sql::COUNCIL_REPLAY, params![sid, key], |r| {
        Ok((r.get("fingerprint")?, entry(r)?))
    })?
    else {
        return Ok(None);
    };
    Ok(hydrate(db, vec![e])?.pop().map(|entry| CouncilReplay {
        fingerprint,
        entry,
        inserted: false,
    }))
}
fn wake(r: &Row<'_>) -> rusqlite::Result<CouncilWake> {
    Ok(CouncilWake {
        entry_id: r.get(0)?,
        session_id: r.get(1)?,
    })
}

impl SqliteStore {
    pub fn council_hold(&self, id: i64, sid: &str, held: bool) -> vis_store::Result<usize> {
        self.write(|db|Ok(db.execute("UPDATE council_ping SET activation_id=CASE WHEN ?3 THEN 'council-held' ELSE 'council-wake' END WHERE entry_id=?1 AND recipient_sid=?2 AND ((?3 AND activation_id IN ('council-dispatch','council-wake')) OR (NOT ?3 AND activation_id='council-held'))",params![id,sid,held])?))
    }
    pub fn council_held(&self) -> vis_store::Result<Vec<(String, CouncilEntry)>> {
        self.read(|db|rows(db,"SELECT entry_id,recipient_sid FROM council_ping WHERE activation_id='council-held' AND state='pending' ORDER BY entry_id",[],wake)?.into_iter().map(|w|Ok((w.session_id,get(db,w.entry_id)?.ok_or(Error::Invalid("The held Council entry is missing."))?))).collect())
    }
    pub fn council_wake_pending(&self, id: i64, sid: &str) -> vis_store::Result<bool> {
        self.read(|db|Ok(db.query_row("SELECT EXISTS(SELECT 1 FROM council_ping WHERE entry_id=?1 AND recipient_sid=?2 AND activation_id='council-dispatch' AND state='pending')",params![id,sid],|r|r.get(0))?))
    }

    pub fn council_obligation_states(
        &self,
        sid: &str,
        ids: &[i64],
    ) -> vis_store::Result<BTreeMap<i64, CouncilObligation>> {
        self.read(|db|{
            let mut out=BTreeMap::new();for ids in unique_ids(ids).chunks(500){
                let sql=format!("SELECT e.id,coalesce(e.thread_id,e.id),e.group_id,e.created_at,e.reply_required,p.state,p.reply_entry_id,EXISTS(SELECT 1 FROM council_ping r WHERE r.entry_id=e.id AND r.reply_entry_id IS NOT NULL) FROM council_entry e LEFT JOIN council_ping p ON p.entry_id=e.id AND p.recipient_sid=? WHERE e.id IN ({})",marks(ids.len()));
                for r in rows(db,&sql,id_args(sid,ids),|r|Ok(CouncilObligation{entry_id:r.get(0)?,thread_id:r.get(1)?,group_id:r.get(2)?,created_at:r.get(3)?,reply_required:r.get(4)?,state:r.get(5)?,reply_entry_id:r.get(6)?,has_reply:r.get(7)?}))?{out.insert(r.entry_id,r);}
            }Ok(out)
        })
    }
}

fn unique_ids(ids: &[i64]) -> Vec<i64> {
    let mut ids = ids.to_vec();
    ids.sort_unstable();
    ids.dedup();
    ids
}
fn id_args<'a>(sid: &str, ids: &'a [i64]) -> impl rusqlite::Params + 'a {
    params_from_iter(
        std::iter::once(Sql::Text(sid.to_string())).chain(ids.iter().copied().map(Sql::Integer)),
    )
}

impl CouncilStore for SqliteStore {
    fn council_get(&self, id: i64) -> vis_store::Result<Option<CouncilEntry>> {
        self.read(|db| get(db, id))
    }

    fn council_replay(&self, sid: &str, key: &str) -> vis_store::Result<Option<CouncilReplay>> {
        self.read(|db| replay(db, sid, key))
    }

    /// `infer` must not perform external effects; the writer can retry the operation.
    fn council_insert(
        &self,
        e: &NewCouncilEntry,
        recipients: &[CouncilRecipient],
        mut infer: Option<&mut dyn FnMut(&str) -> CouncilRecipient>,
    ) -> vis_store::Result<CouncilReplay> {
        let content = pack(&StoredValue::String(e.content.clone()))?;
        let source_ref = e.source_ref.as_ref().map(pack).transpose()?;
        self.write(|db| {
            if let Some(hit) = replay(db, &e.author_session_id, &e.idempotency_key)? {
                return Ok(hit);
            }
            let mut reply = e.reply_to;
            let mut inferred = None;
            if let (Some(thread), Some(f)) = (e.thread_id, infer.as_mut()) {
                let request = one(
                    db,
                    sql::COUNCIL_INFER,
                    params![e.author_session_id, e.group_id, thread],
                    |r| {
                        Ok((
                            r.get::<_, i64>(0)?,
                            r.get::<_, String>(1)?,
                            r.get::<_, Option<i64>>(2)?,
                            r.get::<_, Option<i64>>(3)?,
                            r.get::<_, String>(4)?,
                        ))
                    },
                )?;
                if let Some((id, sid, None, None, state)) =
                    request.filter(|r| matches!(r.4.as_str(), "pending" | "delivered"))
                {
                    let _ = state;
                    reply = Some(id);
                    inferred = Some([f(&sid)]);
                }
            }
            if let Some(id) = reply {
                match one(
                    db,
                    sql::COUNCIL_REPLY,
                    params![id, e.author_session_id],
                    |r| r.get::<_, Option<i64>>(0),
                )? {
                    None => return Err(Error::Invalid("Reply author is not a request recipient.")),
                    Some(Some(_)) => reply = None,
                    Some(None) => (),
                }
            }
            let id = db.query_row(
                sql::COUNCIL_ADD,
                params![
                    e.group_id,
                    e.author_session_id,
                    e.activation_id,
                    e.source,
                    source_ref,
                    e.thread_id,
                    e.reply_required,
                    reply,
                    e.title,
                    content,
                    e.created_at,
                    e.idempotency_key,
                    e.fingerprint
                ],
                |r| r.get(0),
            )?;
            for ping in inferred
                .as_ref()
                .map(|a| a.as_slice())
                .unwrap_or(recipients)
            {
                db.execute(
                    sql::COUNCIL_PING_ADD,
                    params![id, e.group_id, ping.session_id, ping.activation_id],
                )?;
            }
            if let Some(reply) = reply {
                db.execute(
                    sql::COUNCIL_REPLIED,
                    params![reply, e.author_session_id, id],
                )?;
            }
            let entry = get(db, id)?.ok_or(Error::Invalid("The new Council entry is missing."))?;
            Ok(CouncilReplay {
                fingerprint: e.fingerprint.clone(),
                entry,
                inserted: true,
            })
        })
    }

    fn council_bind_wake(&self, id: i64, sid: &str, activation: &str) -> vis_store::Result<usize> {
        self.write(|db|Ok(db.execute("UPDATE council_ping SET activation_id=?3 WHERE entry_id=?1 AND recipient_sid=?2 AND activation_id IN ('council-dispatch','council-wake','council-held')",params![id,sid,activation])?))
    }

    fn council_skip_wake(&self, id: i64, sid: &str, required: bool) -> vis_store::Result<usize> {
        self.write(|db| Ok(db.execute(sql::COUNCIL_SKIP_WAKE, params![id, sid, required])?))
    }

    fn council_page(
        &self,
        gid: &str,
        thread: Option<i64>,
        roots: bool,
        after: i64,
        limit: i64,
    ) -> vis_store::Result<CouncilPage> {
        self.read(|db| {
            if roots {
                return Ok(CouncilPage::Roots(rows(
                    db,
                    sql::COUNCIL_ROOTS,
                    params![gid, after, limit, thread],
                    |r| {
                        Ok(CouncilRoot {
                            thread_id: r.get(0)?,
                            title: r.get(1)?,
                            author_session_id: r.get(2)?,
                            created_at: r.get(3)?,
                        })
                    },
                )?));
            }
            let entries = rows(
                db,
                sql::COUNCIL_PAGE,
                params![gid, after, limit, thread],
                entry,
            )?;
            Ok(CouncilPage::Entries(hydrate(db, entries)?))
        })
    }

    fn council_pending(
        &self,
        sid: &str,
        activation: &str,
        gid: &str,
        after: i64,
        limit: i64,
    ) -> vis_store::Result<Vec<CouncilPending>> {
        self.read(|db|rows(db,"SELECT e.id,coalesce(e.thread_id,e.id),e.group_id,e.author_sid,e.created_at,e.source,e.source_ref,e.reply_required,e.reply_to,substr(vis_text(e.content),1,1025),length(CAST(vis_text(e.content) AS BLOB)) FROM council_ping p JOIN council_entry e ON e.id=p.entry_id WHERE p.recipient_sid=?1 AND p.group_id=?2 AND ((e.reply_to IS NULL AND p.activation_id=?3 AND p.entry_id>?4) OR (e.reply_to IS NOT NULL AND p.state='pending')) ORDER BY p.entry_id LIMIT ?5",params![sid,gid,activation,after,limit],|r|Ok(CouncilPending{entry_id:r.get(0)?,thread_id:r.get(1)?,group_id:r.get(2)?,author_session_id:r.get(3)?,created_at:r.get(4)?,source:r.get(5)?,source_ref:blob_json(r,"source_ref")?,reply_required:r.get(7)?,reply_to:r.get(8)?,content:r.get(9)?,content_bytes:r.get(10)?})))
    }

    /// Read only the obligations already delivered to this active session.
    fn council_guest_replies(
        &self,
        sid: &str,
        activation: &str,
        group: &str,
    ) -> vis_store::Result<Vec<Value>> {
        self.read(|db| {
            rows(
                db,
                "SELECT e.id,coalesce(e.thread_id,e.id),e.author_sid FROM council_ping p
             JOIN council_entry e ON e.id=p.entry_id
             WHERE p.recipient_sid=?1 AND p.activation_id=?2 AND p.group_id=?3
             AND p.state='delivered' AND p.reply_entry_id IS NULL AND e.reply_required=1
             ORDER BY p.entry_id LIMIT 256",
                params![sid, activation, group],
                |r| {
                    Ok(serde_json::json!({
                        "entry_id":r.get::<_,i64>(0)?, "thread_id":r.get::<_,i64>(1)?,
                        "author_session_id":r.get::<_,String>(2)?
                    }))
                },
            )
        })
    }

    fn council_unanswered(&self, sid: &str, ids: &[i64]) -> vis_store::Result<Vec<i64>> {
        self.read(|db|{
            let mut out=Vec::new();for ids in unique_ids(ids).chunks(500){out.extend(rows(db,&format!("SELECT entry_id FROM council_ping WHERE recipient_sid=? AND entry_id IN ({}) AND reply_entry_id IS NULL AND state IN ('pending','delivered')",marks(ids.len())),id_args(sid,ids),|r|r.get::<_,i64>(0))?);}Ok(out)
        })
    }

    fn council_delivered(&self, sid: &str, ids: &[i64]) -> vis_store::Result<usize> {
        if let [id] = ids {
            return self.write(|db| Ok(db.execute(sql::COUNCIL_DELIVER_ONE, params![sid, id])?));
        }
        self.write(|db|{let mut n=0;for ids in unique_ids(ids).chunks(500){n+=db.execute(&format!("UPDATE council_ping SET state='delivered' WHERE recipient_sid=? AND entry_id IN ({}) AND state='pending'",marks(ids.len())),id_args(sid,ids))?;}Ok(n)})
    }

    fn council_interrupt(&self, sid: &str, activation: &str) -> vis_store::Result<usize> {
        self.write(|db|Ok(db.execute("UPDATE council_ping SET state='interrupted' WHERE recipient_sid=?1 AND activation_id=?2 AND state IN ('pending','delivered') AND entry_id IN (SELECT id FROM council_entry WHERE reply_required=1)",params![sid,activation])?))
    }

    fn council_source(
        &self,
        sid: &str,
        source: &CouncilSourceInput,
    ) -> vis_store::Result<CouncilSource> {
        self.read(|db| {
            let state = crate::sessions::latest_state(db, sid)?;
            let pos = source
                .scope
                .as_ref()
                .and_then(|s| s.get("turn"))
                .and_then(Value::as_i64);
            let turn = one(
                db,
                sql::COUNCIL_SOURCE_TURN,
                params![sid, source.session_turn_soul_id, state, pos],
                |r| {
                    Ok((
                        r.get::<_, String>(0)?,
                        r.get::<_, String>(1)?,
                        r.get::<_, Option<String>>(2)?,
                    ))
                },
            )?;
            let (session_turn_soul_id, session_state_id, session_turn_state_id) = turn
                .map_or((None, state, None), |(id, state, attempt)| {
                    (Some(id), Some(state), attempt)
                });
            Ok(CouncilSource {
                operation_id: source.operation_id.clone(),
                tool_call_id: source.tool_call_id.clone(),
                scope: source.scope.clone(),
                session_id: sid.into(),
                session_state_id,
                session_turn_soul_id,
                session_turn_state_id,
            })
        })
    }
}
