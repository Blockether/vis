use crate::sql;
use crate::types::*;
use crate::{Error, Result, SqliteStore, blob_text, json_col, one, rows};
use rusqlite::{Connection, Row, params, params_from_iter, types::Value as Sql};
use serde_json::Value;
use std::collections::BTreeMap;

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
        source_ref: json_col(r, "source_ref")?,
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
                        delivered_turn_id: r.get(4)?,
                        delivered_at: r.get(5)?,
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

impl SqliteStore {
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

/// End one open request of an interrupted turn and tell its author once.
/// False when the request was already answered or ended.
fn interrupt_one(
    db: &Connection,
    sid: &str,
    turn: &str,
    at: i64,
    (id, author, group, thread): (i64, String, Option<String>, i64),
) -> Result<bool> {
    if db.execute(sql::COUNCIL_INTERRUPT, params![id, sid])? == 0 {
        return Ok(false);
    }
    let key = format!("interrupted:{id}");
    if author == sid || replay(db, sid, &key)?.is_some() {
        return Ok(true);
    }
    let notice: i64 = db.query_row(
        sql::COUNCIL_ADD,
        params![
            group,
            sid,
            turn,
            "host",
            Option::<String>::None,
            thread,
            false,
            id,
            Option::<String>::None,
            format!(
                "Request #{id} is interrupted: the recipient's turn ended without an answer. Ask again or continue without it."
            ),
            at,
            key,
            format!("interrupted:{id}"),
        ],
        |r| r.get(0),
    )?;
    db.execute(sql::COUNCIL_PING_ADD, params![notice, group, author])?;
    Ok(true)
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

impl SqliteStore {
    /// Only a host root addressed to exactly this session in this group.
    /// Keep the idempotency key and fingerprint off the wire.
    pub fn council_direct_root(
        &self,
        id: i64,
        group: &str,
        recipient: &str,
    ) -> vis_store::Result<Option<NewCouncilEntry>> {
        self.read(|db| one(db, "SELECT e.* FROM council_entry e
            JOIN council_ping p ON p.entry_id=e.id AND p.group_id=e.group_id
            WHERE e.id=?1 AND e.group_id=?2 AND p.recipient_sid=?3
            AND e.source='host' AND e.source_ref IS NULL
            AND e.thread_id IS NULL AND e.reply_to IS NULL
            AND NOT EXISTS (SELECT 1 FROM council_ping q WHERE q.entry_id=e.id AND q.recipient_sid<>?3)",
            params![id,group,recipient], |r| {
                let root = entry(r)?;
                Ok(NewCouncilEntry {
                    group_id: root.group_id,
                    author_session_id: root.author_session_id,
                    activation_id: r.get("activation_id")?,
                    source: root.source,
                    title: root.title,
                    content: root.content,
                    reply_required: root.reply_required,
                    created_at: root.created_at,
                    idempotency_key: r.get("idempotency_key")?,
                    fingerprint: r.get("fingerprint")?,
                    ..Default::default()
                })
            }))
    }

    /// Check authority on every write attempt. The guard must not block or reenter the store.
    pub fn council_insert_guarded(
        &self,
        e: &NewCouncilEntry,
        recipients: &[String],
        infer_reply: bool,
        authorized: impl Fn() -> bool,
    ) -> vis_store::Result<CouncilReplay> {
        let checked = |result| {
            if authorized() {
                Ok(result)
            } else {
                Err(Error::Invalid("Council write denied."))
            }
        };
        let content = e.content.clone();
        let source_ref = e
            .source_ref
            .as_ref()
            .map(crate::payload::pack)
            .transpose()?;
        self.write(|db| {
            if let Some(hit) = replay(db, &e.author_session_id, &e.idempotency_key)? {
                return checked(hit);
            }
            let mut reply = e.reply_to;
            let mut inferred = None;
            if let Some(thread) = e.thread_id.filter(|_| infer_reply) {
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
                            r.get::<_, bool>(5)?,
                        ))
                    },
                )?;
                // Only an open request takes an automatic reply; a plain message stays a thread.
                if let Some((id, sid, None, None, _, true)) =
                    request.filter(|r| matches!(r.4.as_str(), "pending" | "delivered"))
                {
                    reply = Some(id);
                    inferred = Some([sid]);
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
                db.execute(sql::COUNCIL_PING_ADD, params![id, e.group_id, ping])?;
            }
            if let Some(reply) = reply {
                db.execute(
                    sql::COUNCIL_REPLIED,
                    params![reply, e.author_session_id, id],
                )?;
            }
            let entry = get(db, id)?.ok_or(Error::Invalid("The new Council entry is missing."))?;
            checked(CouncilReplay {
                fingerprint: e.fingerprint.clone(),
                entry,
                inserted: true,
            })
        })
    }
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
        recipients: &[String],
        infer_reply: bool,
    ) -> vis_store::Result<CouncilReplay> {
        self.council_insert_guarded(e, recipients, infer_reply, || true)
    }

    fn council_unavailable(&self, id: i64, sid: &str) -> vis_store::Result<usize> {
        self.write(|db| Ok(db.execute(sql::COUNCIL_UNAVAILABLE, params![id, sid])?))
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
        gid: &str,
        limit: i64,
    ) -> vis_store::Result<Vec<CouncilPending>> {
        self.read(|db| {
            rows(db, sql::COUNCIL_PENDING, params![sid, gid, limit], |r| {
                Ok(CouncilPending {
                    entry_id: r.get(0)?,
                    thread_id: r.get(1)?,
                    group_id: r.get(2)?,
                    author_session_id: r.get(3)?,
                    created_at: r.get(4)?,
                    source: r.get(5)?,
                    source_ref: json_col(r, "source_ref")?,
                    reply_required: r.get(7)?,
                    reply_to: r.get(8)?,
                    content: r.get(9)?,
                    content_bytes: r.get(10)?,
                })
            })
        })
    }

    /// Read only the obligations already delivered to this active session.
    fn council_guest_replies(
        &self,
        sid: &str,
        turn: &str,
        group: &str,
    ) -> vis_store::Result<Vec<Value>> {
        self.read(|db| {
            rows(
                db,
                "SELECT e.id,coalesce(e.thread_id,e.id),e.author_sid FROM council_ping p
             JOIN council_entry e ON e.id=p.entry_id
             WHERE p.recipient_sid=?1 AND p.delivered_turn_id=?2 AND p.group_id=?3
             AND p.state='delivered' AND p.reply_entry_id IS NULL AND e.reply_required=1
             ORDER BY p.entry_id LIMIT 256",
                params![sid, turn, group],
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

    fn council_delivered(
        &self,
        sid: &str,
        turn: Option<&str>,
        ids: &[i64],
        at: i64,
    ) -> vis_store::Result<usize> {
        self.write(|db| {
            let mut n: usize = 0;
            for id in unique_ids(ids) {
                let done = db.execute(sql::COUNCIL_DELIVER_ONE, params![sid, id, turn, at])?;
                n = n.saturating_add(done);
            }
            Ok(n)
        })
    }

    /// End the open requests of a turn, and tell each author with a host entry that
    /// answers like a reply. The entry waits as a ping; it wakes nobody.
    fn council_interrupt(
        &self,
        sid: &str,
        turn: &str,
        entry: Option<i64>,
        at: i64,
    ) -> vis_store::Result<usize> {
        self.write(|db| {
            let open = rows(
                db,
                sql::COUNCIL_INTERRUPTED,
                params![sid, turn, entry],
                |r| {
                    Ok((
                        r.get::<_, i64>(0)?,
                        r.get::<_, String>(1)?,
                        r.get::<_, Option<String>>(2)?,
                        r.get::<_, i64>(3)?,
                    ))
                },
            )?;
            let mut n: usize = 0;
            for request in open {
                if interrupt_one(db, sid, turn, at, request)? {
                    n = n.saturating_add(1);
                }
            }
            Ok(n)
        })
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
