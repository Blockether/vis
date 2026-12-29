use crate::columns::{Cells, Columns, Select, columns, select};
use crate::sql;
use crate::types::*;
use crate::{Error, Result, SqliteStore, one, rows};
use rusqlite::{Connection, params, params_from_iter, types::Value as Sql};
use std::collections::BTreeMap;
use vis_contract::council::{
    CouncilEntry, CouncilOrigin, CouncilReply, CouncilReplyState, CouncilSource, CouncilThread,
};

const ENTRY: Columns<CouncilEntry> = columns!(CouncilEntry {
    entry_id: "e.id",
    thread_id: "coalesce(e.thread_id,e.id)",
    space_id: "e.space_id",
    author_session_id: "e.author_sid" => Cells::id,
    content: "e.content",
    created_at: "e.created_at",
    source: "e.source" => source,
    source_ref: "e.source_ref" => origin,
    title: "e.title",
    reply_to: "e.reply_to",
    reply_required: "e.reply_required" => reply_required,
} with { ping: Vec::new(), replies: None, tasks: None });
const ENTRY_BY_ID: Select<CouncilEntry> = select!(ENTRY, "FROM council_entry e WHERE e.id=?1");
const ENTRY_PAGE: Select<CouncilEntry> = select!(
    ENTRY,
    "FROM council_entry e WHERE e.space_id=?1 AND e.id>?2 AND (?4 IS NULL OR e.thread_id=?4 OR e.id=?4)
     ORDER BY e.id LIMIT ?3"
);

const REPLAY: Columns<CouncilReplay> = columns!(CouncilReplay {
    fingerprint: "e.fingerprint",
    entry: ENTRY.list => ENTRY.read,
} with { inserted: false });
const REPLAY_BY_KEY: Select<CouncilReplay> = select!(
    REPLAY,
    "FROM council_entry e WHERE e.author_sid=?1 AND e.idempotency_key=?2"
);

const PING: Columns<(u64, CouncilReply)> = columns!(("entry_id", REPLY.list => REPLY.read));
const REPLY: Columns<CouncilReply> = columns!(CouncilReply {
    session_id: "recipient_sid" => Cells::id,
    state: "state" => state,
    reply_entry_id: "reply_entry_id",
    delivered_turn_id: "delivered_turn_id" => Cells::id_or_none,
    delivered_at: "delivered_at",
});

const THREAD: Columns<CouncilThread> = columns!(CouncilThread {
    thread_id: "id",
    title: "title",
    author_session_id: "author_sid" => Cells::id,
    created_at: "created_at",
});
const THREADS: Select<CouncilThread> = select!(
    THREAD,
    "FROM council_entry WHERE space_id=?1 AND id>?2 AND thread_id IS NULL ORDER BY id LIMIT ?3"
);

const PENDING: Columns<CouncilPending> = columns!(CouncilPending {
    entry_id: "e.id",
    thread_id: "coalesce(e.thread_id,e.id)",
    space_id: "e.space_id",
    author_session_id: "e.author_sid",
    created_at: "e.created_at",
    source: "e.source" => source,
    source_ref: "e.source_ref" => origin,
    reply_required: "e.reply_required",
    reply_to: "e.reply_to",
    content: "substr(e.content,1,1025)",
    content_bytes: "length(CAST(e.content AS BLOB))",
});
/// A ping waits for any turn of its recipient. State, not a cursor, stops a second delivery.
const PENDING_OF_SESSION: Select<CouncilPending> = select!(
    PENDING,
    "FROM council_ping p JOIN council_entry e ON e.id=p.entry_id
     WHERE p.recipient_sid=?1 AND p.space_id=?2 AND p.state='pending' ORDER BY p.entry_id LIMIT ?3"
);

const OBLIGATION: Columns<CouncilObligation> = columns!(CouncilObligation {
    entry_id: "e.id",
    thread_id: "coalesce(e.thread_id,e.id)",
    space_id: "e.space_id",
    created_at: "e.created_at",
    reply_required: "e.reply_required",
    state: "p.state" => ping_state,
    reply_entry_id: "p.reply_entry_id",
    has_reply: "EXISTS(SELECT 1 FROM council_ping r WHERE r.entry_id=e.id AND r.reply_entry_id IS NOT NULL)",
});

const OPEN_REQUEST: Columns<OpenRequest> = columns!(OpenRequest {
    entry_id: "e.id",
    thread_id: "coalesce(e.thread_id,e.id)",
    author_session_id: "e.author_sid",
});
const REQUESTS_OF_TURN: Select<OpenRequest> = select!(
    OPEN_REQUEST,
    "FROM council_ping p JOIN council_entry e ON e.id=p.entry_id
     WHERE p.recipient_sid=?1 AND p.delivered_turn_id=?2 AND p.space_id=?3
     AND p.state='delivered' AND p.reply_entry_id IS NULL AND e.reply_required=1
     ORDER BY p.entry_id LIMIT 256"
);

fn source(cells: &mut Cells<'_>) -> rusqlite::Result<CouncilSource> {
    Ok(cells.word(CouncilSource::from_wire)?.unwrap_or_default())
}

/// An old entry can name its source in another shape. Such an entry has no source.
fn origin(cells: &mut Cells<'_>) -> rusqlite::Result<Option<CouncilOrigin>> {
    cells.json_or(|origin| serde_json::from_value(origin).ok())
}

fn reply_required(cells: &mut Cells<'_>) -> rusqlite::Result<Option<bool>> {
    Ok(cells.get::<bool>()?.then_some(true))
}

fn ping_state(cells: &mut Cells<'_>) -> rusqlite::Result<Option<CouncilReplyState>> {
    cells.word(CouncilReplyState::from_wire)
}

fn state(cells: &mut Cells<'_>) -> rusqlite::Result<CouncilReplyState> {
    Ok(ping_state(cells)?.unwrap_or(CouncilReplyState::Pending))
}

fn marks(n: usize) -> String {
    std::iter::repeat_n("?", n).collect::<Vec<_>>().join(",")
}
fn hydrate(db: &Connection, mut entries: Vec<CouncilEntry>) -> Result<Vec<CouncilEntry>> {
    for batch in entries.chunks_mut(500) {
        let sql = format!(
            "SELECT {} FROM council_ping WHERE entry_id IN ({}) ORDER BY entry_id,recipient_sid",
            PING.list,
            marks(batch.len())
        );
        let ids = params_from_iter(batch.iter().map(|e| e.entry_id));
        let pings = rows(db, &sql, ids, |r| PING.row(r))?;
        let mut by_entry = BTreeMap::<u64, Vec<_>>::new();
        for (id, p) in pings {
            by_entry.entry(id).or_default().push(p);
        }
        for e in batch {
            let pings = by_entry.remove(&e.entry_id).unwrap_or_default();
            e.ping = pings.iter().map(|p| p.session_id.to_string()).collect();
            e.replies = e.reply_required.map(|_| pings);
        }
    }
    Ok(entries)
}
fn get(db: &Connection, id: u64) -> Result<Option<CouncilEntry>> {
    Ok(hydrate(db, ENTRY_BY_ID.all(db, [id])?)?.pop())
}
fn replay(db: &Connection, sid: &str, key: &str) -> Result<Option<CouncilReplay>> {
    let Some(CouncilReplay {
        fingerprint,
        entry,
        inserted,
    }) = REPLAY_BY_KEY.one(db, [sid, key])?
    else {
        return Ok(None);
    };
    Ok(hydrate(db, vec![entry])?.pop().map(|entry| CouncilReplay {
        fingerprint,
        entry,
        inserted,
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
                let sql=format!("SELECT {} FROM council_entry e LEFT JOIN council_ping p ON p.entry_id=e.id AND p.recipient_sid=? WHERE e.id IN ({})",OBLIGATION.list,marks(ids.len()));
                for r in rows(db,&sql,id_args(sid,ids),|r| OBLIGATION.row(r))?{out.insert(r.entry_id,r);}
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
    if crate::execute_cached(db, sql::COUNCIL_INTERRUPT, params![id, sid])? == 0 {
        return Ok(false);
    }
    let key = format!("interrupted:{id}");
    if author == sid || replay(db, sid, &key)?.is_some() {
        return Ok(true);
    }
    let notice: i64 = crate::value(
        db,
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
    crate::execute_cached(db, sql::COUNCIL_PING_ADD, params![notice, group, author])?;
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
        id: u64,
        group: &str,
        recipient: &str,
    ) -> vis_store::Result<Option<NewCouncilEntry>> {
        const DIRECT: Columns<(String, String, CouncilReplay)> =
            columns!(("e.activation_id", "e.idempotency_key", REPLAY.list => REPLAY.read));
        const DIRECT_ROOT: Select<(String, String, CouncilReplay)> = select!(
            DIRECT,
            "FROM council_entry e JOIN council_ping p ON p.entry_id=e.id AND p.space_id=e.space_id
             WHERE e.id=?1 AND e.space_id=?2 AND p.recipient_sid=?3
             AND e.source='host' AND e.source_ref IS NULL
             AND e.thread_id IS NULL AND e.reply_to IS NULL
             AND NOT EXISTS (SELECT 1 FROM council_ping q WHERE q.entry_id=e.id AND q.recipient_sid<>?3)"
        );
        self.read(|db| {
            let root = DIRECT_ROOT.one(db, params![id, group, recipient])?;
            Ok(root.map(|(activation_id, key, root)| {
                let CouncilReplay {
                    fingerprint, entry, ..
                } = root;
                let author = entry.author_session_id.to_string();
                NewCouncilEntry {
                    activation_id,
                    source: entry.source,
                    title: entry.title,
                    content: entry.content,
                    reply_required: entry.reply_required == Some(true),
                    created_at: entry.created_at,
                    fingerprint,
                    ..NewCouncilEntry::new(group.to_owned(), author, key)
                }
            }))
        })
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
            .map(vis_codec::json::to_string)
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
                    params![e.author_session_id, e.space_id, thread],
                    |r| {
                        Ok((
                            r.get::<_, u64>(0)?,
                            r.get::<_, String>(1)?,
                            r.get::<_, Option<u64>>(2)?,
                            r.get::<_, Option<u64>>(3)?,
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
                    |r| r.get::<_, Option<u64>>(0),
                )? {
                    None => return Err(Error::Invalid("Reply author is not a request recipient.")),
                    Some(Some(_)) => reply = None,
                    Some(None) => (),
                }
            }
            let id = crate::value(
                db,
                sql::COUNCIL_ADD,
                params![
                    e.space_id,
                    e.author_session_id,
                    e.activation_id,
                    e.source.wire(),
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
                crate::execute_cached(db, sql::COUNCIL_PING_ADD, params![id, e.space_id, ping])?;
            }
            if let Some(reply) = reply {
                crate::execute_cached(
                    db,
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
    fn council_get(&self, id: u64) -> vis_store::Result<Option<CouncilEntry>> {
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

    fn council_unavailable(&self, id: u64, sid: &str) -> vis_store::Result<usize> {
        self.write(|db| crate::execute_cached(db, sql::COUNCIL_UNAVAILABLE, params![id, sid]))
    }

    fn council_page(
        &self,
        gid: &str,
        thread: Option<u64>,
        after: u64,
        limit: u64,
    ) -> vis_store::Result<Vec<CouncilEntry>> {
        self.read(|db| {
            let args = params![gid, after, limit, thread];
            hydrate(db, ENTRY_PAGE.all(db, args)?)
        })
    }

    fn council_threads(
        &self,
        gid: &str,
        after: u64,
        limit: u64,
    ) -> vis_store::Result<Vec<CouncilThread>> {
        self.read(|db| THREADS.all(db, params![gid, after, limit]))
    }

    fn council_pending(
        &self,
        sid: &str,
        gid: &str,
        limit: i64,
    ) -> vis_store::Result<Vec<CouncilPending>> {
        self.read(|db| PENDING_OF_SESSION.all(db, params![sid, gid, limit]))
    }

    /// Read only the obligations already delivered to this active session.
    fn council_guest_replies(
        &self,
        sid: &str,
        turn: &str,
        group: &str,
    ) -> vis_store::Result<Vec<OpenRequest>> {
        self.read(|db| REQUESTS_OF_TURN.all(db, [sid, turn, group]))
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
                let done = crate::execute_cached(
                    db,
                    sql::COUNCIL_DELIVER_ONE,
                    params![sid, id, turn, at],
                )?;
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

    fn council_source(&self, origin: CouncilOrigin) -> vis_store::Result<CouncilOrigin> {
        self.read(|db| {
            let sid = origin.session_id.as_str();
            let state = crate::sessions::latest_state(db, sid)?.map(SessionStateId::into_string);
            let position = origin.scope.as_ref().map(|scope| scope.turn);
            let turn = one(
                db,
                sql::COUNCIL_SOURCE_TURN,
                params![sid, origin.session_turn_soul_id, state, position],
                |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
            )?;
            let (session_turn_soul_id, session_state_id, session_turn_state_id) =
                turn.unwrap_or((None, state, None));
            Ok(CouncilOrigin {
                session_state_id,
                session_turn_soul_id,
                session_turn_state_id,
                ..origin.clone()
            })
        })
    }
}
