//! Private sessions. Never resolve a legacy row by name.
pub mod browse;
pub mod settings;
use crate::{
    Error, SqliteStore,
    columns::{Cells, text},
    new_id, now_ms,
    sessions::get_session,
    sql::{CREATE_SOUL, CREATE_STATE},
};
use rusqlite::{Connection, Params, Row, params};
use vis_contract::{content::Block, space_sharing::SpaceTurnView, turns::TurnStatus as Status};
use vis_store::{AggregateKind, NewSession, PriorOutcome, SessionRecord, TurnStatus};

#[derive(Debug, PartialEq, Eq, serde::Serialize)]
pub struct HistoryMessage {
    pub turn_id: String,
    pub question: String,
    pub answer: Option<String>,
}

const VISIBLE_USER_TURNS: &str = "FROM session_turn_soul q
    JOIN session_message m ON m.turn_id=q.id AND m.position=1
    LEFT JOIN session_turn_state ts ON ts.id=(SELECT id FROM session_turn_state
        WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)
    WHERE q.session_state_id=(SELECT id FROM session_state
        WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1)
      AND q.request_kind='user' AND m.council_entry_id IS NULL
      AND m.content IS NOT NULL";

const VISIBLE_TURN_COLUMNS: &str = "q.id, substr(coalesce(m.display_content,m.content),1,4096),
    CASE WHEN ts.status='done' AND length(cast(ts.content_json AS blob))<=262144
         -- A last step without a model is a host command, not an answer.
         AND (SELECT i.llm_actual_provider FROM session_turn_iteration i
              WHERE i.session_turn_state_id=ts.id
              ORDER BY i.position DESC LIMIT 1) IS NOT NULL
         THEN ts.content_json END";
const HISTORY_LIMIT: usize = 20;

fn history_message(cells: &mut Cells<'_>) -> rusqlite::Result<HistoryMessage> {
    let turn_id: String = cells.get()?;
    let question = cells.get()?;
    let answer = cells
        .text()?
        .and_then(|content| final_answer(&turn_id, content));
    Ok(HistoryMessage {
        turn_id,
        question,
        answer,
    })
}

fn history_in(db: &Connection, id: &str) -> crate::Result<Vec<HistoryMessage>> {
    const HISTORY: &str = text!(
        "SELECT ",
        VISIBLE_TURN_COLUMNS,
        " ",
        VISIBLE_USER_TURNS,
        " ORDER BY q.position DESC LIMIT ?2"
    );
    let mut messages = crate::rows(db, HISTORY, params![id, HISTORY_LIMIT], |row| {
        history_message(&mut Cells::new(row))
    })?;
    messages.reverse();
    Ok(messages)
}

/// Persisted Space provenance. Only the gateway can authorize its Direct turns.
pub enum SharedHistorySource<'a> {
    LaunchReceipt(&'a str),
    QueuedSharing(&'a str),
}

impl std::fmt::Debug for SharedHistorySource<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SharedHistorySource")
            .finish_non_exhaustive()
    }
}

fn visible_turns(
    db: &Connection,
    sql: &str,
    params: impl Params,
    limit: usize,
    mut project: impl FnMut(&Row<'_>) -> rusqlite::Result<Option<SpaceTurnView>>,
) -> crate::Result<Vec<SpaceTurnView>> {
    let mut statement = db.prepare_cached(sql)?;
    let mut rows = statement.query(params)?;
    let mut turns = Vec::new();
    // Hidden turns must not displace visible history or queue entries.
    while turns.len() < limit {
        let Some(row) = rows.next()? else { break };
        if let Some(turn) = project(row)? {
            turns.push(turn);
        }
    }
    Ok(turns)
}

fn shared_history_in(
    db: &Connection,
    id: &str,
    allows_direct: impl Fn(&str, SharedHistorySource<'_>) -> bool,
) -> crate::Result<Vec<SpaceTurnView>> {
    const HISTORY: &str = text!(
        "SELECT ",
        VISIBLE_TURN_COLUMNS,
        ", q.from_space,
         CASE WHEN q.from_space THEN (
             SELECT CASE WHEN typeof(a.content)='text' THEN a.content END
             FROM extension_aggregate a
             WHERE a.extension_id=?2 AND a.kind=?3 AND a.aggregate_key=json_quote(q.id)
               AND a.scope_key='turn-state:' || ts.id AND a.session_soul_id=?1
         ) END, ts.status, ts.prior_outcome ",
        VISIBLE_USER_TURNS,
        " AND ts.id IS NOT NULL ORDER BY q.position DESC"
    );
    let launch = AggregateKind::LaunchedTurn;
    let mut turns = visible_turns(
        db,
        HISTORY,
        params![id, launch.owner(), launch.stored()],
        HISTORY_LIMIT,
        |row| {
            let mut cells = Cells::new(row);
            let turn_id: String = cells.get()?;
            let question = cells.text()?;
            let content = cells.text()?;
            let from_space: bool = cells.get()?;
            let receipt = cells.text()?;
            // Chat owns mentions. Only Direct turns scoped to this reader belong here.
            if from_space
                && !receipt
                    .is_some_and(|r| allows_direct(&turn_id, SharedHistorySource::LaunchReceipt(r)))
            {
                return Ok(None);
            }
            let answer = content.and_then(|content| final_answer(&turn_id, content));
            let stored = crate::turn_status(&mut cells)?;
            let outcome = cells.text()?.and_then(PriorOutcome::from_wire);
            let status = match stored {
                TurnStatus::Running => Status::Streaming,
                TurnStatus::Done => Status::Completed,
                TurnStatus::Error => Status::Failed,
                TurnStatus::Interrupted if outcome == Some(PriorOutcome::Cancelled) => {
                    Status::Cancelled
                }
                TurnStatus::Interrupted => Status::Interrupted,
            };
            Ok(Some(SpaceTurnView {
                id: turn_id,
                interruptible: None,
                status,
                question: question.unwrap_or_default().into(),
                answer,
            }))
        },
    )?;
    // Keep the latest visible started turn even if the queue fills the window.
    let queued = shared_queue(
        db,
        id,
        HISTORY_LIMIT - usize::from(!turns.is_empty()),
        allows_direct,
    )?;
    turns.truncate(HISTORY_LIMIT - queued.len());
    turns.reverse();
    turns.extend(queued);
    Ok(turns)
}

/// Before launch, the gateway's persisted input is the source of provenance.
fn shared_queue(
    db: &Connection,
    id: &str,
    limit: usize,
    allows_direct: impl Fn(&str, SharedHistorySource<'_>) -> bool,
) -> crate::Result<Vec<SpaceTurnView>> {
    const QUEUED: &str = "SELECT turn_id, substr(coalesce(json_extract(body,'$.turn.display_request'),
                                                           json_extract(body,'$.turn.request')),1,4096),
        json_type(body,'$.input') IS 'object'
            AND coalesce(json_type(body,'$.input.sharing'),'null')='null',
        CASE WHEN json_type(body,'$.input.sharing') IS 'object'
             THEN json_extract(body,'$.input.sharing') END
        FROM (SELECT p.turn_id, p.position, CASE WHEN json_valid(p.payload) THEN p.payload END AS body
              FROM gateway_pending_turn p WHERE p.session_id=?1 AND p.kind='queued'
                AND NOT EXISTS(SELECT 1 FROM session_turn_soul q WHERE q.id=p.turn_id))
        WHERE json_extract(body,'$.turn.turn_id')=turn_id
          AND json_extract(body,'$.turn.session_id')=?1
          AND json_extract(body,'$.turn.request_kind')='user'
          AND json_extract(body,'$.turn.council_entry_id') IS NULL
          AND json_type(body,'$.turn.request')='text'
          AND coalesce(json_type(body,'$.turn.display_request'),'null') IN ('text','null')
        ORDER BY position, turn_id";
    visible_turns(db, QUEUED, [id], limit, |row| {
        let mut cells = Cells::new(row);
        let id: String = cells.get()?;
        let question = cells.text()?;
        let owner: bool = cells.get()?;
        let sharing = cells.text()?;
        let direct = sharing
            .is_some_and(|json| allows_direct(&id, SharedHistorySource::QueuedSharing(json)));
        Ok((owner || direct)
            .then(|| SpaceTurnView::new(id, Status::Queued, question.unwrap_or_default().into())))
    })
}

/// Read ordinary owner turns and authorized Direct turns, including status, in one snapshot.
/// The caller must validate current Read consent and authorize each Direct source.
pub fn shared_history(
    store: &SqliteStore,
    id: &str,
    allows_direct: impl Fn(&str, SharedHistorySource<'_>) -> bool,
) -> vis_store::Result<Vec<SpaceTurnView>> {
    store.read(|db| {
        let active = db.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_soul s WHERE s.id=?1
                AND s.archived_at IS NULL AND s.claimed_at IS NOT NULL
                AND s.parent_state_id IS NULL AND s.external_id IS NULL
                AND EXISTS(SELECT 1 FROM session_state st WHERE st.session_soul_id=s.id)
                AND NOT EXISTS(SELECT 1 FROM session_agent a WHERE a.session_id=s.id))",
            [id],
            |row| row.get::<_, bool>(0),
        )?;
        if !active {
            return Err(Error::Invalid("inactive shared session"));
        }
        shared_history_in(db, id, allows_direct)
    })
}

/// Reads only the exact shape of an answer. Another block or key can hold internal work.
fn final_answer(turn: &str, content: &str) -> Option<String> {
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Prose {
        id: String,
        r#type: String,
        markdown: String,
    }

    let [part]: [Prose; 1] = serde_json::from_str(content).ok()?;
    let block = (part.r#type == "prose").then_some(Block::Prose {
        id: part.id,
        markdown: part.markdown,
    })?;
    vis_store::final_answer(turn, &[block]).map(|text| text.chars().take(4096).collect())
}

/// The implicit owner of every row in the main store. Never a person's row.
pub const MAIN_OWNER: &str = "local";

/// The host pins the returned random row ID to the verified subject outside
/// the session DB. Never discover a binding by scanning existing owner names.
pub fn provision(store: &SqliteStore, subject: &str) -> vis_store::Result<String> {
    store.write_durable(|db| {
        let id = new_id(db)?;
        db.execute(
            "INSERT INTO owner(id,name,created_at) VALUES(?1,?2,?3)",
            params![id, subject, now_ms()],
        )?;
        Ok(id)
    })
}

/// Host-pinned row and independently derived gateway/human label.
#[derive(Clone)]
pub struct Binding {
    pub row: String,
    pub subject: String,
}
impl std::fmt::Debug for Binding {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Binding(..)")
    }
}
impl Binding {
    /// Verify a pinned row without creating, upgrading or recovering a store.
    pub fn verify_file(&self, file: &std::path::Path) -> crate::Result<()> {
        use rusqlite::OpenFlags;
        let db = Connection::open_with_flags(
            file,
            OpenFlags::SQLITE_OPEN_READ_ONLY | OpenFlags::SQLITE_OPEN_NOFOLLOW,
        )?;
        db.execute_batch("PRAGMA trusted_schema=OFF; PRAGMA query_only=ON; BEGIN")?;
        let generation: i64 =
            db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| {
                r.get(0)
            })?;
        if generation != crate::GENERATION {
            return Err(Error::Invalid("unexpected session schema"));
        }
        self.check(&db)
    }
    pub fn verify(&self, store: &SqliteStore) -> vis_store::Result<()> {
        store.read(|db| self.check(db))
    }
    /// False means the pin is invalid. A failed read cannot establish removal.
    pub fn bound(&self, store: &SqliteStore) -> vis_store::Result<bool> {
        store.read(|db| self.bound_in(db))
    }
    fn bound_in(&self, db: &Connection) -> crate::Result<bool> {
        Ok(vis_codec::id::is_uuid(&self.row)
            && db.query_row(
                "SELECT EXISTS(SELECT 1 FROM owner WHERE id=?1 AND name=?2 AND created_at>0)",
                params![self.row, self.subject],
                |r| r.get::<_, bool>(0),
            )?)
    }
    pub(crate) fn check(&self, db: &Connection) -> crate::Result<()> {
        if !self.bound_in(db)? {
            return Err(Error::Invalid("unbound session owner"));
        }
        Ok(())
    }

    pub fn create(&self, store: &SqliteStore, input: &NewSession) -> vis_store::Result<String> {
        if input.root.is_empty()
            || input.owner_id.is_some()
            || input.id.is_some()
            || input.parent_session_id.is_some()
            || input.parent_state_id.is_some()
            || input.external_id.is_some()
            || input.origin.is_some()
            || input.claimed == Some(false)
        {
            return Err(vis_store::Error::Invalid("invalid private session"));
        }
        self.insert(store, input, None)
    }

    /// The host pins both identifiers and the root at admission. No project
    /// association is ever inferred from a matching directory alone.
    pub fn create_personal(
        &self,
        store: &SqliteStore,
        project: &str,
        root: &str,
        current: impl Fn() -> bool,
    ) -> vis_store::Result<String> {
        if root.is_empty() || project.is_empty() {
            return Err(vis_store::Error::Invalid("missing personal project"));
        }
        self.insert(
            store,
            &NewSession {
                root: root.into(),
                ..Default::default()
            },
            Some((project, &current)),
        )
    }

    fn insert(
        &self,
        store: &SqliteStore,
        input: &NewSession,
        personal: Option<(&str, &dyn Fn() -> bool)>,
    ) -> vis_store::Result<String> {
        store.write(|db| {
            self.check(db)?;
            let id = new_id(db)?;
            let now = now_ms();
            db.execute(
                CREATE_SOUL,
                params![
                    id,
                    input.channel,
                    input.runtime_id,
                    rusqlite::types::Null,
                    self.row,
                    rusqlite::types::Null,
                    now,
                    now,
                    rusqlite::types::Null
                ],
            )?;
            let root = crate::roots::insert_root(db, &input.root)?;
            db.execute(
                CREATE_STATE,
                params![
                    new_id(db)?,
                    id,
                    root,
                    input.title,
                    input.model,
                    input.provider,
                    now
                ],
            )?;
            if let Some((project, current)) = personal {
                let active = db.query_row(
                    "SELECT EXISTS(SELECT 1 FROM project WHERE id=?1 AND owner_id=?2
                        AND root=?3 AND name='Personal' AND archived_at IS NULL)",
                    params![project, self.row, input.root],
                    |row| row.get::<_, bool>(0),
                )?;
                if !active || !current() {
                    return Err(Error::Invalid("inactive personal project"));
                }
                crate::navigation::assign_project(db, &id, Some(project))?;
            }
            Ok(id)
        })
    }

    fn require_active(&self, db: &Connection, id: &str) -> crate::Result<()> {
        if self
            .resume_in(db, id)?
            .is_none_or(|s| s.archived_at.is_some())
        {
            return Err(Error::Invalid("inactive private session"));
        }
        Ok(())
    }

    /// Reopen only an active Personal leader at the exact host-pinned root.
    /// This does not grant model, worker or Council access.
    pub fn personal_title(
        &self,
        store: &SqliteStore,
        project: &str,
        root: &str,
        id: &str,
    ) -> vis_store::Result<Option<String>> {
        store.read(|db| {
            self.project_in(
                db,
                CouncilProject::Personal(PersonalPin { project, root }),
                id,
                false,
            )
            .map(|(title, _)| title)
        })
    }

    /// Only user turns and final prose from the latest state of the active
    /// Personal leader. Never expose iterations, reasoning or older replies.
    pub fn personal_history(
        &self,
        store: &SqliteStore,
        project: &str,
        root: &str,
        id: &str,
    ) -> vis_store::Result<(Option<String>, Vec<HistoryMessage>)> {
        store.read(|db| {
            let (title, _) = self.project_in(
                db,
                CouncilProject::Personal(PersonalPin { project, root }),
                id,
                false,
            )?;
            Ok((title, history_in(db, id)?))
        })
    }

    fn require_active_target(
        &self,
        db: &Connection,
        id: &str,
        personal: Option<PersonalPin<'_>>,
    ) -> crate::Result<()> {
        match personal {
            Some(pin) => self
                .project_in(db, CouncilProject::Personal(pin), id, false)
                .map(|_| ()),
            None => self.require_active(db, id),
        }
    }

    /// Only for a host-selected Council session. Never use a project file grant here.
    pub fn council_choice(
        &self,
        store: &SqliteStore,
        project: CouncilProject<'_>,
        id: &str,
    ) -> vis_store::Result<Option<(String, Option<String>)>> {
        store.read(|db| {
            let (title, archived) = self.project_in(db, project, id, true)?;
            Ok((!archived).then(|| (id.to_owned(), title)))
        })
    }

    /// Whether the owner may link this session now. A failed read is an error,
    /// so it never looks like a withdrawn approval.
    pub fn is_council_choice(
        &self,
        store: &SqliteStore,
        project: CouncilProject<'_>,
        id: &str,
    ) -> vis_store::Result<bool> {
        store.read(|db| match self.project_in(db, project, id, true) {
            Ok((_, archived)) => Ok(!archived),
            Err(Error::Sqlite(rusqlite::Error::QueryReturnedNoRows)) => Ok(false),
            Err(error) => Err(error),
        })
    }

    fn project_in(
        &self,
        db: &Connection,
        project: CouncilProject<'_>,
        id: &str,
        include_archived: bool,
    ) -> crate::Result<(Option<String>, bool)> {
        let (project, root, personal) = match project {
            CouncilProject::Personal(pin) => (pin.project, pin.root, true),
            CouncilProject::Owned { project, root } => (project, root, false),
            CouncilProject::Main { project, root } => {
                return self.main_in(db, project, root, id, include_archived);
            }
        };
        self.check(db)?;
        if project.is_empty() || root.is_empty() {
            return Err(Error::Invalid("missing Council project"));
        }
        db.query_row(
            &format!(
                "SELECT CASE WHEN s.archived_at IS NULL THEN st.title END,s.archived_at IS NOT NULL {} AND s.id=?4 AND (?5 OR s.archived_at IS NULL)
                 AND (p.name='Personal')=?6",
                Self::PROJECT
            ),
            params![self.row, project, root, id, include_archived, personal],
            |row| Ok((row.get(0)?,row.get(1)?)),
        )
        .map_err(Into::into)
    }

    /// An ordinary session of the main store. Subagents and sessions that a
    /// program tracks by an external name are never Council targets.
    fn main_in(
        &self,
        db: &Connection,
        project: &str,
        root: &str,
        id: &str,
        include_archived: bool,
    ) -> crate::Result<(Option<String>, bool)> {
        if self.row != MAIN_OWNER || project.is_empty() || root.is_empty() {
            return Err(Error::Invalid("missing Council project"));
        }
        db.query_row(
            "SELECT CASE WHEN s.archived_at IS NULL THEN st.title END,s.archived_at IS NOT NULL
             FROM session_soul s
             JOIN project p ON p.id=s.project_id
             JOIN session_state st ON st.id=(SELECT id FROM session_state
                WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
             WHERE coalesce(s.owner_id,?1)=?1 AND p.owner_id=?1 AND p.id=?2 AND p.root=?3
               AND p.archived_at IS NULL AND s.id=?4 AND (?5 OR s.archived_at IS NULL)
               AND s.parent_state_id IS NULL AND s.external_id IS NULL AND s.claimed_at IS NOT NULL
               AND NOT EXISTS(SELECT 1 FROM session_agent a WHERE a.session_id=s.id)",
            params![self.row, project, root, id, include_archived],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .map_err(Into::into)
    }

    /// The newest active leaders in this person's pinned Personal project.
    pub fn personal_choices(
        &self,
        store: &SqliteStore,
        project: &str,
        root: &str,
    ) -> vis_store::Result<Vec<(String, Option<String>)>> {
        self.personal_link_choices(store, project, root, &[])
    }

    /// Keep older linked sessions visible without displacing recent choices.
    pub fn personal_link_choices(
        &self,
        store: &SqliteStore,
        project: &str,
        root: &str,
        linked: &[String],
    ) -> vis_store::Result<Vec<(String, Option<String>)>> {
        if linked.len() > 100 {
            return Err(vis_store::Error::Invalid("too many linked sessions"));
        }
        store.read(|db| {
            self.check(db)?;
            crate::rows(
                db,
                &format!(
                    "WITH active AS NOT MATERIALIZED (
                        SELECT s.id,st.title,s.created_at {} AND p.name='Personal' AND s.archived_at IS NULL
                     ), recent AS (SELECT * FROM active ORDER BY created_at DESC,id LIMIT 100)
                     SELECT id,title FROM (
                        SELECT * FROM recent UNION SELECT * FROM active WHERE id IN (SELECT value FROM json_each(?4))
                     ) ORDER BY created_at DESC,id",
                    Self::PROJECT
                ),
                params![self.row, project, root,vis_codec::json::to_string(linked)?],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
        })
    }

    const PROJECT: &str = "FROM session_soul s
                 JOIN project p ON p.id=s.project_id AND p.owner_id=s.owner_id
                 JOIN session_state st ON st.id=(SELECT id FROM session_state
                    WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
                 JOIN session_root r ON r.id=st.root_id AND r.root=p.root
                 WHERE s.owner_id=?1 AND p.id=?2 AND p.root=?3
                   AND p.archived_at IS NULL
                   AND s.parent_state_id IS NULL AND st.parent_state_id IS NULL
                   AND s.forked_from_session_id IS NULL AND NOT EXISTS (SELECT 1 FROM space_member m WHERE m.session_id=s.id)
                   AND s.imported_from IS NULL AND s.external_id IS NULL AND s.claimed_at IS NOT NULL";

    /// Return the current root only for a live private session of this binding.
    pub fn private_root(&self, store: &SqliteStore, id: &str) -> vis_store::Result<String> {
        store.read(|db| {
            self.require_active(db, id)?;
            let root: String = db.query_row(
                "SELECT r.root FROM session_state st JOIN session_root r ON r.id=st.root_id
                 WHERE st.session_soul_id=?1 ORDER BY st.version DESC LIMIT 1",
                [id],
                |row| row.get(0),
            )?;
            if root.is_empty() {
                return Err(Error::Invalid("missing private root"));
            }
            Ok(root)
        })
    }

    /// Check the owner and load the session in the same read transaction.
    pub fn resume(
        &self,
        store: &SqliteStore,
        id: &str,
    ) -> vis_store::Result<Option<SessionRecord>> {
        store.read(|db| self.resume_in(db, id))
    }

    fn resume_in(&self, db: &Connection, id: &str) -> crate::Result<Option<SessionRecord>> {
        self.check(db)?;
        if !db.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_soul WHERE id=?1 AND owner_id=?2
                AND parent_state_id IS NULL AND forked_from_session_id IS NULL
                AND project_id IS NULL AND NOT EXISTS (SELECT 1 FROM space_member m WHERE m.session_id=session_soul.id) AND imported_from IS NULL
                AND external_id IS NULL AND claimed_at IS NOT NULL)",
            params![id, self.row],
            |r| r.get::<_, bool>(0),
        )? {
            return Ok(None);
        }
        get_session(db, id)
    }
}

/// The host supplies the exact project and root for a Personal leader.
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct PersonalPin<'a> {
    pub project: &'a str,
    pub root: &'a str,
}

pub struct SessionPin<'a> {
    pub owner: Binding,
    pub id: &'a str,
    pub personal: Option<PersonalPin<'a>>,
}

impl SessionPin<'_> {
    fn require_active(&self, db: &Connection) -> crate::Result<()> {
        self.owner.require_active_target(db, self.id, self.personal)
    }

    /// The caller holds membership stable until commit. A busy retry checks it again.
    pub fn claim_queued_turn(
        &self,
        store: &SqliteStore,
        expected: &vis_store::PendingTurn,
        current: impl Fn() -> bool,
    ) -> vis_store::Result<vis_store::TurnRun> {
        if self.id != expected.session_id {
            return Err(vis_store::Error::Invalid("wrong queue session"));
        }
        store.write(|db| {
            self.require_active(db)?;
            let claim = crate::queue::claim_private_on(db, expected)?;
            if !current() {
                return Err(Error::Invalid("expired session request"));
            }
            Ok(claim)
        })
    }

    /// Read only a queued row under this active session in the same snapshot.
    pub fn queued_turn(
        &self,
        store: &SqliteStore,
        turn: &str,
    ) -> vis_store::Result<Option<vis_store::PendingTurn>> {
        store.read(|db| {
            self.require_active(db)?;
            crate::queue::queued_on(db, self.id, turn)
        })
    }
}

/// Host approval for one session in a dedicated owner store. No file or runtime rights.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum CouncilProject<'a> {
    Personal(PersonalPin<'a>),
    Owned {
        project: &'a str,
        root: &'a str,
    },
    /// A project of the main store. Its rows belong to the implicit owner
    /// `local`, so the host may assign it only to the verified gateway owner.
    Main {
        project: &'a str,
        root: &'a str,
    },
}

pub struct CouncilPin<'a> {
    pub owner: Binding,
    pub id: &'a str,
    pub project: Option<CouncilProject<'a>>,
}

pub struct SessionStorePins<'a> {
    pub store: &'a SqliteStore,
    pub sessions: Vec<CouncilPin<'a>>,
}

impl std::fmt::Debug for CouncilProject<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("CouncilProject(..)")
    }
}
impl std::fmt::Debug for CouncilPin<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("CouncilPin(..)")
    }
}
impl std::fmt::Debug for PersonalPin<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("PersonalPin(..)")
    }
}
impl std::fmt::Debug for SessionPin<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SessionPin(..)")
    }
}
impl std::fmt::Debug for SessionStorePins<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SessionStorePins(..)")
    }
}

/// Hold every session writer through one operation on separate stores.
pub fn with_pinned<T>(
    groups: &[SessionStorePins<'_>],
    operation: impl FnOnce() -> vis_store::Result<T>,
) -> vis_store::Result<T> {
    with_pinned_unlink(groups, &[], operation)
}

/// For unlinking only. Archived project sessions must be listed explicitly
/// and pinned in the final (reader) store. Never use this for data access.
pub fn with_pinned_unlink<T>(
    groups: &[SessionStorePins<'_>],
    retired: &[&str],
    operation: impl FnOnce() -> vis_store::Result<T>,
) -> vis_store::Result<T> {
    if retired.len() > 100
        || retired.iter().any(|id| {
            !groups.last().is_some_and(|group| {
                group
                    .sessions
                    .iter()
                    .any(|pin| pin.id == *id && pin.project.is_some())
            })
        })
    {
        return Err(vis_store::Error::Invalid("invalid session unlink"));
    }
    let stores: Vec<_> = groups.iter().map(|group| group.store).collect();
    SqliteStore::hold_sessions(
        &stores,
        |index, db| {
            for pin in &groups[index].sessions {
                if let Some(project) = pin.project {
                    pin.owner.project_in(
                        db,
                        project,
                        pin.id,
                        index + 1 == groups.len() && retired.contains(&pin.id),
                    )?;
                } else {
                    pin.owner.require_active(db, pin.id)?;
                }
            }
            Ok(())
        },
        operation,
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn shared_history(store: &SqliteStore, id: &str) -> vis_store::Result<Vec<SpaceTurnView>> {
        super::shared_history(store, id, |_, _| false)
    }

    #[test]
    fn a_main_project_offers_only_its_ordinary_sessions_to_the_main_owner() {
        use vis_store::{NavigationStore, SessionStore};
        let store = SqliteStore::memory().unwrap();
        let alice = provision(&store, "alice").unwrap();
        let main = Binding {
            row: MAIN_OWNER.into(),
            subject: "alice".into(),
        };
        let person = Binding {
            row: alice,
            subject: "alice".into(),
        };
        let project = |name: &str, root: &str| {
            store
                .project_create(&vis_store::NewProject {
                    name: name.into(),
                    root: Some(root.into()),
                    ..Default::default()
                })
                .unwrap()
                .id
        };
        let (growth, other) = (project("Growth", "/growth"), project("Other", "/other"));
        let session = |external: Option<&str>| {
            let id = store
                .session_create(&NewSession {
                    root: "/growth".into(),
                    title: Some("Report review".into()),
                    external_id: external.map(Into::into),
                    claimed: Some(true),
                    ..Default::default()
                })
                .unwrap();
            store.session_set_project(&id, Some(&growth)).unwrap();
            id
        };
        let id = session(None);
        assert!(main.private_root(&store, &id).is_err());
        let audit = session(Some("prompt-audit:1"));
        let child = session(None);
        store
            .write(|db| {
                db.execute(
                    "UPDATE session_soul SET parent_state_id=(SELECT id FROM session_state
                        WHERE session_soul_id=?1) WHERE id=?2",
                    [&id, &child],
                )?;
                Ok(())
            })
            .unwrap();
        let pin = |project, root| CouncilProject::Main { project, root };
        let growth_pin = pin(growth.as_str(), "/growth");
        let choice = |owner: &Binding, pin, id: &str| owner.council_choice(&store, pin, id);
        assert_eq!(
            choice(&main, growth_pin, &id).unwrap(),
            Some((id.clone(), Some("Report review".into())))
        );
        for hidden in [&audit, &child] {
            assert!(choice(&main, growth_pin, hidden).is_err());
            assert!(!main.is_council_choice(&store, growth_pin, hidden).unwrap());
        }
        assert!(choice(&main, pin(&other, "/other"), &id).is_err());
        assert!(choice(&main, pin(&growth, "/other"), &id).is_err());
        // Neither kind of owner can use the project kind of the other.
        assert!(choice(&person, growth_pin, &id).is_err());
        let owned = CouncilProject::Owned {
            project: &growth,
            root: "/growth",
        };
        assert!(choice(&main, owned, &id).is_err());
        store.session_set_project(&id, Some(&other)).unwrap();
        assert!(choice(&main, growth_pin, &id).is_err());
    }

    #[test]
    fn council_project_does_not_grant_personal_access_or_survive_a_move() {
        use vis_store::{NavigationStore, SessionStore};
        let store = SqliteStore::memory().unwrap();
        let row = provision(&store, "alice").unwrap();
        let owner = || Binding {
            row: row.clone(),
            subject: "alice".into(),
        };
        let other = Binding {
            row: provision(&store, "bob").unwrap(),
            subject: "bob".into(),
        };
        store
            .write(|db| {
                db.execute(
                    "INSERT INTO project(id,owner_id,name,root,created_at) VALUES
                ('one',?1,'Growth','/growth',1),('two',?1,'Personal','/home',1)",
                    [&row],
                )?;
                Ok(())
            })
            .unwrap();
        let id = owner()
            .create(
                &store,
                &NewSession {
                    root: "/growth".into(),
                    title: Some("Private".into()),
                    ..Default::default()
                },
            )
            .unwrap();
        let project = CouncilProject::Owned {
            project: "one",
            root: "/growth",
        };
        let title = |project| owner().council_choice(&store, project, &id);
        assert!(title(project).is_err());
        store.session_set_project(&id, Some("one")).unwrap();
        assert_eq!(
            title(project).unwrap().unwrap().1.as_deref(),
            Some("Private")
        );
        assert!(other.council_choice(&store, project, &id).is_err());
        assert!(
            owner()
                .personal_title(&store, "one", "/growth", &id)
                .is_err()
        );
        assert!(
            owner()
                .personal_history(&store, "one", "/growth", &id)
                .is_err()
        );
        assert!(
            title(CouncilProject::Owned {
                project: "one",
                root: "/wrong"
            })
            .is_err()
        );
        let pins = [SessionStorePins {
            store: &store,
            sessions: vec![CouncilPin {
                owner: owner(),
                id: &id,
                project: Some(project),
            }],
        }];
        with_pinned(&pins, || Ok(())).unwrap();
        store.session_change_root(&id, "/home").unwrap();
        assert!(title(project).is_err());
        assert!(
            title(CouncilProject::Owned {
                project: "two",
                root: "/home"
            })
            .is_err()
        );
        assert!(with_pinned::<()>(&pins, || panic!("stale destination")).is_err());
        assert_eq!(
            store
                .session_get(&id)
                .unwrap()
                .unwrap()
                .project_id
                .as_deref(),
            Some("two")
        );
    }

    #[test]
    fn personal_history_is_private_bounded_and_display_only() {
        use vis_contract::turns::RequestKind;
        use vis_store::{NewTurn, SessionStore, TurnStatus, TurnStore};
        let store = SqliteStore::memory().unwrap();
        let bind = |subject: &str| Binding {
            row: provision(&store, subject).unwrap(),
            subject: subject.into(),
        };
        let owner = bind("alice");
        let other = bind("bob");
        store
            .write(|db| {
                db.execute(
                    "INSERT INTO project(id,owner_id,name,root,created_at) VALUES
                 ('mine',?1,'Personal','/alice',1),('other',?2,'Personal','/bob',1)",
                    params![owner.row, other.row],
                )?;
                Ok(())
            })
            .unwrap();
        let id = owner
            .create_personal(&store, "mine", "/alice", || true)
            .unwrap();
        let history = || owner.personal_history(&store, "mine", "/alice", &id);
        assert_eq!(history().unwrap(), (None, Vec::new()));
        store
            .session_update_title(&id, Some("Weekly review"))
            .unwrap();
        let add = |request: String, display: Option<String>, kind| {
            store
                .turn_create(&NewTurn {
                    session_id: id.clone(),
                    user_request: Some(request),
                    display_request: display,
                    request_kind: kind,
                    council_entry_id: (kind == RequestKind::Council).then_some(1),
                    status: Some(TurnStatus::Done),
                    ..Default::default()
                })
                .unwrap()
        };
        let turns: Vec<_> = (0..21)
            .map(|index| add(format!("question {index}"), None, RequestKind::User))
            .collect();
        let turn = add(
            "private paste".into(),
            Some("display text".into()),
            RequestKind::User,
        );
        store.write(|db| {
            db.execute(
                "INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,llm_assistant_prose)
                 SELECT 'test',id,1,'done','internal tool',1,'model answer'
                 FROM session_turn_state WHERE session_turn_soul_id=?1", [&turn])?;
            db.execute(
                "INSERT INTO council_entry(id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
                 VALUES(1,?1,'active','test','council',3,'key','pin')", [&id])?;
            Ok(())
        }).unwrap();
        let last = add("ł".repeat(4097), None, RequestKind::User);
        add("internal council".into(), None, RequestKind::Council);
        let unanswered = |turn_id, question| HistoryMessage {
            turn_id,
            question,
            answer: None,
        };
        let mut expected: Vec<_> = (3..21)
            .map(|i| unanswered(turns[i].clone(), format!("question {i}")))
            .collect();
        expected.push(unanswered(turn.clone(), "display text".into()));
        expected.push(unanswered(last, "ł".repeat(4096)));
        let page = history().unwrap();
        let mut ids = std::collections::HashSet::new();
        for message in &page.1 {
            assert!(!message.turn_id.is_empty() && ids.insert(&message.turn_id));
        }
        assert_eq!(page, (Some("Weekly review".into()), expected));
        let set_content = |content: &str| {
            store
                .write(|db| {
                    db.execute(
                        "UPDATE session_turn_state SET content_json=?2
                         WHERE session_turn_soul_id=?1",
                        params![turn, content],
                    )?;
                    Ok(())
                })
                .unwrap();
        };
        let final_text =
            serde_json::json!([{"id":"block_1","type":"prose","markdown":"ą".repeat(4097)}]);
        set_content(&final_text.to_string());
        // The last step had no model, so this is the output of a host command.
        assert_eq!(history().unwrap().1[18].answer, None);
        store
            .write(|db| {
                db.execute(
                    "UPDATE session_turn_iteration SET llm_actual_provider='p',llm_actual_model='m'
                     WHERE id='test'",
                    [],
                )?;
                Ok(())
            })
            .unwrap();
        // Vis wrote this text when the goal used its budget. The last step had a model.
        let goal_note = serde_json::json!(
            [{"id":format!("{turn}:goal"),"type":"prose","markdown":"Goal budget reached."}]
        );
        set_content(&goal_note.to_string());
        assert_eq!(history().unwrap().1[18].answer, None);
        for invalid in [
            "not JSON",
            r#"[{"type":"prose","id":"","markdown":"internal"}]"#,
            r#"[{"type":"tool","id":"block_1","markdown":"code"}]"#,
            r#"[{"type":"prose","id":"block_1","markdown":"internal","reasoning":true}]"#,
            r#"[{"type":"prose","id":"block_1","markdown":"internal"},{"type":"tool"}]"#,
        ] {
            set_content(invalid);
            assert_eq!(history().unwrap().1[18].answer, None);
        }
        set_content(&final_text.to_string());
        assert_eq!(
            history().unwrap().1[18],
            HistoryMessage {
                turn_id: turn.clone(),
                question: "display text".into(),
                answer: Some("ą".repeat(4096)),
            }
        );
        store
            .turn_retry(&turn, Some(TurnStatus::Running), None, None)
            .unwrap()
            .unwrap();
        assert_eq!(history().unwrap().1[18].answer, None);
        set_content(&final_text.to_string());
        assert_eq!(history().unwrap().1[18].answer, None);
        assert!(
            other
                .personal_history(&store, "mine", "/alice", &id)
                .is_err()
        );
        assert!(
            owner
                .personal_history(&store, "other", "/bob", &id)
                .is_err()
        );
        assert!(owner.personal_history(&store, "mine", "/bob", &id).is_err());
        store.session_set_archived(&id, true).unwrap();
        assert!(history().is_err());
    }

    #[test]
    fn shared_history_returns_only_display_questions_and_final_model_prose() {
        use vis_store::{NewTurn, SessionStore, TurnStatus, TurnStore};
        let store = SqliteStore::memory().unwrap();
        let id = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        assert!(shared_history(&store, &id).unwrap().is_empty());
        let turn = store
            .turn_create(&NewTurn {
                session_id: id.clone(),
                user_request: Some("internal prompt".into()),
                display_request: Some("display question".into()),
                status: Some(TurnStatus::Done),
                ..Default::default()
            })
            .unwrap();
        store
            .write(|db| {
                db.execute(
                    "INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,llm_assistant_prose)
                     SELECT 'shared',id,1,'done','internal code',1,'intermediate prose'
                     FROM session_turn_state WHERE session_turn_soul_id=?1",
                    [&turn],
                )?;
                db.execute(
                    "UPDATE session_turn_state SET content_json=?2 WHERE session_turn_soul_id=?1",
                    params![turn, r#"[{"id":"block_1","type":"prose","markdown":"final prose"}]"#],
                )?;
                Ok(())
            })
            .unwrap();
        let mut expected = SpaceTurnView {
            id: turn.clone(),
            interruptible: None,
            status: Status::Completed,
            question: "display question".into(),
            answer: None,
        };
        assert_eq!(
            shared_history(&store, &id).unwrap().as_slice(),
            std::slice::from_ref(&expected)
        );
        store
            .write(|db| {
                db.execute(
                    "UPDATE session_turn_iteration SET llm_actual_provider='p',llm_actual_model='m'
                     WHERE id='shared'",
                    [],
                )?;
                Ok(())
            })
            .unwrap();
        expected.answer = Some("final prose".into());
        assert_eq!(shared_history(&store, &id).unwrap(), [expected]);

        store
            .turn_retry(&turn, Some(TurnStatus::Running), None, None)
            .unwrap()
            .unwrap();
        let rows = shared_history(&store, &id).unwrap();
        assert_eq!(rows[0].status, Status::Streaming);
        assert_eq!(rows[0].answer, None);
    }

    #[test]
    fn shared_history_only_exposes_authorized_direct_launches() {
        use vis_store::{AggregateKey, NewAggregate, NewTurn, QueueUpdate, SessionStore};
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let cases = [
            (None, "UNSELECTED", None),
            (Some("mention"), "UNSELECTED", None),
            (Some("mention"), r#"{"publish":null,"files":[]}"#, None),
            (
                Some("mention"),
                r#"{"publish":"selected","files":[]}"#,
                None,
            ),
            (Some("direct"), "direct answer", Some("direct answer")),
        ];
        for (index, (receipt, markdown, expected)) in cases.into_iter().enumerate() {
            let turn = format!("shared-{index}");
            let receipt = receipt.map(|content| NewAggregate {
                kind: AggregateKind::LaunchedTurn,
                key: AggregateKey::Text(turn.clone()),
                index: None,
                content: Some(content.into()),
                session: Some(sid.clone()),
                turn_state: None,
            });
            store
                .claim_session_turn(
                    &NewTurn {
                        id: Some(turn.clone()),
                        session_id: sid.clone(),
                        user_request: Some("internal prompt".into()),
                        display_request: Some("display question".into()),
                        from_space: true,
                        status: Some(TurnStatus::Running),
                        ..Default::default()
                    },
                    &QueueUpdate::default(),
                    receipt.as_ref(),
                )
                .unwrap();
            let history = || {
                super::shared_history(&store, &sid, |_, source| {
                    matches!(source, SharedHistorySource::LaunchReceipt("direct"))
                })
                .unwrap()
            };
            let running = expected.map(|_| {
                SpaceTurnView::new(turn.clone(), Status::Streaming, "display question".into())
            });
            assert_eq!(history().as_slice(), running.as_slice());
            store
                .write(|db| {
                    db.execute(
                        "INSERT INTO session_turn_iteration
                         (id,session_turn_state_id,position,status,code,created_at,llm_actual_provider,llm_actual_model)
                         SELECT ?2,id,1,'done','',1,'p','m'
                         FROM session_turn_state WHERE session_turn_soul_id=?1",
                        params![turn, format!("mention-{index}")],
                    )?;
                    let content = vis_codec::json::to_string(&[Block::Prose {
                        id: "block_1".into(),
                        markdown: markdown.into(),
                    }])?;
                    db.execute(
                        "UPDATE session_turn_state SET status='done',content_json=?2
                         WHERE session_turn_soul_id=?1",
                        params![turn, content],
                    )?;
                    Ok(())
                })
                .unwrap();
            let rows = history();
            if let Some(answer) = expected {
                let [row] = rows.as_slice() else {
                    panic!("expected one authorized Direct turn");
                };
                assert_eq!(row.id, turn);
                assert_eq!(row.question, "display question");
                assert_eq!(row.status, Status::Completed);
                assert_eq!(row.answer.as_deref(), Some(answer));
            } else {
                assert!(rows.is_empty());
            }
        }
    }

    #[test]
    fn shared_history_bounds_the_queue_without_hiding_the_current_turn() {
        use vis_store::{
            NewTurn, PendingTurnInput, QueueStore, QueueUpdate, SessionStore, TurnStore,
        };
        let store = SqliteStore::memory().unwrap();
        let sid = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        let running = store
            .turn_create(&NewTurn {
                session_id: sid.clone(),
                user_request: Some("running question".into()),
                status: Some(TurnStatus::Running),
                ..Default::default()
            })
            .unwrap();
        let pending =
            |id: &str, request_kind: &str, session: &str, shared: bool| PendingTurnInput {
                turn_id: id.into(),
                payload: serde_json::json!({"turn":{
                "turn_id": id,
                "session_id": session,
                "request_kind": request_kind,
                "request": "raw",
                "display_request": "ą".repeat(4100),
                "attachment_previews": ["private attachment"]
            },"input":{"request":"internal", "sharing": shared.then(|| serde_json::json!({}))}})
                .to_string(),
            };
        let mut turns = vec![
            pending("council", "council", &sid, false),
            pending("foreign", "user", "another session", false),
            pending(&running, "user", &sid, false),
            PendingTurnInput {
                turn_id: "malformed".into(),
                payload: "not JSON".into(),
            },
        ];
        turns.extend((0..25).map(|i| pending(&format!("hidden-{i}"), "user", &sid, true)));
        turns.extend((0..25).map(|i| pending(&format!("queued-{i}"), "user", &sid, false)));
        store
            .replace_session_queue(
                &sid,
                &QueueUpdate {
                    turns,
                    ..Default::default()
                },
            )
            .unwrap();
        let rows = shared_history(&store, &sid).unwrap();
        assert_eq!(rows.len(), 20);
        assert_eq!(rows[0].id, running);
        assert_eq!(rows[0].status, Status::Streaming);
        assert_eq!(rows[0].question, "running question");
        for (i, row) in rows[1..].iter().enumerate() {
            assert_eq!(row.id, format!("queued-{i}"));
            assert_eq!(row.status, Status::Queued);
            assert_eq!(row.question, "ą".repeat(4096));
            assert_eq!(row.answer, None);
        }
    }

    #[test]
    fn shared_history_requires_an_active_ordinary_session() {
        use vis_store::SessionStore;
        let store = SqliteStore::memory().unwrap();
        let id = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        assert!(shared_history(&store, "missing").is_err());
        for input in [
            NewSession {
                root: "/work".into(),
                external_id: Some("external".into()),
                ..Default::default()
            },
            NewSession {
                root: "/work".into(),
                claimed: Some(false),
                ..Default::default()
            },
            NewSession {
                root: "/work".into(),
                parent_session_id: Some(id.clone()),
                ..Default::default()
            },
        ] {
            let hidden = store.session_create(&input).unwrap();
            assert!(shared_history(&store, &hidden).is_err());
        }
        let agent = store
            .session_create(&NewSession {
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap();
        store
            .write(|db| {
                db.execute(
                    "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,title,depth,
                     inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at)
                     VALUES(?1,?2,?2,'team','check','Check',1,0,'k','f',X'',1)",
                    [&agent, &id],
                )?;
                Ok(())
            })
            .unwrap();
        assert!(shared_history(&store, &agent).is_err());
        store.session_set_archived(&id, true).unwrap();
        assert!(shared_history(&store, &id).is_err());
    }

    #[test]
    fn personal_session_is_created_inside_the_pinned_project() {
        use super::browse::{Query, View};
        use vis_store::{PendingTurnInput, QueueStore, QueueUpdate};
        let store = SqliteStore::memory().unwrap();
        let owner = Binding {
            row: provision(&store, "bob").unwrap(),
            subject: "bob".into(),
        };
        let other = Binding {
            row: provision(&store, "alice").unwrap(),
            subject: "alice".into(),
        };
        store
            .write(|db| {
                db.execute(
                    "INSERT INTO project(id,owner_id,name,root,created_at) VALUES
                    ('mine',?1,'Personal','/bob',1),('other',?2,'Personal','/alice',1)",
                    params![owner.row, other.row],
                )?;
                Ok(())
            })
            .unwrap();
        let page = |project| {
            owner
                .browse(
                    &store,
                    Query {
                        view: View::Sessions,
                        project,
                        group: None,
                        session: None,
                        text: "",
                        limit: 10,
                        offset: 0,
                    },
                )
                .unwrap()
        };
        for (project, root, live) in [
            ("other", "/alice", true),
            ("mine", "/alice", true),
            ("missing", "/bob", true),
            ("mine", "/bob", false),
        ] {
            assert!(
                owner
                    .create_personal(&store, project, root, || live)
                    .is_err()
            );
        }
        assert_eq!(page(None).total, 0);
        let id = owner
            .create_personal(&store, "mine", "/bob", || true)
            .unwrap();
        assert_eq!(page(Some("mine")).total, 1);
        assert_eq!(
            owner.personal_title(&store, "mine", "/bob", &id).unwrap(),
            None
        );
        assert_eq!(
            owner.personal_choices(&store, "mine", "/bob").unwrap(),
            [(id.clone(), None)]
        );
        for (binding, root) in [(&other, "/bob"), (&owner, "/alice")] {
            assert!(
                binding
                    .personal_choices(&store, "mine", root)
                    .unwrap()
                    .is_empty()
            );
        }
        let archived = owner
            .create_personal(&store, "mine", "/bob", || true)
            .unwrap();
        store
            .write(|db| {
                db.execute(
                    "UPDATE session_soul SET archived_at=42 WHERE id=?1",
                    [&archived],
                )?;
                Ok(())
            })
            .unwrap();
        assert_eq!(
            owner.personal_choices(&store, "mine", "/bob").unwrap(),
            [(id.clone(), None)]
        );
        assert!(other.personal_title(&store, "mine", "/bob", &id).is_err());
        assert!(owner.personal_title(&store, "mine", "/alice", &id).is_err());
        assert!(owner.resume(&store, &id).unwrap().is_none());
        assert!(other.resume(&store, &id).unwrap().is_none());
        assert_eq!(
            other
                .browse(
                    &store,
                    Query {
                        view: View::Sessions,
                        project: Some("mine"),
                        group: None,
                        session: Some(&id),
                        text: "",
                        limit: 10,
                        offset: 0
                    }
                )
                .unwrap()
                .total,
            0
        );
        let pinned = |id, root| SessionPin {
            owner: Binding {
                row: owner.row.clone(),
                subject: owner.subject.clone(),
            },
            id,
            personal: Some(PersonalPin {
                project: "mine",
                root,
            }),
        };
        let queued = |id, root| pinned(id, root).queued_turn(&store, "queued");
        store
            .replace_session_queue(
                &id,
                &QueueUpdate {
                    turns: vec![PendingTurnInput {
                        turn_id: "queued".into(),
                        payload: r#"{"input":"private"}"#.into(),
                    }],
                    ..Default::default()
                },
            )
            .unwrap();
        assert_eq!(
            queued(&id, "/bob").unwrap().unwrap().payload,
            r#"{"input":"private"}"#
        );
        assert!(queued(&id, "/alice").is_err());
        assert!(queued(&archived, "/bob").is_err());
        let row = queued(&id, "/bob").unwrap().unwrap();
        let claim = |id, root| pinned(id, root).claim_queued_turn(&store, &row, || true);
        assert!(claim(&id, "/alice").is_err());
        assert!(claim(&archived, "/bob").is_err());
        store
            .write(|db| {
                db.execute("UPDATE project SET archived_at=42 WHERE id='mine'", [])?;
                Ok(())
            })
            .unwrap();
        assert!(
            owner
                .create_personal(&store, "mine", "/bob", || true)
                .is_err()
        );
        assert_eq!(page(None).total, 2);
        assert!(queued(&id, "/bob").is_err());
        assert!(claim(&id, "/bob").is_err());
        assert!(
            owner
                .personal_choices(&store, "mine", "/bob")
                .unwrap()
                .is_empty()
        );
        assert!(owner.personal_title(&store, "mine", "/bob", &id).is_err());
    }

    #[test]
    fn private_claim_preserves_queue_tail_and_rechecks_snapshot() {
        use vis_store::{PendingTurnInput, QueueStore, QueueUpdate};
        let store = SqliteStore::memory().unwrap();
        let owner = Binding {
            row: provision(&store, "alice").unwrap(),
            subject: "alice".into(),
        };
        let id = owner
            .create(
                &store,
                &NewSession {
                    root: "/work".into(),
                    ..Default::default()
                },
            )
            .unwrap();
        let pin = SessionPin {
            owner,
            id: &id,
            personal: None,
        };
        let set = |text: &str, held: bool| {
            store
                .replace_session_queue(
                    &id,
                    &QueueUpdate {
                        turns: [("one", text), ("two", "later")]
                            .map(|(key, input)| PendingTurnInput {
                                turn_id: key.into(),
                                payload: serde_json::json!({"input":input}).to_string(),
                            })
                            .to_vec(),
                        hold: held.then(Default::default),
                        ..Default::default()
                    },
                )
                .unwrap()
        };
        let get = |key| pin.queued_turn(&store, key).unwrap().unwrap();
        let claim = |row: &vis_store::PendingTurn| pin.claim_queued_turn(&store, row, || true);
        for payload in [
            r#"{"input":"private","format":1,"turn":{}}"#,
            r#"["private"]"#,
            r#"{"input":null}"#,
            r#"{"input":" "}"#,
            "{}",
            "null",
            "}",
        ] {
            store
                .replace_session_queue(
                    &id,
                    &QueueUpdate {
                        turns: vec![PendingTurnInput {
                            turn_id: "one".into(),
                            payload: payload.into(),
                        }],
                        ..Default::default()
                    },
                )
                .unwrap();
            assert!(claim(&get("one")).is_err(), "{payload}");
        }
        set("first", true);
        let old = get("one");
        assert!(claim(&old).is_err());
        set("edited", false);
        assert!(claim(&old).is_err());
        let head = get("one");
        let tail = get("two");
        let mut wrong = head.clone();
        wrong.session_id = "other".into();
        assert!(claim(&wrong).is_err());
        wrong = head.clone();
        wrong.turn_id = tail.turn_id.clone();
        assert!(claim(&wrong).is_err());
        assert!(claim(&tail).is_err());
        assert!(pin.claim_queued_turn(&store, &head, || false).is_err());
        assert_eq!(get("one"), head);
        assert!(store.parked_run("one").unwrap().is_none());
        claim(&head).unwrap();
        assert_eq!(get("two"), tail);
        assert_eq!(
            store.parked_run("one").unwrap().unwrap().payload,
            head.payload
        );
        assert!(claim(&head).is_err());
        assert!(claim(&tail).is_err());
    }

    #[test]
    fn older_links_stay_selectable_and_archived_links_can_only_be_unlinked() {
        let store = SqliteStore::memory().unwrap();
        let bob = provision(&store, "bob").unwrap();
        let alice = provision(&store, "alice").unwrap();
        let owner = || Binding {
            row: bob.clone(),
            subject: "bob".into(),
        };
        store
            .write(|db| {
                db.execute(
                    "INSERT INTO project(id,owner_id,name,root,created_at)
              VALUES ('mine',?1,'Personal','/bob',1)",
                    [&bob],
                )?;
                Ok(())
            })
            .unwrap();
        let create = || {
            owner()
                .create_personal(&store, "mine", "/bob", || true)
                .unwrap()
        };
        let old = create();
        let retired = create();
        for _ in 0..100 {
            create();
        }
        store
            .write(|db| {
                db.execute("UPDATE session_soul SET created_at=1 WHERE id=?1", [&old])?;
                db.execute(
                    "UPDATE session_soul SET archived_at=42 WHERE id=?1",
                    [&retired],
                )?;
                Ok(())
            })
            .unwrap();
        let recent = owner().personal_choices(&store, "mine", "/bob").unwrap();
        assert_eq!(recent.len(), 100);
        assert!(recent.iter().all(|(id, _)| id != &old));
        let linked = [old.clone(), retired.clone(), recent[0].0.clone()];
        let choices = owner()
            .personal_link_choices(&store, "mine", "/bob", &linked)
            .unwrap();
        assert_eq!(&choices[..100], recent.as_slice());
        assert_eq!(&choices[100..], &[(old, None)]);
        assert!(
            owner()
                .personal_link_choices(&store, "mine", "/bob", &vec![retired.clone(); 101])
                .is_err()
        );
        let other = Binding {
            row: alice,
            subject: "alice".into(),
        };
        assert!(
            other
                .personal_link_choices(&store, "mine", "/bob", &linked)
                .unwrap()
                .is_empty()
        );
        assert!(
            owner()
                .personal_title(&store, "mine", "/bob", &retired)
                .is_err()
        );
        let group = |owner, root| SessionStorePins {
            store: &store,
            sessions: vec![CouncilPin {
                owner,
                id: &retired,
                project: Some(CouncilProject::Personal(PersonalPin {
                    project: "mine",
                    root,
                })),
            }],
        };
        let groups = [group(owner(), "/bob")];
        let ids = [retired.as_str()];
        assert!(with_pinned::<()>(&groups, || panic!("archived read")).is_err());
        assert!(with_pinned_unlink::<()>(&groups, &[], || panic!("unlisted")).is_err());
        assert!(
            with_pinned_unlink::<()>(&[group(other, "/bob")], &ids, || panic!("wrong owner"))
                .is_err()
        );
        assert!(
            with_pinned_unlink::<()>(&[group(owner(), "/alice")], &ids, || panic!("wrong root"))
                .is_err()
        );
        let author_store = SqliteStore::memory().unwrap();
        let author = || SessionStorePins {
            store: &author_store,
            sessions: vec![],
        };
        assert!(
            with_pinned_unlink::<()>(&[group(owner(), "/bob"), author()], &ids, || panic!(
                "wrong group"
            ))
            .is_err()
        );
        with_pinned_unlink::<()>(&[author(), group(owner(), "/bob")], &ids, || Ok(())).unwrap();
        assert!(with_pinned::<()>(&groups, || panic!("archived read after unlink")).is_err());
    }

    #[test]
    fn busy_recipient_releases_all_writers_without_delivery_or_retry() {
        let first = crate::private::tests::Directory::new();
        let second = crate::private::tests::Directory::new();
        let sender = SqliteStore::open(&first.0).unwrap();
        let reader = SqliteStore::open(&second.0).unwrap();
        let setup = |store: &SqliteStore, name: &str| {
            let owner = Binding {
                row: provision(store, name).unwrap(),
                subject: name.to_owned(),
            };
            let id = owner
                .create(
                    store,
                    &NewSession {
                        root: "/private".into(),
                        ..Default::default()
                    },
                )
                .unwrap();
            (owner, id)
        };
        let (alice, from) = setup(&sender, "alice");
        let (bob, to) = setup(&reader, "bob");
        let groups = [
            SessionStorePins {
                store: &sender,
                sessions: vec![CouncilPin {
                    owner: alice,
                    id: &from,
                    project: None,
                }],
            },
            SessionStorePins {
                store: &reader,
                sessions: vec![CouncilPin {
                    owner: bob,
                    id: &to,
                    project: None,
                }],
            },
        ];
        let connections = [&sender, &reader].map(|store| {
            let db = Connection::open(store.path().unwrap()).unwrap();
            db.busy_timeout(std::time::Duration::ZERO).unwrap();
            db
        });
        let reserve = |i: usize| connections[i].execute_batch("BEGIN IMMEDIATE");
        let release = |i: usize| connections[i].execute_batch("ROLLBACK").unwrap();
        let deliveries = std::cell::Cell::new(0);
        let deliver = || {
            with_pinned(&groups, || {
                deliveries.set(deliveries.get() + 1);
                for i in 0..2 {
                    assert_eq!(
                        reserve(i).unwrap_err().sqlite_error_code(),
                        Some(rusqlite::ErrorCode::DatabaseBusy)
                    );
                }
                Ok(())
            })
        };
        reserve(1).unwrap();
        assert!(deliver().is_err());
        assert_eq!(deliveries.get(), 0);
        reserve(0).unwrap();
        release(0);
        release(1);
        deliver().unwrap();
        assert_eq!(deliveries.get(), 1);
        for i in 0..2 {
            reserve(i).unwrap();
            release(i);
        }
    }

    #[test]
    fn pinned_session_cannot_be_deleted_by_another_connection() {
        let dir = crate::private::tests::Directory::new();
        let store = SqliteStore::open(&dir.0).unwrap();
        let binding = Binding {
            row: provision(&store, "owner").unwrap(),
            subject: "owner".into(),
        };
        let id = binding
            .create(
                &store,
                &NewSession {
                    root: "/private".into(),
                    ..Default::default()
                },
            )
            .unwrap();
        let other = Connection::open(store.path().unwrap()).unwrap();
        other.busy_timeout(std::time::Duration::ZERO).unwrap();
        let delete = || other.execute("DELETE FROM session_soul WHERE id=?1", [&id]);
        let pins = [SessionStorePins {
            store: &store,
            sessions: vec![CouncilPin {
                owner: binding,
                id: &id,
                project: None,
            }],
        }];
        with_pinned(&pins, || {
            assert_eq!(
                delete().unwrap_err().sqlite_error_code(),
                Some(rusqlite::ErrorCode::DatabaseBusy)
            );
            Ok(())
        })
        .unwrap();
        assert_eq!(delete().unwrap(), 1);
        assert!(
            with_pinned(&pins, || -> vis_store::Result<()> {
                panic!("deleted session")
            })
            .is_err()
        );
    }
}
