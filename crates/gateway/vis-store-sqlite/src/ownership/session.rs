//! Private sessions. Never resolve a legacy row by name.
pub mod browse;
pub mod settings;
use crate::{
    Error, SqliteStore, new_id, now_ms,
    sessions::get_session,
    sql::{CREATE_SOUL, CREATE_STATE},
};
use rusqlite::{Connection, params};
use vis_store::{NewSession, Session};

#[derive(Debug, PartialEq, Eq, serde::Serialize)]
pub struct HistoryMessage {
    pub turn_id: String,
    pub question: String,
    pub answer: Option<String>,
}

fn final_answer(content: &str) -> Option<String> {
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Prose {
        id: String,
        r#type: String,
        markdown: String,
    }

    let [part]: [Prose; 1] = serde_json::from_str(content).ok()?;
    (part.id == "answer" && part.r#type == "prose" && !part.markdown.trim().is_empty())
        .then(|| part.markdown.chars().take(4096).collect())
}

/// The host pins the returned random row ID to the verified subject outside
/// the session DB. Never discover a binding by scanning existing owner names.
pub fn provision(store: &SqliteStore, subject: &str) -> vis_store::Result<String> {
    store.write(|db| {
        let id = new_id(db)?;
        db.execute(
            "INSERT INTO owner(id,name,created_at) VALUES(?1,?2,?3)",
            params![id, subject, now_ms()],
        )?;
        Ok(id)
    })
}

/// Host-pinned row and independently derived gateway/human label.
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
    pub fn verify(&self, store: &SqliteStore) -> vis_store::Result<()> {
        store.read(|db| self.check(db))
    }
    fn check(&self, db: &Connection) -> crate::Result<()> {
        if !vis_codec::id::is_uuid(&self.row)
            || !db.query_row(
                "SELECT EXISTS(SELECT 1 FROM owner WHERE id=?1 AND name=?2 AND created_at>0)",
                params![self.row, self.subject],
                |r| r.get::<_, bool>(0),
            )?
        {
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

    /// Recheck ownership under the writer lock. No retry may repeat a provider call.
    pub fn with_active_session<T>(
        &self,
        store: &SqliteStore,
        id: &str,
        current: impl FnOnce() -> bool,
        operation: impl FnOnce() -> vis_store::Result<T>,
    ) -> vis_store::Result<T> {
        store
            .try_write_maintenance(|db| {
                self.require_active(db, id)?;
                if !current() {
                    return Err(Error::Invalid("expired session request"));
                }
                Ok(operation())
            })?
            .ok_or(Error::Invalid("session writer unavailable"))?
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

    /// The host has authorized this exact route. Account selection stays with the gateway.
    pub fn select_model(
        &self,
        store: &SqliteStore,
        id: &str,
        provider: &str,
        model: &str,
        current: impl Fn() -> bool,
    ) -> vis_store::Result<()> {
        store.write_session_metadata(id, |db| {
            self.require_active(db, id)?;
            if !current() {
                return Err(Error::Invalid("expired session request"));
            }
            db.execute(
                "UPDATE session_soul SET llm_pref_provider=?2,llm_pref_model=?3,llm_pref_at=?4,llm_pref_account=NULL WHERE id=?1",
                params![id, provider, model, now_ms()],
            )?;
            Ok(())
        })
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
            let mut messages = crate::rows(
                db,
                "SELECT q.id, substr(coalesce(q.display_request,q.user_request),1,4096),
                        CASE WHEN ts.status='done' AND length(cast(ts.content_json AS blob))<=262144
                             THEN ts.content_json END
                 FROM session_turn_soul q
                 LEFT JOIN session_turn_state ts ON ts.id=(SELECT id FROM session_turn_state
                    WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)
                 WHERE q.session_state_id=(SELECT id FROM session_state
                    WHERE session_soul_id=?1 ORDER BY version DESC LIMIT 1)
                   AND q.request_kind='user' AND q.council_entry_id IS NULL
                   AND coalesce(q.display_request,q.user_request) IS NOT NULL
                 ORDER BY q.position DESC LIMIT 20",
                [id],
                |row| {
                    Ok(HistoryMessage {
                        turn_id: row.get(0)?,
                        question: row.get(1)?,
                        answer: row
                            .get::<_, Option<String>>(2)?
                            .as_deref()
                            .and_then(final_answer),
                    })
                },
            )?;
            messages.reverse();
            Ok((title, messages))
        })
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

    fn project_in(
        &self,
        db: &Connection,
        project: CouncilProject<'_>,
        id: &str,
        include_archived: bool,
    ) -> crate::Result<(Option<String>, bool)> {
        self.check(db)?;
        let (project, root, personal) = match project {
            CouncilProject::Personal(pin) => (pin.project, pin.root, true),
            CouncilProject::Owned { project, root } => (project, root, false),
        };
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
                params![self.row, project, root,serde_json::to_string(linked)?],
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
                   AND s.forked_from_session_id IS NULL AND s.group_id IS NULL
                   AND s.imported_from IS NULL AND s.external_id IS NULL AND s.claimed_at IS NOT NULL";

    /// Check the owner and load the session in the same read transaction.
    pub fn resume(&self, store: &SqliteStore, id: &str) -> vis_store::Result<Option<Session>> {
        store.read(|db| self.resume_in(db, id))
    }

    fn resume_in(&self, db: &Connection, id: &str) -> crate::Result<Option<Session>> {
        self.check(db)?;
        if !db.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_soul WHERE id=?1 AND owner_id=?2
                AND parent_state_id IS NULL AND forked_from_session_id IS NULL
                AND project_id IS NULL AND group_id IS NULL AND imported_from IS NULL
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
        if let Some(personal) = self.personal {
            self.owner
                .project_in(db, CouncilProject::Personal(personal), self.id, false)?;
        } else {
            self.owner.require_active(db, self.id)?;
        }

        Ok(())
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
    Owned { project: &'a str, root: &'a str },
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

/// Sessions checked and reserved for one operation.
pub struct Pinned<'a, 'tx> {
    groups: &'a [SessionStorePins<'a>],
    held: &'a crate::connection::Held<'tx>,
}

impl std::fmt::Debug for Pinned<'_, '_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Pinned(..)")
    }
}

impl Pinned<'_, '_> {
    fn index(&self, session: &str) -> vis_store::Result<usize> {
        self.groups
            .iter()
            .position(|group| {
                group
                    .sessions
                    .iter()
                    .any(|pin| pin.id == session && pin.project.is_some())
            })
            .ok_or(vis_store::Error::Invalid("session not pinned"))
    }

    /// Check before paid work. Saving checks again, since a turn may start meanwhile.
    pub fn require_idle(&self, session: &str) -> vis_store::Result<()> {
        let index = self.index(session)?;
        Ok(self
            .held
            .with(index, |db| crate::turns::require_idle(db, session))?)
    }

    /// Commit one finished question and answer to a pinned project session.
    /// The other reserved stores still roll back. One write per store.
    pub fn save_answer(
        &self,
        session: &str,
        question: &str,
        answer: &str,
    ) -> vis_store::Result<String> {
        let index = self.index(session)?;
        let tx = self
            .held
            .take(index)
            .ok_or(vis_store::Error::Invalid("session already written"))?;
        let save = || -> crate::Result<String> {
            crate::turns::require_idle(&tx, session)?;
            let turn = crate::turns::create_on(
                &tx,
                &vis_store::NewTurn {
                    session_id: session.into(),
                    user_request: Some(question.into()),
                    status: Some(vis_store::TurnStatus::Done),
                    ..Default::default()
                },
                now_ms(),
            )?;
            let content = crate::payload::pack(&serde_json::json!([
                {"id":"answer","type":"prose","markdown":answer}
            ]))?;
            tx.execute(
                "UPDATE session_turn_state SET content_json=?2 WHERE session_turn_soul_id=?1",
                params![turn, content],
            )?;
            Ok(turn)
        };
        let turn = save()?;
        tx.commit().map_err(Error::from)?;
        Ok(turn)
    }
}

/// Like [`with_pinned`], but the operation may save an answer under the same checks.
pub fn with_pinned_writer<T>(
    groups: &[SessionStorePins<'_>],
    operation: impl FnOnce(&Pinned<'_, '_>) -> vis_store::Result<T>,
) -> vis_store::Result<T> {
    hold_pinned(groups, &[], operation)
}

/// For unlinking only. Archived project sessions must be listed explicitly
/// and pinned in the final (reader) store. Never use this for data access.
pub fn with_pinned_unlink<T>(
    groups: &[SessionStorePins<'_>],
    retired: &[&str],
    operation: impl FnOnce() -> vis_store::Result<T>,
) -> vis_store::Result<T> {
    hold_pinned(groups, retired, |_| operation())
}

fn hold_pinned<T>(
    groups: &[SessionStorePins<'_>],
    retired: &[&str],
    operation: impl FnOnce(&Pinned<'_, '_>) -> vis_store::Result<T>,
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
        |held| operation(&Pinned { groups, held }),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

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
        use vis_store::{NewTurn, RequestKind, SessionStore, TurnStatus, TurnStore};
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
        for invalid in [
            "not JSON",
            r#"[{"type":"prose","id":"draft","markdown":"internal"}]"#,
            r#"[{"type":"tool","id":"answer","markdown":"code"}]"#,
            r#"[{"type":"prose","id":"answer","markdown":"internal","reasoning":true}]"#,
            r#"[{"type":"prose","id":"answer","markdown":"internal"},{"type":"tool"}]"#,
        ] {
            set_content(invalid);
            assert_eq!(history().unwrap().1[18].answer, None);
        }
        let final_text =
            serde_json::json!([{"id":"answer","type":"prose","markdown":"ą".repeat(4097)}]);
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
                        payload: serde_json::json!({"input":"private"}),
                    }],
                    ..Default::default()
                },
            )
            .unwrap();
        assert_eq!(
            queued(&id, "/bob").unwrap().unwrap().payload["input"],
            "private"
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
                                payload: serde_json::json!({"input":input}),
                            })
                            .to_vec(),
                        hold: held.then_some(serde_json::json!(true)),
                        ..Default::default()
                    },
                )
                .unwrap()
        };
        let get = |key| pin.queued_turn(&store, key).unwrap().unwrap();
        let claim = |row: &vis_store::PendingTurn| pin.claim_queued_turn(&store, row, || true);
        store
            .replace_session_queue(
                &id,
                &QueueUpdate {
                    turns: vec![PendingTurnInput {
                        turn_id: "one".into(),
                        payload: serde_json::json!({"input":"private","format":1,"turn":{}}),
                    }],
                    ..Default::default()
                },
            )
            .unwrap();
        assert!(claim(&get("one")).is_err());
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
    fn expired_model_request_cannot_write_or_start() {
        let store = SqliteStore::memory().unwrap();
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
        binding
            .select_model(&store, &id, "first", "same", || true)
            .unwrap();
        assert!(
            binding
                .select_model(&store, &id, "other", "same", || false)
                .is_err()
        );
        let pref = binding
            .resume(&store, &id)
            .unwrap()
            .unwrap()
            .model_pref
            .unwrap();
        assert_eq!(pref.provider.as_deref(), Some("first"));
        assert!(
            binding
                .with_active_session::<()>(&store, &id, || false, || panic!("expired call started"))
                .is_err()
        );
        binding
            .with_active_session(&store, &id, || true, || Ok(()))
            .unwrap();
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
    fn saved_answer_survives_reopen_and_reaches_only_the_selected_session() {
        use vis_store::{NewTurn, TurnStatus, TurnStore};
        let first = crate::private::tests::Directory::new();
        let second = crate::private::tests::Directory::new();
        let bob_store = SqliteStore::open(&first.0).unwrap();
        let alice_store = SqliteStore::open(&second.0).unwrap();
        let setup = |store: &SqliteStore, name: &str| {
            let row = provision(store, name).unwrap();
            store
                .write(|db| {
                    db.execute(
                        "INSERT INTO project(id,owner_id,name,root,created_at) VALUES('home',?1,'Personal','/home',1)",
                        [&row],
                    )?;
                    Ok(())
                })
                .unwrap();
            row
        };
        let bob = setup(&bob_store, "bob");
        let alice = setup(&alice_store, "alice");
        let bind = |row: &str, subject: &str| Binding {
            row: row.into(),
            subject: subject.into(),
        };
        let create = |store: &SqliteStore, row: &str, name: &str| {
            bind(row, name)
                .create_personal(store, "home", "/home", || true)
                .unwrap()
        };
        let from = create(&bob_store, &bob, "bob");
        let chosen = create(&alice_store, &alice, "alice");
        let other = create(&alice_store, &alice, "alice");
        let personal = CouncilProject::Personal(PersonalPin {
            project: "home",
            root: "/home",
        });
        let pin = |row: &str, name: &str, id| CouncilPin {
            owner: bind(row, name),
            id,
            project: Some(personal),
        };
        let groups = [
            SessionStorePins {
                store: &bob_store,
                sessions: vec![pin(&bob, "bob", &from)],
            },
            SessionStorePins {
                store: &alice_store,
                sessions: vec![pin(&alice, "alice", &chosen), pin(&alice, "alice", &other)],
            },
        ];
        let read = |store: &SqliteStore, row: &str, name: &str, id: &str| {
            bind(row, name)
                .personal_history(store, "home", "/home", id)
                .unwrap()
                .1
        };
        let empty = || {
            read(&bob_store, &bob, "bob", &from).is_empty()
                && read(&alice_store, &alice, "alice", &other).is_empty()
        };

        // An unpinned session writes nothing.
        assert!(with_pinned_writer(&groups, |held| held.save_answer("unknown", "Q", "A")).is_err());
        // A running turn wins. The refused save rolls back.
        let running = alice_store
            .turn_create(&NewTurn {
                session_id: chosen.clone(),
                user_request: Some("busy".into()),
                status: Some(TurnStatus::Running),
                ..Default::default()
            })
            .unwrap();
        assert!(with_pinned_writer(&groups, |held| held.require_idle(&chosen)).is_err());
        with_pinned_writer(&groups, |held| held.require_idle(&other)).unwrap();
        assert!(with_pinned_writer(&groups, |held| held.save_answer(&chosen, "Q", "A")).is_err());
        assert_eq!(read(&alice_store, &alice, "alice", &chosen).len(), 1);
        alice_store
            .write(|db| {
                db.execute(
                    "UPDATE session_turn_state SET status='done' WHERE session_turn_soul_id=?1",
                    [&running],
                )?;
                Ok(())
            })
            .unwrap();

        let turn = with_pinned_writer(&groups, |held| {
            held.require_idle(&chosen)?;
            let turn = held.save_answer(&chosen, "Why 20%?", "42 is 7 more than 35.")?;
            // One answer per operation, so a replay under the same hold fails.
            assert!(held.save_answer(&chosen, "Again", "Again").is_err());
            Ok(turn)
        })
        .unwrap();
        assert!(empty());

        // A lost membership or link fails the check before any write.
        alice_store
            .write(|db| {
                db.execute("UPDATE project SET root='/moved'", [])?;
                Ok(())
            })
            .unwrap();
        assert!(with_pinned_writer::<()>(&groups, |_| panic!("stale session")).is_err());
        alice_store
            .write(|db| {
                db.execute("UPDATE project SET root='/home'", [])?;
                Ok(())
            })
            .unwrap();

        let reopened = Connection::open(alice_store.path().unwrap()).unwrap();
        let rows: i64 = reopened
            .query_row("SELECT count(*) FROM session_turn_soul", [], |row| {
                row.get(0)
            })
            .unwrap();
        assert_eq!(rows, 2);
        let history = read(&alice_store, &alice, "alice", &chosen);
        assert_eq!(history.len(), 2);
        assert_eq!(
            history[1],
            HistoryMessage {
                turn_id: turn,
                question: "Why 20%?".into(),
                answer: Some("42 is 7 more than 35.".into()),
            }
        );
        assert!(empty());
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
