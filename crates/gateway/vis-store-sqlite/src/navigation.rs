use crate::columns::{Cells, Columns, Select, columns, select};
use crate::sql::{self, READ_MARKS, SPACE_MEMBERS};
use crate::types::*;
use crate::{Error, Result, SqliteStore, new_id, now_ms, one, rows};
use rusqlite::{Connection, params};
use std::collections::{BTreeMap, BTreeSet};

const PROJECT: Columns<ProjectRecord> = columns!(ProjectRecord {
    id: "p.id",
    owner_id: "p.owner_id",
    name: "p.name",
    color: "p.color",
    position: "p.position",
    created_at: "p.created_at",
    archived_at: "p.archived_at",
    root: "p.root",
    session_count: "(SELECT count(*) FROM session_soul s WHERE s.project_id=p.id)",
});
const PROJECT_BY_ID: Select<ProjectRecord> = select!(PROJECT, "FROM project p WHERE p.id=?1");
const PROJECT_LIST: Select<ProjectRecord> = select!(
    PROJECT,
    "FROM project p WHERE p.owner_id=coalesce(?1,'local') AND (?2 IS NULL OR (p.archived_at IS NOT NULL)=?2)
     ORDER BY p.position,p.created_at"
);
const PROJECT_OF_ROOT: Select<ProjectRecord> = select!(
    PROJECT,
    "FROM project p WHERE p.owner_id=coalesce(?1,'local') AND p.root=?2"
);

const SPACE: Columns<Space> = columns!(Space {
    id: "g.id",
    owner_id: "g.owner_id",
    name: "g.name",
    color: "g.color" => space_color,
    active_at: "max(g.created_at,coalesce((SELECT max(coalesce(t.created_at,s.created_at)) FROM space_member m
        JOIN session_soul s ON s.id=m.session_id
        LEFT JOIN session_state st ON st.session_soul_id=s.id
        LEFT JOIN session_turn_soul t ON t.session_state_id=st.id WHERE m.space_id=g.id),0))",
    created_at: "g.created_at",
    archived_at: "g.archived_at",
    session_count: "(SELECT count(*) FROM space_member m WHERE m.space_id=g.id)",
});
const SPACE_BY_ID: Select<Space> = select!(SPACE, "FROM space g WHERE g.id=?1");
const SPACE_LIST: Select<Space> = select!(
    SPACE,
    "FROM space g WHERE (?1 IS NULL OR g.owner_id=?1) AND (?2 IS NULL OR (g.archived_at IS NOT NULL)=?2)
     ORDER BY lower(g.name),g.name,g.created_at,g.id"
);

/// A colour that no client knows shows as slate.
fn space_color(cells: &mut Cells<'_>) -> rusqlite::Result<SpaceColor> {
    let color = cells.text()?.and_then(SpaceColor::from_wire);
    Ok(color.unwrap_or(SpaceColor::Slate))
}

fn valid<'a>(v: &'a str, error: &'static str) -> Result<&'a str> {
    if v.trim().is_empty() {
        Err(Error::Invalid(error))
    } else {
        Ok(v)
    }
}

fn check_project_owner(db: &Connection, sid: &str, pid: &str) -> Result<()> {
    let mismatch = db.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_soul s JOIN project p ON p.id=?2
         WHERE s.id=?1 AND p.owner_id<>coalesce(s.owner_id,'local'))",
        params![sid, pid],
        |row| row.get::<_, bool>(0),
    )?;
    if mismatch {
        return Err(Error::Invalid("Session and project owners differ."));
    }
    Ok(())
}

pub(crate) fn assign_project(db: &Connection, sid: &str, pid: Option<&str>) -> Result<()> {
    if let Some(pid) = pid {
        check_project_owner(db, sid, pid)?;
    }
    // A member stays in an open project with the folder of the session.
    let is_closed = db.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_soul s WHERE s.id=?1 AND coalesce(s.owner_id,'local')<>'local'
         AND NOT EXISTS(SELECT 1 FROM project p WHERE p.id=?2 AND p.archived_at IS NULL AND p.root=(
            SELECT r.root FROM session_state st JOIN session_root r ON r.id=st.root_id
            WHERE st.session_soul_id=s.id ORDER BY st.version DESC LIMIT 1)))",
        params![sid, pid],
        |row| row.get::<_, bool>(0),
    )?;
    if is_closed {
        return Err(Error::Invalid("A member session stays in its project."));
    }
    db.execute("UPDATE session_soul SET project_position=CASE WHEN ?2 IS NULL THEN 0 WHEN ?2=project_id THEN project_position
         ELSE (SELECT coalesce(max(project_position)+1,0) FROM session_soul WHERE project_id=?2) END,
        project_id=?2 WHERE id=?1",params![sid,pid])?;
    Ok(())
}

/// A Space and its sessions have the same owner. The project of the session stays.
pub(crate) fn add_to_group(db: &Connection, id: &str, sid: &str) -> Result<bool> {
    let same = one(
        db,
        "SELECT g.owner_id=coalesce(s.owner_id,'local') FROM space g, session_soul s
         WHERE g.id=?1 AND s.id=?2",
        params![id, sid],
        |r| r.get::<_, bool>(0),
    )?;
    if same != Some(true) {
        return Err(Error::Invalid("Session and Space owners differ."));
    }
    Ok(db.execute(
        "INSERT INTO space_member(space_id,session_id,added_at) VALUES(?1,?2,?3)
         ON CONFLICT DO NOTHING",
        params![id, sid, now_ms()],
    )? != 0)
}

#[cfg(feature = "authority")]
impl SqliteStore {
    // Take the tree writer before SQLite. Assignment, even if later restored,
    // invalidates routes and readers for the project and any moved roots.
    fn invalidate_project(&self, db: &Connection, id: &str, reassigned: bool) -> Result<()> {
        let sessions = rows(
            db,
            "SELECT id FROM session_soul WHERE project_id=?1 UNION SELECT st.session_soul_id FROM session_state st JOIN session_root r ON r.id=st.root_id JOIN project p ON p.root=r.root WHERE p.id=?1",
            [id],
            |row| row.get::<_, String>(0),
        )?;
        for sid in sessions {
            if reassigned {
                self.invalidate_assignment(&sid)?;
            }
            let gate = self.session_gate(&sid)?;
            drop(crate::handoff::changing(&gate)?);
        }
        Ok(())
    }
    /// Seed only the local owner's navigation. A later rename or deletion is final.
    pub fn seed_owner_personal(
        &self,
        root: &str,
        prepare: impl FnOnce(&[String]) -> bool,
    ) -> vis_store::Result<()> {
        self.write_durable(|db| {
            let conflict: bool = db.query_row(
                "SELECT EXISTS(SELECT 1 FROM project WHERE owner_id='local' AND (name='Personal' OR root=?1))
                 OR EXISTS(SELECT 1 FROM space WHERE owner_id='local' AND name='Personal')",
                [root], |r| r.get(0))?;
            if conflict {
                // The host marker can be lost after this transaction commits. Never
                // repair partial or conflicting navigation by adopting another root.
                let complete: bool = db.query_row(
                    "SELECT (SELECT count(*) FROM project WHERE owner_id='local' AND (name='Personal' OR root=?1))=1
                     AND EXISTS(SELECT 1 FROM project WHERE owner_id='local' AND name='Personal' AND root=?1)
                     AND (SELECT count(*) FROM space WHERE owner_id='local' AND name='Personal')=1",
                    [root], |r| r.get(0))?;
                if !complete { return Err(Error::Invalid("Personal already exists.")); }
            }
            // Revalidate the directory and every other project even on a retry.
            let roots = db.prepare("SELECT root FROM project WHERE root IS NOT NULL
                AND NOT (owner_id='local' AND name='Personal' AND root=?1)")?
                .query_map([root], |row| row.get::<_,String>(0))?.collect::<rusqlite::Result<Vec<_>>>()?;
            if !prepare(&roots) { return Err(Error::Invalid("Unavailable owner project directory.")); }
            if conflict { return Ok(()); }
            db.execute(sql::CREATE_PROJECT,params![new_id(db)?,"local","Personal",Option::<String>::None,root,now_ms()])?;
            db.execute("INSERT INTO space(id,owner_id,name,color,created_at) VALUES(?1,'local','Personal',?2,?3)",params![new_id(db)?,SpaceColor::Slate.wire(),now_ms()])?;
            Ok(())
        })
    }
}

impl NavigationStore for SqliteStore {
    fn project_get(&self, id: &str) -> vis_store::Result<Option<ProjectRecord>> {
        self.read(|db| PROJECT_BY_ID.one(db, [id]))
    }

    fn project_list(
        &self,
        owner: Option<&str>,
        archive: ArchiveFilter,
    ) -> vis_store::Result<Vec<ProjectRecord>> {
        self.read(|db| PROJECT_LIST.all(db, params![owner, archive.condition()]))
    }

    fn project_get_by_root(
        &self,
        owner: Option<&str>,
        root: &str,
    ) -> vis_store::Result<Option<ProjectRecord>> {
        if root.trim().is_empty() {
            return Ok(None);
        }
        self.read(|db| PROJECT_OF_ROOT.one(db, params![owner, root]))
    }

    fn project_create(&self, input: &NewProject) -> vis_store::Result<ProjectRecord> {
        valid(&input.name, "persistance/invalid-project-name")?;
        let root = input.root.as_deref().filter(|s| !s.trim().is_empty());
        self.write(|db| {
            let id = new_id(db)?;
            db.execute(
                sql::CREATE_PROJECT,
                params![id, input.owner_id, input.name, input.color, root, now_ms()],
            )?;
            PROJECT_BY_ID
                .one(db, [id])?
                .ok_or(Error::Invalid("Missing new project."))
        })
    }

    fn project_update(
        &self,
        id: &str,
        input: &ProjectPatch,
    ) -> vis_store::Result<Option<ProjectRecord>> {
        if let Some(name) = &input.name {
            valid(name, "persistance/invalid-project-name")?;
        }
        if input.name.is_none()
            && input.color.is_none()
            && input.position.is_none()
            && input.archived.is_none()
            && input.root.is_none()
        {
            return Ok(None);
        }
        #[cfg(feature = "authority")]
        let _tree = self.session_tree()?.write().map_err(|_| Error::Closed)?;
        self.write(|db| {
            let Some(before)=PROJECT_BY_ID.one(db,[id])? else {return Ok(None)};
            #[cfg(feature="authority")]
            self.invalidate_project(db,id,input.archived.is_some_and(|a| a != before.archived_at.is_some()) || input.root.is_some() && input.root != before.root)?;
            // The host chooses the folder of a member, and no patch can change it.
            if before.owner_id!="local" && input.root.is_some() && input.root!=before.root {
                return Err(Error::Invalid("The folder of a member project stays."));
            }
            let now=now_ms();
            db.execute("UPDATE project SET name=coalesce(?2,name),color=CASE WHEN ?3 THEN ?4 ELSE color END,
                position=coalesce(?5,position),archived_at=CASE WHEN ?6 IS NULL THEN archived_at WHEN ?6 THEN ?7 END,
                root=coalesce(?8,root) WHERE id=?1",
                params![id,input.name,input.color.is_some(),input.color.as_ref().and_then(Option::as_ref),input.position,input.archived,now,input.root])?;
            if let (Some(from),Some(to))=(&before.root,&input.root) && from!=to {
                db.execute("UPDATE session_root SET root=?2 WHERE root=?1 AND id NOT IN (SELECT st.root_id FROM session_soul s
                    JOIN session_state st ON st.session_soul_id=s.id
                    WHERE coalesce(s.owner_id,'local')<>'local' AND st.root_id IS NOT NULL)",params![from,to])?;
                db.execute("DELETE FROM automation WHERE owner_root=?2 AND (owner_extension,owner_key) IN (SELECT owner_extension,owner_key FROM automation WHERE owner_root=?1)",params![from,to])?;
                db.execute("UPDATE automation SET owner_root=?2, definition=json_set(definition,'$.target.root',?2),updated_at=max(?3,updated_at+1) WHERE owner_root=?1",params![from,to,now])?;
            }
            PROJECT_BY_ID.one(db,[id])
        })
    }

    fn project_delete(&self, id: &str) -> vis_store::Result<bool> {
        #[cfg(feature = "authority")]
        let _tree = self.session_tree()?.write().map_err(|_| Error::Closed)?;
        self.write(|db| {
            let project = PROJECT_BY_ID.one(db, [id])?;
            #[cfg(feature = "authority")]
            self.invalidate_project(db, id, true)?;
            let n = db.execute("DELETE FROM project WHERE id=?1", [id])?;
            if let Some(root) = project.and_then(|p| p.root) {
                db.execute("DELETE FROM automation WHERE owner_root=?1", [root])?;
            }
            Ok(n != 0)
        })
    }

    fn session_set_project(&self, sid: &str, pid: Option<&str>) -> vis_store::Result<String> {
        #[cfg(feature = "authority")]
        let _tree = self.session_tree()?.write().map_err(|_| Error::Closed)?;
        #[cfg(feature = "authority")]
        {
            let gate = self.session_gate(sid)?;
            drop(crate::handoff::changing(&gate)?);
        }
        self.write(|db| {
            #[cfg(feature = "authority")]
            let changed = db.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_soul WHERE id=?1 AND project_id IS NOT ?2)",
                params![sid, pid],
                |r| r.get::<_, bool>(0),
            )?;
            assign_project(db, sid, pid)?;
            #[cfg(feature = "authority")]
            if changed {
                self.invalidate_assignment(sid)?;
            }
            Ok(sid.into())
        })
    }

    fn project_reorder_sessions(
        &self,
        pid: &str,
        ids: &[String],
        adopt: bool,
    ) -> vis_store::Result<usize> {
        #[cfg(feature = "authority")]
        let _tree = self.session_tree()?.write().map_err(|_| Error::Closed)?;
        self.write(|db| {
            if adopt {
                #[cfg(feature="authority")]
                for id in ids{let gate=self.session_gate(id)?;drop(crate::handoff::changing(&gate)?);}
                for id in ids {
                    db.execute("UPDATE session_soul SET project_id=?1,project_position=(SELECT coalesce(max(project_position)+1,0)
                        FROM session_soul WHERE project_id=?1) WHERE id=?2 AND project_id IS NULL
                        AND (coalesce(owner_id,'local')='local' OR NOT EXISTS(SELECT 1 FROM project WHERE id=?1))
                        AND NOT EXISTS(SELECT 1 FROM project p WHERE p.id=?1
                            AND p.owner_id<>coalesce(session_soul.owner_id,'local'))",params![pid,id])?;
                    #[cfg(feature="authority")]
                    if db.changes() != 0 { self.invalidate_assignment(id)?; }
                }
            }
            let members=rows(db,"SELECT id FROM session_soul WHERE project_id=?1 ORDER BY project_position,created_at DESC",[pid],|r|r.get::<_,String>(0))?;
            let member_set=members.iter().collect::<BTreeSet<_>>();
            let mut seen=BTreeSet::new();
            let ordered=ids.iter().filter(|id|member_set.contains(id)).chain(members.iter()).filter(|id|seen.insert(*id)).collect::<Vec<_>>();
            for (position,id) in ordered.iter().enumerate() {
                db.execute("UPDATE session_soul SET project_position=-?2-1 WHERE id=?1",params![id,position])?;
            }
            for (position,id) in ordered.iter().enumerate() {
                db.execute("UPDATE session_soul SET project_position=?2 WHERE id=?1",params![id,position])?;
            }
            Ok(ordered.len())
        })
    }

    fn space_get(&self, id: &str) -> vis_store::Result<Option<Space>> {
        self.read(|db| SPACE_BY_ID.one(db, [id]))
    }

    fn space_list(
        &self,
        owner: Option<&str>,
        archive: ArchiveFilter,
    ) -> vis_store::Result<Vec<Space>> {
        self.read(|db| SPACE_LIST.all(db, params![owner, archive.condition()]))
    }

    fn space_create(
        &self,
        owner: Option<&str>,
        name: &str,
        color: Option<SpaceColor>,
    ) -> vis_store::Result<Space> {
        let name = valid(name, "persistance/invalid-group-name")?.trim();
        let color = color.unwrap_or(SpaceColor::Slate).wire();
        self.write(|db| {
            let id=new_id(db)?;
            db.execute("INSERT INTO space(id,owner_id,name,color,created_at) VALUES(?1,coalesce(?2,'local'),?3,?4,?5)",params![id,owner,name,color,now_ms()])?;
            SPACE_BY_ID.one(db,[id])?.ok_or(Error::Invalid("Missing new group."))
        })
    }

    fn space_update(&self, id: &str, input: &SpacePatch) -> vis_store::Result<Option<Space>> {
        if input == &SpacePatch::default() {
            return Ok(None);
        }
        let name = input
            .name
            .as_deref()
            .map(|n| valid(n, "persistance/invalid-group-name"))
            .transpose()?
            .map(str::trim);
        let color = input.color.map(SpaceColor::wire);
        #[cfg(feature = "authority")]
        let gate = input.archived.map(|_| self.space_gate(id)).transpose()?;
        #[cfg(feature = "authority")]
        let mut pin = gate.as_ref().map(|gate| gate.pin()).transpose()?;
        self.write(|db| {
            #[cfg(feature = "authority")]
            let changes_archive = match input.archived {
                Some(archived) => db.query_row(
                    "SELECT EXISTS(SELECT 1 FROM space WHERE id=?1 AND (archived_at IS NOT NULL)<>?2)",
                    params![id, archived],
                    |row| row.get::<_, bool>(0),
                )?,
                None => false,
            };
            db.execute(
                "UPDATE space SET name=coalesce(?2,name),color=coalesce(?3,color),
                archived_at=CASE WHEN ?4 IS NULL THEN archived_at WHEN ?4 THEN coalesce(archived_at,?5) END
                WHERE id=?1",
                params![id, name, color, input.archived, now_ms()],
            )?;
            #[cfg(feature = "authority")]
            if changes_archive && let Some(pin) = &mut pin {
                pin.retire();
            }
            SPACE_BY_ID.one(db, [id])
        })
    }

    fn space_delete(&self, id: &str) -> vis_store::Result<bool> {
        #[cfg(feature = "authority")]
        let gate = self.space_gate(id)?;
        #[cfg(feature = "authority")]
        let mut pin = gate.pin()?;
        self.write(|db| {
            let deleted = db.execute("DELETE FROM space WHERE id=?1", [id])? != 0;
            #[cfg(feature = "authority")]
            if deleted {
                pin.retire();
            }
            Ok(deleted)
        })
    }

    fn space_add_session(&self, id: &str, sid: &str) -> vis_store::Result<bool> {
        #[cfg(feature = "authority")]
        let _tree = self
            .session_tree()?
            .read()
            .map_err(|_| crate::Error::Closed)?;
        #[cfg(feature = "authority")]
        let gate = self.session_gate(sid)?;
        #[cfg(feature = "authority")]
        let _change = crate::handoff::changing(&gate)?;
        self.write(|db| add_to_group(db, id, sid))
    }

    fn space_remove_session(&self, id: &str, sid: &str) -> vis_store::Result<bool> {
        #[cfg(feature = "authority")]
        let _tree = self
            .session_tree()?
            .read()
            .map_err(|_| crate::Error::Closed)?;
        #[cfg(feature = "authority")]
        let gate = self.session_gate(sid)?;
        #[cfg(feature = "authority")]
        let _change = crate::handoff::changing(&gate)?;
        self.write(|db| {
            Ok(db.execute(
                "DELETE FROM space_member WHERE space_id=?1 AND session_id=?2",
                params![id, sid],
            )? != 0)
        })
    }

    fn space_session_ids(&self, id: &str) -> vis_store::Result<Vec<String>> {
        self.read(|db| rows(db, SPACE_MEMBERS, [id], |r| r.get(0)))
    }

    fn sessions_at_root(&self, root: &str) -> vis_store::Result<Vec<String>> {
        self.read(|db| rows(db,
            "SELECT s.id FROM session_soul s JOIN session_state st ON st.id=(
             SELECT id FROM session_state WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
             JOIN session_root r ON r.id=st.root_id WHERE r.root=?1 AND coalesce(s.owner_id,'local')='local'",
            [root], |r| r.get(0)))
    }

    fn project_session_ids(&self, id: &str) -> vis_store::Result<Vec<String>> {
        self.read(|db| {
            rows(
                db,
                "SELECT id FROM session_soul WHERE project_id=?1 ORDER BY project_position",
                [id],
                |r| r.get(0),
            )
        })
    }

    fn session_read_marks(&self, reader: &str) -> vis_store::Result<BTreeMap<String, i64>> {
        if reader.trim().is_empty() {
            return Ok(BTreeMap::new());
        }
        self.read(|db| {
            Ok(
                rows(db, READ_MARKS, [reader], |r| Ok((r.get(0)?, r.get(1)?)))?
                    .into_iter()
                    .collect(),
            )
        })
    }

    fn session_seed_read_marks(
        &self,
        reader: &str,
        marks: &BTreeMap<String, i64>,
    ) -> vis_store::Result<Vec<String>> {
        if reader.trim().is_empty() || marks.is_empty() {
            return Ok(Vec::new());
        }
        self.write(|db| {
            let now=now_ms();let mut ids=Vec::new();
            for (id,seen) in marks {
                let inserted=db.execute("INSERT INTO session_read_mark VALUES(?1,?2,?3,?4) ON CONFLICT(reader_id,session_id) DO NOTHING",params![reader,id,(*seen).max(0),now])?;
                if inserted!=0 {ids.push(id.clone());}
            }
            Ok(ids)
        })
    }

    fn session_mark_read(
        &self,
        reader: &str,
        id: &str,
        seen: i64,
    ) -> vis_store::Result<Option<i64>> {
        if reader.trim().is_empty() {
            return Ok(None);
        }
        self.write(|db| one(db,"INSERT INTO session_read_mark VALUES(?1,?2,?3,?4) ON CONFLICT(reader_id,session_id)
            DO UPDATE SET seen_answers=max(seen_answers,excluded.seen_answers),seen_at=excluded.seen_at RETURNING seen_answers",params![reader,id,seen.max(0),now_ms()],|r|r.get(0)))
    }
}

#[cfg(all(test, feature = "authority"))]
mod tests {
    use super::*;
    use crate::handoff::SpaceLease;

    #[test]
    fn cosmetic_space_patch_preserves_the_live_lease() {
        let db = SqliteStore::memory().unwrap();
        let id = db.space_create(None, "Room", None).unwrap().id;
        let lease = SpaceLease::capture(&db, &id).unwrap();

        let space = db
            .space_update(
                &id,
                &SpacePatch {
                    color: Some(SpaceColor::Blue),
                    ..SpacePatch::default()
                },
            )
            .unwrap()
            .unwrap();

        assert_eq!(space.color, SpaceColor::Blue);
        assert!(lease.pin().is_ok());
    }

    #[test]
    fn only_space_archive_transitions_retire_leases() {
        let db = SqliteStore::memory().unwrap();
        let id = db.space_create(None, "Room", None).unwrap().id;
        let set_archived = |archived| {
            db.space_update(
                &id,
                &SpacePatch {
                    archived: Some(archived),
                    ..SpacePatch::default()
                },
            )
            .unwrap()
            .unwrap()
        };

        let active = SpaceLease::capture(&db, &id).unwrap();
        assert_eq!(set_archived(false).archived_at, None);
        assert!(active.pin().is_ok());

        let archived_at = set_archived(true).archived_at;
        assert!(archived_at.is_some());
        assert!(active.retired());
        let archived = SpaceLease::capture(&db, &id).unwrap();
        assert_eq!(set_archived(true).archived_at, archived_at);
        assert!(archived.pin().is_ok());

        assert_eq!(set_archived(false).archived_at, None);
        assert!(archived.retired());
        let restored = SpaceLease::capture(&db, &id).unwrap();
        assert!(db.space_delete(&id).unwrap());
        assert!(restored.retired());
        let deleted = SpaceLease::capture(&db, &id).unwrap();
        assert!(!db.space_delete(&id).unwrap());
        assert!(deleted.pin().is_ok());
    }
}
