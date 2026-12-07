use crate::sql::{self, GROUP_MEMBERS, READ_MARKS};
use crate::{Error, Result, SqliteStore, new_id, now_ms, one, rows};
use rusqlite::{Connection, Row, params};
use serde::{Deserialize, Deserializer, Serialize};
use std::collections::{BTreeMap, BTreeSet};

/// Read saved local project roots from an existing database without installing a schema.
pub fn known_project_roots(path: &std::path::Path) -> Result<Vec<String>> {
    if !path.try_exists()? {
        return Ok(vec![]);
    }
    let db = Connection::open_with_flags(path, rusqlite::OpenFlags::SQLITE_OPEN_READ_ONLY)?;
    db.busy_timeout(std::time::Duration::from_secs(1))?;
    rows(
        &db,
        "SELECT DISTINCT workspace_root FROM project \
         WHERE owner_id = 'local' AND workspace_root IS NOT NULL ORDER BY workspace_root",
        [],
        |row| row.get(0),
    )
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ArchiveFilter {
    #[default]
    Exclude,
    Include,
    Only,
}

impl ArchiveFilter {
    fn condition(self) -> Option<bool> {
        match self {
            Self::Exclude => Some(false),
            Self::Only => Some(true),
            Self::Include => None,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Project {
    pub id: String,
    pub owner_id: String,
    pub name: String,
    pub color: Option<String>,
    pub position: i64,
    pub created_at: i64,
    pub archived_at: Option<i64>,
    pub workspace_root: Option<String>,
    pub session_count: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct NewProject {
    pub owner_id: Option<String>,
    pub name: String,
    pub color: Option<String>,
    pub position: Option<i64>,
    pub workspace_root: Option<String>,
}

pub(crate) fn nullable<'de, D: Deserializer<'de>, T: Deserialize<'de>>(
    d: D,
) -> std::result::Result<Option<Option<T>>, D::Error> {
    Option::<T>::deserialize(d).map(Some)
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ProjectPatch {
    pub name: Option<String>,
    #[serde(
        default,
        deserialize_with = "nullable",
        skip_serializing_if = "Option::is_none"
    )]
    pub color: Option<Option<String>>,
    pub position: Option<i64>,
    pub archived: Option<bool>,
    #[serde(
        default,
        deserialize_with = "nullable",
        skip_serializing_if = "Option::is_none"
    )]
    pub workspace_root: Option<Option<String>>,
    pub repo_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SessionGroup {
    pub id: String,
    pub project_id: String,
    pub name: String,
    pub color: String,
    pub active_at: i64,
    pub created_at: i64,
    pub archived_at: Option<i64>,
    pub session_count: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct GroupPatch {
    pub name: Option<String>,
    pub color: Option<String>,
    pub archived: Option<bool>,
}

fn project(r: &Row<'_>) -> rusqlite::Result<Project> {
    Ok(Project {
        id: r.get("id")?,
        owner_id: r.get("owner_id")?,
        name: r.get("name")?,
        color: r.get("color")?,
        position: r.get("position")?,
        created_at: r.get("created_at")?,
        archived_at: r.get("archived_at")?,
        workspace_root: r.get("workspace_root")?,
        session_count: r.get("session_count")?,
    })
}

fn group(r: &Row<'_>) -> rusqlite::Result<SessionGroup> {
    Ok(SessionGroup {
        id: r.get("id")?,
        project_id: r.get("project_id")?,
        name: r.get("name")?,
        color: r.get("color")?,
        active_at: r.get("active_at")?,
        created_at: r.get("created_at")?,
        archived_at: r.get("archived_at")?,
        session_count: r.get("session_count")?,
    })
}

fn get_project(db: &Connection, id: &str) -> Result<Option<Project>> {
    one(db, &sql::project_get(), [id], project)
}
fn get_group(db: &Connection, id: &str) -> Result<Option<SessionGroup>> {
    one(db, &sql::group_get(), [id], group)
}
fn valid<'a>(v: &'a str, error: &'static str) -> Result<&'a str> {
    if v.trim().is_empty() {
        Err(Error::Invalid(error))
    } else {
        Ok(v)
    }
}

pub(crate) fn assign_project(db: &Connection, sid: &str, pid: Option<&str>) -> Result<()> {
    db.execute("UPDATE session_soul SET group_id=CASE WHEN ?2=project_id THEN group_id END,
        project_position=CASE WHEN ?2 IS NULL THEN 0 WHEN ?2=project_id THEN project_position
         ELSE (SELECT coalesce(max(project_position)+1,0) FROM session_soul WHERE project_id=?2) END,
        project_id=?2 WHERE id=?1",params![sid,pid])?;
    Ok(())
}

impl SqliteStore {
    pub fn project_get(&self, id: &str) -> Result<Option<Project>> {
        self.read(|db| get_project(db, id))
    }

    pub fn project_list(
        &self,
        owner: Option<&str>,
        archive: ArchiveFilter,
    ) -> Result<Vec<Project>> {
        self.read(|db| {
            rows(
                db,
                &sql::project_list(),
                params![owner, archive.condition()],
                project,
            )
        })
    }

    pub fn project_get_by_root(&self, owner: Option<&str>, root: &str) -> Result<Option<Project>> {
        if root.trim().is_empty() {
            return Ok(None);
        }
        self.read(|db| one(db, &sql::project_root(), params![owner, root], project))
    }

    pub fn project_create(&self, input: &NewProject) -> Result<Project> {
        valid(&input.name, "persistance/invalid-project-name")?;
        let root = input
            .workspace_root
            .as_deref()
            .filter(|s| !s.trim().is_empty());
        self.write(|db| {
            let id = new_id(db)?;
            db.execute(
                sql::CREATE_PROJECT,
                params![
                    id,
                    input.owner_id,
                    input.name,
                    input.color,
                    input.position,
                    root,
                    now_ms()
                ],
            )?;
            get_project(db, &id)?.ok_or(Error::Invalid("Missing new project."))
        })
    }

    pub fn project_update(&self, id: &str, input: &ProjectPatch) -> Result<Option<Project>> {
        if let Some(name) = &input.name {
            valid(name, "persistance/invalid-project-name")?;
        }
        if input.name.is_none()
            && input.color.is_none()
            && input.position.is_none()
            && input.archived.is_none()
            && input.workspace_root.is_none()
        {
            return Ok(None);
        }
        self.write(|db| {
            let Some(before)=get_project(db,id)? else {return Ok(None)};
            let now=now_ms();
            db.execute("UPDATE project SET name=coalesce(?2,name),color=CASE WHEN ?3 THEN ?4 ELSE color END,
                position=coalesce(?5,position),archived_at=CASE WHEN ?6 IS NULL THEN archived_at WHEN ?6 THEN ?7 END,
                workspace_root=CASE WHEN ?8 THEN ?9 ELSE workspace_root END WHERE id=?1",
                params![id,input.name,input.color.is_some(),input.color.as_ref().and_then(Option::as_ref),input.position,input.archived,now,input.workspace_root.is_some(),input.workspace_root.as_ref().and_then(Option::as_ref)])?;
            if let (Some(from),Some(Some(to)))=(&before.workspace_root,&input.workspace_root) && from!=to {
                db.execute("UPDATE workspace SET root=?2,repo_id=coalesce(?3,repo_id) WHERE root=?1",params![from,to,input.repo_id])?;
                db.execute("DELETE FROM automation WHERE owner_root=?2 AND (owner_extension,owner_key) IN (SELECT owner_extension,owner_key FROM automation WHERE owner_root=?1)",params![from,to])?;
                db.execute("UPDATE automation SET owner_root=?2, definition=json_set(definition,'$.target.root',?2),updated_at=max(?3,updated_at+1) WHERE owner_root=?1",params![from,to,now])?;
            }
            get_project(db,id)
        })
    }

    pub fn project_delete(&self, id: &str) -> Result<bool> {
        self.write(|db| {
            let project = get_project(db, id)?;
            let n = db.execute("DELETE FROM project WHERE id=?1", [id])?;
            if let Some(root) = project.and_then(|p| p.workspace_root) {
                db.execute("DELETE FROM automation WHERE owner_root=?1", [root])?;
            }
            Ok(n != 0)
        })
    }

    pub fn session_set_project(&self, sid: &str, pid: Option<&str>) -> Result<String> {
        self.write(|db| {
            assign_project(db, sid, pid)?;
            Ok(sid.into())
        })
    }

    pub fn project_reorder_sessions(
        &self,
        pid: &str,
        ids: &[String],
        adopt: bool,
    ) -> Result<usize> {
        self.write(|db| {
            if adopt {
                for id in ids {
                    db.execute("UPDATE session_soul SET project_id=?1,project_position=(SELECT coalesce(max(project_position)+1,0)
                        FROM session_soul WHERE project_id=?1) WHERE id=?2 AND project_id IS NULL",params![pid,id])?;
                }
            }
            let members=rows(db,"SELECT id FROM session_soul WHERE project_id=?1 ORDER BY project_position,created_at DESC",[pid],|r|r.get::<_,String>(0))?;
            let member_set=members.iter().collect::<BTreeSet<_>>();
            let mut seen=BTreeSet::new();
            let ordered=ids.iter().filter(|id|member_set.contains(id)).chain(members.iter()).filter(|id|seen.insert(*id)).collect::<Vec<_>>();
            for (position,id) in ordered.iter().enumerate() {
                db.execute("UPDATE session_soul SET project_position=?2 WHERE id=?1",params![id,-(position as i64+1)])?;
            }
            for (position,id) in ordered.iter().enumerate() {
                db.execute("UPDATE session_soul SET project_position=?2 WHERE id=?1",params![id,position])?;
            }
            Ok(ordered.len())
        })
    }

    pub fn group_get(&self, id: &str) -> Result<Option<SessionGroup>> {
        self.read(|db| get_group(db, id))
    }

    pub fn group_list(
        &self,
        project_id: Option<&str>,
        archive: ArchiveFilter,
    ) -> Result<Vec<SessionGroup>> {
        self.read(|db| {
            rows(
                db,
                &sql::group_list(),
                params![project_id, archive.condition()],
                group,
            )
        })
    }

    pub fn archived_group_ids(&self) -> Result<BTreeSet<String>> {
        self.read(|db| {
            Ok(rows(
                db,
                "SELECT id FROM session_group WHERE archived_at IS NOT NULL",
                [],
                |r| r.get(0),
            )?
            .into_iter()
            .collect())
        })
    }

    pub fn group_create(&self, pid: &str, name: &str, color: Option<&str>) -> Result<SessionGroup> {
        let name = valid(name, "persistance/invalid-group-name")?.trim();
        let color = color
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .unwrap_or("slate");
        self.write(|db| {
            let id=new_id(db)?;
            db.execute("INSERT INTO session_group(id,project_id,name,color,created_at) VALUES(?1,?2,?3,?4,?5)",params![id,pid,name,color,now_ms()])?;
            get_group(db,&id)?.ok_or(Error::Invalid("Missing new group."))
        })
    }

    pub fn group_update(&self, id: &str, input: &GroupPatch) -> Result<Option<SessionGroup>> {
        if input == &GroupPatch::default() {
            return Ok(None);
        }
        let name = input
            .name
            .as_deref()
            .map(|n| valid(n, "persistance/invalid-group-name"))
            .transpose()?
            .map(str::trim);
        let color = input
            .color
            .as_deref()
            .map(|n| valid(n, "persistance/invalid-group-color"))
            .transpose()?
            .map(str::trim);
        self.write(|db| {
            db.execute(
                "UPDATE session_group SET name=coalesce(?2,name),color=coalesce(?3,color),
                archived_at=CASE WHEN ?4 IS NULL THEN archived_at WHEN ?4 THEN ?5 END WHERE id=?1",
                params![id, name, color, input.archived, now_ms()],
            )?;
            get_group(db, id)
        })
    }

    pub fn group_delete(&self, id: &str) -> Result<bool> {
        self.write(|db| Ok(db.execute("DELETE FROM session_group WHERE id=?1", [id])? != 0))
    }

    pub fn session_set_group(&self, sid: &str, gid: Option<&str>) -> Result<String> {
        self.write(|db| {
            if let Some(gid) = gid {
                let Some(pid) = one(
                    db,
                    "SELECT project_id FROM session_group WHERE id=?1",
                    [gid],
                    |r| r.get::<_, String>(0),
                )?
                else {
                    return Ok(sid.into());
                };
                assign_project(db, sid, Some(&pid))?;
            }
            db.execute(
                "UPDATE session_soul SET group_id=?2 WHERE id=?1",
                params![sid, gid],
            )?;
            Ok(sid.into())
        })
    }

    pub fn group_session_ids(&self, id: &str) -> Result<Vec<String>> {
        self.read(|db| rows(db, GROUP_MEMBERS, [id], |r| r.get(0)))
    }
    pub fn project_session_ids(&self, id: &str) -> Result<Vec<String>> {
        self.read(|db| {
            rows(
                db,
                "SELECT id FROM session_soul WHERE project_id=?1 ORDER BY project_position",
                [id],
                |r| r.get(0),
            )
        })
    }

    pub fn session_read_marks(&self, reader: &str) -> Result<BTreeMap<String, i64>> {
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

    pub fn session_seed_read_marks(
        &self,
        reader: &str,
        marks: &BTreeMap<String, i64>,
    ) -> Result<Vec<String>> {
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

    pub fn session_mark_read(&self, reader: &str, id: &str, seen: i64) -> Result<Option<i64>> {
        if reader.trim().is_empty() {
            return Ok(None);
        }
        self.write(|db| one(db,"INSERT INTO session_read_mark VALUES(?1,?2,?3,?4) ON CONFLICT(reader_id,session_id)
            DO UPDATE SET seen_answers=max(seen_answers,excluded.seen_answers),seen_at=excluded.seen_at RETURNING seen_answers",params![reader,id,seen.max(0),now_ms()],|r|r.get(0)))
    }
}
