//! Read only the legacy ownership graph. No settings, tokens or history bodies.
pub mod session;
use crate::{Error, GENERATION, Result, rows};
use rusqlite::{Connection, OpenFlags};
use serde::Serialize;
use std::path::Path;

#[derive(Debug, Serialize, PartialEq, Eq)]
pub enum Owner {
    Installation([u8; 32]),
    Explicit(String),
}

#[derive(Debug, Serialize)]
pub struct Project {
    pub id: String,
    pub owner: Owner,
    pub root: Option<String>,
}
#[derive(Debug, Serialize)]
pub struct Space {
    pub id: String,
    pub owner: Owner,
    pub sessions: Vec<String>,
}
#[derive(Debug, Serialize)]
pub struct Session {
    pub id: String,
    pub owner: Owner,
    pub project: Option<String>,
    pub parent_state: Option<String>,
    pub forked_from: Option<String>,
}
#[derive(Debug, Serialize)]
pub struct Inventory {
    pub projects: Vec<Project>,
    /// The key in the saved manifest. Its digest must not change.
    #[serde(rename = "groups")]
    pub spaces: Vec<Space>,
    pub sessions: Vec<Session>,
    pub states: Vec<State>,
}

#[derive(Debug, Serialize)]
pub struct State {
    pub id: String,
    pub session: String,
    pub root_id: String,
    pub root: String,
    pub parent: Option<String>,
}

/// A rehearsal can request one local title from the same read transaction.
/// Never serialize the title into the ownership manifest.
pub struct Snapshot {
    pub inventory: Inventory,
    pub title: Option<String>,
}

impl std::fmt::Debug for Snapshot {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Snapshot(..)")
    }
}

/// The host pins and quiesces the existing database through publication.
/// The result describes a proposed mapping, not an access grant.
pub fn inventory(file: &Path, verified_owner: [u8; 32], session: Option<&str>) -> Result<Snapshot> {
    let mut db = Connection::open_with_flags(
        file,
        OpenFlags::SQLITE_OPEN_READ_ONLY | OpenFlags::SQLITE_OPEN_NOFOLLOW,
    )?;
    db.execute_batch("PRAGMA trusted_schema=OFF; PRAGMA query_only=ON;")?;
    let db = db.transaction()?;
    let generation: i64 =
        db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| {
            r.get(0)
        })?;
    if generation != GENERATION
        || db.query_row(
            "SELECT NOT EXISTS(SELECT 1 FROM owner WHERE id='local' AND created_at=0)
         OR EXISTS(SELECT 1 FROM pragma_foreign_key_check)
         OR EXISTS(SELECT 1 FROM session_state child
             JOIN session_state parent ON parent.id=child.parent_state_id
             WHERE child.session_soul_id<>parent.session_soul_id)
         OR EXISTS(SELECT 1 FROM session_soul s
             LEFT JOIN project p ON p.id=s.project_id
             LEFT JOIN session_state parent ON parent.id=s.parent_state_id
             LEFT JOIN session_soul leader ON leader.id=parent.session_soul_id
             LEFT JOIN session_soul origin ON origin.id=s.forked_from_session_id
             WHERE (leader.id IS NOT NULL AND coalesce(leader.owner_id,'local')<>coalesce(s.owner_id,'local'))
                OR (origin.id IS NOT NULL AND coalesce(origin.owner_id,'local')<>coalesce(s.owner_id,'local'))
                OR (p.id IS NOT NULL AND p.owner_id<>coalesce(s.owner_id,'local')))
         OR EXISTS(SELECT 1 FROM space_member m JOIN space g ON g.id=m.space_id
             JOIN session_soul s ON s.id=m.session_id WHERE g.owner_id<>coalesce(s.owner_id,'local'))",
            [],
            |r| r.get::<_, bool>(0),
        )?
    {
        return Err(Error::Invalid("Inconsistent legacy ownership"));
    }
    let owner = |id: String| {
        if id == "local" {
            Owner::Installation(verified_owner)
        } else {
            Owner::Explicit(id)
        }
    };
    let inventory = Inventory {
        projects: rows(
            &db,
            "SELECT id,owner_id,root FROM project ORDER BY id",
            [],
            |r| {
                Ok(Project {
                    id: r.get(0)?,
                    owner: owner(r.get(1)?),
                    root: r.get(2)?,
                })
            },
        )?,
        spaces: rows(
            &db,
            "SELECT g.id,g.owner_id,(SELECT json_group_array(session_id) FROM (SELECT session_id
                FROM space_member m WHERE m.space_id=g.id ORDER BY session_id)) sessions
             FROM space g ORDER BY g.id",
            [],
            |r| {
                let mut cells = crate::columns::Cells::new(r);
                Ok(Space {
                    id: cells.get()?,
                    owner: owner(cells.get()?),
                    sessions: cells.list()?,
                })
            },
        )?,
        sessions: rows(
            &db,
            "SELECT id,coalesce(owner_id,'local'),project_id,parent_state_id,forked_from_session_id FROM session_soul ORDER BY id",
            [],
            |r| {
                Ok(Session {
                    id: r.get(0)?,
                    owner: owner(r.get(1)?),
                    project: r.get(2)?,
                    parent_state: r.get(3)?,
                    forked_from: r.get(4)?,
                })
            },
        )?,
        states: rows(
            &db,
            "SELECT s.id,s.session_soul_id,r.id,r.root,s.parent_state_id FROM session_state s JOIN session_root r ON r.id=s.root_id ORDER BY s.id",
            [],
            |r| {
                Ok(State {
                    id: r.get(0)?,
                    session: r.get(1)?,
                    root_id: r.get(2)?,
                    root: r.get(3)?,
                    parent: r.get(4)?,
                })
            },
        )?,
    };
    let title = if let Some(id) = session {
        if !inventory
            .sessions
            .iter()
            .any(|row| row.id == id && row.owner == Owner::Installation(verified_owner))
        {
            return Err(Error::Invalid("Not a migrated local session"));
        }
        crate::sessions::get_session(&db, id)?
            .ok_or(Error::Invalid("Missing migrated session"))?
            .title
    } else {
        None
    };
    Ok(Snapshot { inventory, title })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{SqliteStore, private::tests::Directory};
    #[test]
    fn explicit_owners_stay_distinct_and_cross_links_fail_closed() {
        let dir = Directory::new();
        let file = dir.0.join("store.db");
        assert!(inventory(&file, [1; 32], None).is_err());
        assert!(!file.exists());
        let store = SqliteStore::open(&dir.0).unwrap();
        let write = |sql: &str| {
            store
                .write(|db| {
                    db.execute_batch(sql)?;
                    Ok(())
                })
                .unwrap()
        };
        write("INSERT INTO owner VALUES('external','Existing',1);
          INSERT INTO project(id,owner_id,name,created_at) VALUES('a','local','A',1),('b','external','B',2);
          INSERT INTO space(id,owner_id,name,color,created_at) VALUES('group','local','G','blue',1);
          INSERT INTO session_soul(id,owner_id,project_id,created_at) VALUES('first',NULL,'a',1),('second','external','b',2);");
        let read = || inventory(&file, [1; 32], None).map(|s| s.inventory);
        let snapshot = read().unwrap();
        assert_eq!(snapshot.projects[0].owner, Owner::Installation([1; 32]));
        assert_eq!(snapshot.sessions[0].owner, snapshot.projects[0].owner);
        assert_eq!(
            snapshot.projects[1].owner,
            Owner::Explicit("external".into())
        );
        assert_eq!(snapshot.sessions[1].owner, snapshot.projects[1].owner);
        write("INSERT INTO session_root(id,root,created_at) VALUES('r','/work',1),('s','/other',2);
          INSERT INTO session_state(id,session_soul_id,root_id,version,created_at) VALUES('base','first','r',0,1),('other','second','s',0,2);
          UPDATE session_soul SET parent_state_id='base' WHERE id='second'");
        assert!(read().is_err());
        write(
            "UPDATE session_soul SET parent_state_id=NULL,forked_from_session_id='first' WHERE id='second'",
        );
        assert!(read().is_err());
        write(
            "UPDATE session_soul SET forked_from_session_id=NULL WHERE id='second';
          UPDATE session_state SET parent_state_id='base' WHERE id='other'",
        );
        assert!(read().is_err());
        write("UPDATE session_state SET parent_state_id=NULL WHERE id='other'");
        assert!(read().is_ok());
        write("UPDATE session_state SET title='Kept' WHERE id='base'");
        let local = |id| inventory(&file, [1; 32], Some(id));
        assert_eq!(local("first").unwrap().title.as_deref(), Some("Kept"));
        assert!(local("second").is_err());
        assert!(local("absent").is_err());
        write("INSERT INTO space_member(space_id,session_id,added_at) VALUES('group','second',3)");
        assert!(read().is_err());
        write(
            "DELETE FROM space_member; UPDATE session_soul SET owner_id='local' WHERE id='second'",
        );
        assert!(read().is_err());
    }
}
