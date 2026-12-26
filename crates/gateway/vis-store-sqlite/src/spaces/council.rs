//! Durable Council links and the files sent through them. The host writes every
//! field after its own checks. A row is a record, never a right: the host checks
//! the people, the sessions and their membership generations again after a start.
use super::Spaces;
use crate::Result;
use rusqlite::{TransactionBehavior, params};
use vis_codec::id::SharedSpaceId;

pub(super) const SCHEMA: &str = "CREATE TABLE IF NOT EXISTS council_link (
    session TEXT NOT NULL, gateway TEXT NOT NULL,
    space BLOB NOT NULL REFERENCES space(id),
    person BLOB NOT NULL CHECK(length(person)=32),
    owner_row TEXT NOT NULL, project TEXT NOT NULL, place TEXT NOT NULL,
    author_admin INTEGER NOT NULL, author_session INTEGER NOT NULL, reader INTEGER NOT NULL,
    PRIMARY KEY(gateway, session)
) STRICT;
CREATE TABLE IF NOT EXISTS council_link_session (
    gateway TEXT NOT NULL, link TEXT NOT NULL, position INTEGER NOT NULL,
    session TEXT NOT NULL, project TEXT NOT NULL, root TEXT NOT NULL,
    generation INTEGER NOT NULL,
    PRIMARY KEY(gateway, link, position),
    FOREIGN KEY(gateway, link) REFERENCES council_link(gateway, session) ON DELETE CASCADE
) STRICT;
CREATE TABLE IF NOT EXISTS council_file (
    id INTEGER PRIMARY KEY AUTOINCREMENT, gateway TEXT NOT NULL, link TEXT NOT NULL,
    author BLOB NOT NULL CHECK(length(author)=32), sent_at INTEGER NOT NULL,
    name TEXT NOT NULL, media_type TEXT NOT NULL, text TEXT NOT NULL,
    FOREIGN KEY(gateway, link) REFERENCES council_link(gateway, session) ON DELETE CASCADE
) STRICT;
CREATE INDEX IF NOT EXISTS council_file_link ON council_file(gateway, link, id);
CREATE TABLE IF NOT EXISTS project_share (
    gateway TEXT NOT NULL, person BLOB NOT NULL CHECK(length(person)=32),
    project TEXT NOT NULL, PRIMARY KEY(gateway, person, project)
) STRICT;";

/// One session that the owner selected, with the approval it had then.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinkedSession {
    pub session: String,
    pub project: String,
    pub root: String,
    pub generation: i64,
}

/// One joined link between a Personal session of a member and the owner.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CouncilLink {
    pub session: String,
    pub space: SharedSpaceId,
    pub person: [u8; 32],
    pub owner_row: String,
    pub project: String,
    /// The private directory of the member.
    pub place: String,
    /// Generations of the member, of the member session and of the owner.
    pub generations: [i64; 3],
    pub selected: Vec<LinkedSession>,
}

/// The exact copy that one person confirmed and sent.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CouncilFile {
    pub author: [u8; 32],
    pub sent_at: i64,
    pub name: String,
    pub media_type: String,
    pub text: String,
}

/// One row of the history, without the text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SentFile {
    pub id: i64,
    pub author: [u8; 32],
    pub sent_at: i64,
    pub name: String,
}

impl Spaces {
    /// Write the current state of one link. Its files stay.
    pub fn save_link(&mut self, link: &CouncilLink) -> Result<()> {
        let tx = self
            .db
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let [admin, session, reader] = link.generations;
        tx.execute(
            "INSERT INTO council_link(session,gateway,space,person,owner_row,project,place,
                author_admin,author_session,reader) VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10)
             ON CONFLICT(gateway,session) DO UPDATE SET space=excluded.space,
                person=excluded.person, owner_row=excluded.owner_row, project=excluded.project,
                place=excluded.place, author_admin=excluded.author_admin,
                author_session=excluded.author_session, reader=excluded.reader",
            params![
                link.session,
                self.gateway,
                link.space.to_bytes(),
                link.person,
                link.owner_row,
                link.project,
                link.place,
                admin,
                session,
                reader
            ],
        )?;
        tx.execute(
            "DELETE FROM council_link_session WHERE gateway=?1 AND link=?2",
            params![self.gateway, link.session],
        )?;
        for (position, row) in (0_i64..).zip(&link.selected) {
            tx.execute(
                "INSERT INTO council_link_session(gateway,link,position,session,project,root,
                    generation) VALUES (?1,?2,?3,?4,?5,?6,?7)",
                params![
                    self.gateway,
                    link.session,
                    position,
                    row.session,
                    row.project,
                    row.root,
                    row.generation
                ],
            )?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Every saved link of this gateway.
    pub fn saved_links(&self) -> Result<Vec<CouncilLink>> {
        let mut query = self.db.prepare(
            "SELECT session,space,person,owner_row,project,place,author_admin,author_session,
                reader FROM council_link WHERE gateway=?1 ORDER BY session",
        )?;
        let rows = query.query_map([&self.gateway], |row| {
            Ok(CouncilLink {
                session: row.get(0)?,
                space: SharedSpaceId::from_bytes(row.get(1)?),
                person: row.get(2)?,
                owner_row: row.get(3)?,
                project: row.get(4)?,
                place: row.get(5)?,
                generations: [row.get(6)?, row.get(7)?, row.get(8)?],
                selected: Vec::new(),
            })
        })?;
        let mut links = rows.collect::<rusqlite::Result<Vec<_>>>()?;
        let mut query = self.db.prepare(
            "SELECT session,project,root,generation FROM council_link_session
             WHERE gateway=?1 AND link=?2 ORDER BY position",
        )?;
        for link in &mut links {
            let rows = query.query_map([&self.gateway, &link.session], |row| {
                Ok(LinkedSession {
                    session: row.get(0)?,
                    project: row.get(1)?,
                    root: row.get(2)?,
                    generation: row.get(3)?,
                })
            })?;
            link.selected = rows.collect::<rusqlite::Result<_>>()?;
        }
        Ok(links)
    }

    /// End one link. Its history goes with it.
    pub fn delete_link(&mut self, session: &str) -> Result<()> {
        self.db.execute(
            "DELETE FROM council_link WHERE gateway=?1 AND session=?2",
            params![self.gateway, session],
        )?;
        Ok(())
    }

    /// End every link of a removed person, also one that is not open now.
    pub fn delete_links_of(&mut self, person: &[u8; 32]) -> Result<()> {
        self.db.execute(
            "DELETE FROM council_link WHERE gateway=?1 AND person=?2",
            params![self.gateway, person],
        )?;
        Ok(())
    }

    /// Keep one sent copy. Fails when the link does not exist.
    pub fn save_file(&mut self, link: &str, file: &CouncilFile) -> Result<i64> {
        self.db.execute(
            "INSERT INTO council_file(gateway,link,author,sent_at,name,media_type,text)
             VALUES (?1,?2,?3,?4,?5,?6,?7)",
            params![
                self.gateway,
                link,
                file.author,
                file.sent_at,
                file.name,
                file.media_type,
                file.text
            ],
        )?;
        Ok(self.db.last_insert_rowid())
    }

    /// The history of one link, newest first.
    pub fn sent_files(&self, link: &str) -> Result<Vec<SentFile>> {
        let mut query = self.db.prepare(
            "SELECT id,author,sent_at,name FROM council_file
             WHERE gateway=?1 AND link=?2 ORDER BY id DESC",
        )?;
        let rows = query.query_map([&self.gateway, link], |row| {
            Ok(SentFile {
                id: row.get(0)?,
                author: row.get(1)?,
                sent_at: row.get(2)?,
                name: row.get(3)?,
            })
        })?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    /// One file of exactly this link.
    pub fn sent_file(&self, link: &str, id: i64) -> Result<Option<CouncilFile>> {
        let mut query = self.db.prepare(
            "SELECT author,sent_at,name,media_type,text FROM council_file
             WHERE gateway=?1 AND link=?2 AND id=?3",
        )?;
        let mut rows = query.query_map(params![self.gateway, link, id], |row| {
            Ok(CouncilFile {
                author: row.get(0)?,
                sent_at: row.get(1)?,
                name: row.get(2)?,
                media_type: row.get(3)?,
                text: row.get(4)?,
            })
        })?;
        Ok(rows.next().transpose()?)
    }

    /// Record that a person may read a project. Saving it again changes nothing.
    pub fn save_share(&mut self, person: &[u8; 32], project: &str) -> Result<()> {
        self.db.execute(
            "INSERT INTO project_share(gateway,person,project) VALUES (?1,?2,?3)
             ON CONFLICT DO NOTHING",
            params![self.gateway, person, project],
        )?;
        Ok(())
    }

    /// Every recorded share of this gateway: person and project.
    pub fn saved_shares(&self) -> Result<Vec<([u8; 32], String)>> {
        let mut query = self.db.prepare(
            "SELECT person,project FROM project_share WHERE gateway=?1 ORDER BY person,project",
        )?;
        let rows = query.query_map([&self.gateway], |row| Ok((row.get(0)?, row.get(1)?)))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    pub fn delete_share(&mut self, person: &[u8; 32], project: &str) -> Result<()> {
        self.db.execute(
            "DELETE FROM project_share WHERE gateway=?1 AND person=?2 AND project=?3",
            params![self.gateway, person, project],
        )?;
        Ok(())
    }

    /// End every recorded share of a removed person.
    pub fn delete_shares_of(&mut self, person: &[u8; 32]) -> Result<()> {
        self.db.execute(
            "DELETE FROM project_share WHERE gateway=?1 AND person=?2",
            params![self.gateway, person],
        )?;
        Ok(())
    }

    /// Make each delete of a share record fail, or let it work again.
    #[cfg(feature = "test-space-opens")]
    pub fn refuse_share_deletes(&self, is_refused: bool) -> Result<()> {
        self.db.execute_batch(if is_refused {
            "CREATE TRIGGER refuse_share_delete BEFORE DELETE ON project_share
             BEGIN SELECT RAISE(ABORT, 'refused by a test'); END;"
        } else {
            "DROP TRIGGER refuse_share_delete;"
        })?;
        Ok(())
    }

    /// The number of share records of every gateway in this database.
    #[cfg(feature = "test-space-opens")]
    pub fn share_records(&self) -> Result<i64> {
        let count = self
            .db
            .query_row("SELECT count(*) FROM project_share", [], |row| row.get(0))?;
        Ok(count)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::private::tests::Directory;

    fn link(space: SharedSpaceId, session: &str, person: u8) -> CouncilLink {
        let selected = |id: &str| LinkedSession {
            session: id.into(),
            project: "growth".into(),
            root: "/growth".into(),
            generation: 4,
        };
        CouncilLink {
            session: session.into(),
            space,
            person: [person; 32],
            owner_row: "row".into(),
            project: "personal".into(),
            place: "/place".into(),
            generations: [1, 2, 3],
            selected: vec![selected("b"), selected("a")],
        }
    }

    fn file(author: u8, text: &str) -> CouncilFile {
        CouncilFile {
            author: [author; 32],
            sent_at: 7,
            name: "result.md".into(),
            media_type: "text/markdown".into(),
            text: text.into(),
        }
    }

    #[test]
    fn links_and_files_survive_a_restart_and_stay_with_their_gateway() {
        let dir = Directory::new();
        let open = |gateway| Spaces::open(&dir.0, gateway).unwrap();
        let mut home = open("home");
        let mut one = link(home.create().unwrap(), "one", 1);
        home.save_link(&one).unwrap();
        let first = home.save_file("one", &file(1, "42")).unwrap();
        let second = home.save_file("one", &file(9, "35")).unwrap();
        // A changed selection keeps the history.
        one.selected.truncate(1);
        home.save_link(&one).unwrap();
        drop(home);

        let home = open("home");
        assert_eq!(home.saved_links().unwrap(), [one]);
        let ids: Vec<_> = home
            .sent_files("one")
            .unwrap()
            .iter()
            .map(|f| f.id)
            .collect();
        assert_eq!(ids, [second, first]);
        assert_eq!(home.sent_file("one", first).unwrap(), Some(file(1, "42")));
        let other = open("other");
        assert!(other.saved_links().unwrap().is_empty());
        assert!(other.sent_files("one").unwrap().is_empty());
        assert_eq!(other.sent_file("one", first).unwrap(), None);
    }

    #[test]
    fn shares_survive_a_restart_until_they_are_deleted() {
        let dir = Directory::new();
        let open = |gateway| Spaces::open(&dir.0, gateway).unwrap();
        let (one, two) = ([1; 32], [2; 32]);
        let mut home = open("home");
        for (person, project) in [(one, "a"), (one, "a"), (one, "b"), (two, "a")] {
            home.save_share(&person, project).unwrap();
        }
        let mut other = open("other");
        other.save_share(&one, "a").unwrap();
        home.delete_share(&one, "a").unwrap();
        drop(home);

        let mut home = open("home");
        let kept = [(one, "b".to_owned()), (two, "a".to_owned())];
        assert_eq!(home.saved_shares().unwrap(), kept);
        home.delete_shares_of(&one).unwrap();
        drop(home);
        assert_eq!(open("home").saved_shares().unwrap(), kept[1..]);
        assert_eq!(other.saved_shares().unwrap(), [(one, "a".to_owned())]);
    }

    #[test]
    fn a_removed_person_takes_only_the_own_links_and_files() {
        let dir = Directory::new();
        let mut home = Spaces::open(&dir.0, "home").unwrap();
        for (session, person) in [("one", 1), ("two", 1), ("three", 2)] {
            let row = link(home.create().unwrap(), session, person);
            home.save_link(&row).unwrap();
            home.save_file(session, &file(person, session)).unwrap();
        }
        let kept = home.sent_files("three").unwrap()[0].id;
        assert_eq!(home.sent_file("one", kept).unwrap(), None);
        assert!(home.save_file("missing", &file(1, "42")).is_err());

        home.delete_link("one").unwrap();
        assert!(home.sent_files("one").unwrap().is_empty());
        assert_eq!(home.sent_files("two").unwrap().len(), 1);
        home.delete_links_of(&[1; 32]).unwrap();
        assert!(home.sent_files("two").unwrap().is_empty());
        let left = home.saved_links().unwrap();
        assert_eq!(left.len(), 1);
        assert_eq!(left[0].session, "three");
        assert_eq!(home.sent_files("three").unwrap().len(), 1);
    }
}
