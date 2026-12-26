//! Private navigation. Never page a global result or return global ranks.
use super::Binding;
use crate::{SqliteStore, rows};
use rusqlite::params;

#[derive(Clone, Copy, Debug)]
pub enum View {
    Sessions,
    Groups,
    History,
}

#[derive(Clone, Copy, Debug)]
pub struct Query<'a> {
    pub view: View,
    pub project: Option<&'a str>,
    pub group: Option<&'a str>,
    pub session: Option<&'a str>,
    /// Literal substring, not SQL wildcards or FTS syntax.
    pub text: &'a str,
    pub limit: u32,
    pub offset: u32,
}

#[derive(Debug, PartialEq, Eq)]
pub struct Page {
    pub total: u64,
    pub items: Vec<Item>,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Item {
    Session {
        id: String,
        title: Option<String>,
    },
    Group {
        id: String,
        name: String,
        sessions: u64,
    },
    Turn {
        session: String,
        turn: String,
    },
}

// Only the latest state of claimed leaders. No inherited branches, imports,
// external sessions, Council content or model reasoning.
pub(super) const VISIBLE: &str = "WITH visible AS (
    SELECT s.id,s.created_at,s.project_id,st.title,st.id AS state
    FROM session_soul s JOIN session_state st ON st.id=(
        SELECT id FROM session_state WHERE session_soul_id=s.id ORDER BY version DESC LIMIT 1)
    WHERE st.parent_state_id IS NULL AND s.owner_id=?1 AND s.claimed_at IS NOT NULL AND s.parent_state_id IS NULL
      AND s.forked_from_session_id IS NULL AND s.imported_from IS NULL AND s.external_id IS NULL
      AND (s.project_id IS NULL OR EXISTS (SELECT 1 FROM project p WHERE p.id=s.project_id AND p.owner_id=?1))
      AND NOT EXISTS (SELECT 1 FROM space_member m JOIN space g ON g.id=m.space_id WHERE m.session_id=s.id AND g.owner_id<>?1)
      AND (?2 IS NULL OR s.project_id=?2) AND (?3 IS NULL OR EXISTS (SELECT 1 FROM space_member m WHERE m.session_id=s.id AND m.space_id=?3))
      AND (?4 IS NULL OR s.id=?4))";

#[cfg(test)]
mod tests;

impl Binding {
    pub fn browse(&self, store: &SqliteStore, query: Query<'_>) -> vis_store::Result<Page> {
        if !(1..=100).contains(&query.limit) || query.text.len() > 1024 {
            return Err(vis_store::Error::Invalid("invalid private page"));
        }
        let (select, order) = match query.view {
            View::Sessions => (
                "SELECT id,title,created_at FROM visible
                 WHERE ?5='' OR instr(lower(title),lower(?5))>0",
                "created_at DESC,id",
            ),
            View::Groups => (
                "SELECT g.id,g.name,count(*) AS sessions FROM visible v
                 JOIN space_member m ON m.session_id=v.id
                 JOIN space g ON g.id=m.space_id
                 WHERE ?5='' OR instr(lower(g.name),lower(?5))>0 GROUP BY g.id,g.name",
                "lower(name),id",
            ),
            View::History => (
                "SELECT v.id AS session,q.id,q.created_at FROM visible v
                 JOIN session_turn_soul q ON q.session_state_id=v.state
                 WHERE q.request_kind='user' AND (?5=''
                    OR EXISTS (SELECT 1 FROM session_message m WHERE m.turn_id=q.id AND m.position=1
                        AND instr(lower(coalesce(m.display_content,m.content)),lower(?5))>0)
                    OR EXISTS (SELECT 1 FROM session_turn_state ts
                        JOIN session_turn_iteration i ON i.session_turn_state_id=ts.id
                        WHERE ts.id=(SELECT id FROM session_turn_state
                            WHERE session_turn_soul_id=q.id ORDER BY version DESC LIMIT 1)
                          AND instr(lower(i.llm_assistant_prose),lower(?5))>0))",
                "created_at DESC,id",
            ),
        };
        let sql = format!("{VISIBLE}, hits AS ({select})");
        store.read(|db| {
            self.check(db)?;
            let args = params![
                self.row,
                query.project,
                query.group,
                query.session,
                query.text,
                query.limit,
                query.offset
            ];
            let total = db.query_row(
                &format!("{sql} SELECT count(*) FROM hits"),
                &args[..5],
                |r| r.get(0),
            )?;
            let items = rows(
                db,
                &format!("{sql} SELECT * FROM hits ORDER BY {order} LIMIT ?6 OFFSET ?7"),
                args,
                |r| {
                    Ok(match query.view {
                        View::Sessions => Item::Session {
                            id: r.get(0)?,
                            title: r.get(1)?,
                        },
                        View::Groups => Item::Group {
                            id: r.get(0)?,
                            name: r.get(1)?,
                            sessions: r.get(2)?,
                        },
                        View::History => Item::Turn {
                            session: r.get(0)?,
                            turn: r.get(1)?,
                        },
                    })
                },
            )?;
            Ok(Page { total, items })
        })
    }
}
