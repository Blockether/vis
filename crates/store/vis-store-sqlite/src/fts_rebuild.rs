//! Build a smaller index alongside the live search index, then swap atomically.

use crate::{Result, one, rows};
use rusqlite::Connection;

pub(crate) const TABLES: [Transcript; 2] = [
    Transcript {
        fts: "transcript_request_fts",
        source: "session_turn_soul",
        view: "transcript_request_text",
        columns: "user_request",
        update: "UPDATE",
    },
    Transcript {
        fts: "transcript_reply_fts",
        source: "session_turn_iteration",
        view: "transcript_reply_text",
        columns: "llm_assistant_prose, llm_thinking",
        update: "UPDATE OF rowid, llm_assistant_prose, llm_thinking",
    },
];

pub(crate) struct Transcript {
    fts: &'static str,
    source: &'static str,
    view: &'static str,
    columns: &'static str,
    update: &'static str,
}

impl Transcript {
    /// A legacy declaration still has the prefix option. No content read.
    pub(crate) fn needs_rebuild(&self, db: &Connection) -> Result<bool> {
        Ok(db.query_row(
            "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name=?1 AND sql LIKE '%prefix%')",
            [self.fts],
            |r| r.get(0),
        )?)
    }

    /// Run under one write transaction. Commit copied keys and their cursor together.
    pub(crate) fn advance(&self, db: &Connection) -> Result<()> {
        let shadow = format!("{}_rebuild", self.fts);
        let started: bool = db.query_row(
            "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name=?1)",
            [&shadow],
            |r| r.get(0),
        )?;
        if !started {
            return self.start(db, &shadow);
        }
        let lower: Option<i64> = db.query_row(
            "SELECT copied_through FROM transcript_fts_rebuild_progress WHERE name=?1",
            [self.fts],
            |r| r.get(0),
        )?;
        // Scan only the next 128 keys. The cursor is NULL before the first row,
        // so even explicitly assigned negative rowids need no special case.
        let op = if lower.is_none() { ">=" } else { ">" };
        let start = lower.unwrap_or(i64::MIN);
        let upper: Option<i64> = db.query_row(
            &format!("SELECT max(rowid) FROM (SELECT rowid FROM {} WHERE rowid{op}?1 ORDER BY rowid LIMIT 128)", self.source),
            [start],
            |r| r.get(0),
        )?;
        let Some(upper) = upper else {
            return self.swap(db, &shadow);
        };
        db.execute(
            &format!(
                "INSERT INTO {shadow}(rowid,{columns}) SELECT rowid,{columns} FROM {view}
                WHERE rowid{op}?1 AND rowid<=?2 ORDER BY rowid",
                columns = self.columns,
                view = self.view
            ),
            (start, upper),
        )?;
        db.execute(
            "UPDATE transcript_fts_rebuild_progress SET copied_through=?2 WHERE name=?1",
            (self.fts, upper),
        )?;
        Ok(())
    }

    fn start(&self, db: &Connection, shadow: &str) -> Result<()> {
        let Self {
            fts,
            source,
            view,
            columns,
            update,
        } = self;
        db.execute_batch(&format!(
            "CREATE TABLE IF NOT EXISTS transcript_fts_rebuild_progress (
                 name TEXT PRIMARY KEY NOT NULL, copied_through INTEGER
             );
             CREATE VIRTUAL TABLE {shadow} USING fts5(
                 {columns}, content='{view}', content_rowid='rowid', tokenize='unicode61'
             );"
        ))?;
        db.execute(
            "INSERT INTO transcript_fts_rebuild_progress(name) VALUES (?1)",
            [fts],
        )?;
        // The mirror only maintains rows already copied. Old text must be read
        // before UPDATE/DELETE, while the request view still has its Council rows.
        for (suffix, event, row, command_col, command) in [
            (
                "bd",
                "BEFORE DELETE",
                "old",
                format!("{shadow},"),
                "'delete',",
            ),
            ("bu", "BEFORE", "old", format!("{shadow},"), "'delete',"),
            ("ai", "AFTER INSERT", "new", String::new(), ""),
            ("au", "AFTER", "new", String::new(), ""),
        ] {
            let update = if matches!(suffix, "bu" | "au") {
                update
            } else {
                &""
            };
            db.execute_batch(&format!(
                "CREATE TRIGGER {shadow}_{suffix} {event} {update} ON {source}
                 WHEN {row}.rowid <= (SELECT copied_through FROM transcript_fts_rebuild_progress
                                       WHERE name='{fts}')
                 BEGIN
                     INSERT INTO {shadow}({command_col}rowid,{columns})
                     SELECT {command}rowid,{columns} FROM {view} WHERE rowid={row}.rowid;
                 END;"
            ))?;
        }
        Ok(())
    }

    fn swap(&self, db: &Connection, shadow: &str) -> Result<()> {
        let fts = self.fts;
        let triggers = rows(
            db,
            "SELECT name,sql FROM sqlite_schema WHERE type='trigger' AND tbl_name=?1
                  AND name GLOB (?2 || '_*')",
            (self.source, format!("trg_{fts}")),
            |r| Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?)),
        )?;
        for suffix in ["bd", "bu", "ai", "au"] {
            db.execute_batch(&format!("DROP TRIGGER {shadow}_{suffix};"))?;
        }
        for (name, _) in &triggers {
            db.execute_batch(&format!("DROP TRIGGER \"{}\";", name.replace('"', "\"\"")))?;
        }
        db.execute_batch(&format!(
            "DROP TABLE {fts}; ALTER TABLE {shadow} RENAME TO {fts};"
        ))?;
        for (_, sql) in triggers {
            db.execute_batch(&sql)?;
        }
        db.execute(
            "DELETE FROM transcript_fts_rebuild_progress WHERE name=?1",
            [fts],
        )?;
        if one(
            db,
            "SELECT 1 FROM transcript_fts_rebuild_progress LIMIT 1",
            [],
            |r| r.get::<_, i64>(0),
        )?
        .is_none()
        {
            db.execute_batch("DROP TABLE transcript_fts_rebuild_progress;")?;
        }
        Ok(())
    }
}
