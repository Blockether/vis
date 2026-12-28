use crate::columns::{Cells, Columns, columns, text};
use crate::types::*;
use crate::{Error, Result, SqliteStore, new_id, now_ms, one, packed_json, rows};
use rusqlite::{
    Connection, params, params_from_iter,
    types::{ToSqlOutput, ValueRef},
};
use vis_contract::foreign;

const ROW: Columns<Aggregate> = columns!(Aggregate {
    key: "aggregate_key" => key,
    index: "index_data" => index,
    content: "CASE WHEN ?1 THEN content END" => content,
    session: "session_soul_id",
    turn_state: "session_turn_state_id" => Cells::id_or_none,
    created_at: "created_at",
});

fn key(cells: &mut Cells<'_>) -> rusqlite::Result<Option<String>> {
    cells.json_or(|_| None)
}

fn index(cells: &mut Cells<'_>) -> rusqlite::Result<Option<AggregateIndex>> {
    cells.parse(foreign::read)
}

/// The JSON text of the content, which can be a Zstandard frame.
fn content(cells: &mut Cells<'_>) -> rusqlite::Result<Option<String>> {
    let cell = cells.raw()?;
    if let ValueRef::Blob(frame) = cell {
        let text = packed_json::unpack(frame).map_err(|error| cells.refuse(error))?;
        let text = String::from_utf8(text).map_err(|error| cells.refuse(error))?;
        return Ok(Some(text));
    }
    let text = cell.as_str_or_null().map_err(|error| cells.refuse(error))?;
    Ok(text.map(str::to_owned))
}

/// A row with the same key and scope gets the new values.
const PUT: &str = "INSERT INTO extension_aggregate(id,extension_id,aggregate_key,kind,index_data,content,
    session_soul_id,session_turn_state_id,created_at,updated_at)
    VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?9)
    ON CONFLICT(extension_id,aggregate_key,kind,scope_key) DO UPDATE SET index_data=excluded.index_data,
        content=excluded.content,session_soul_id=excluded.session_soul_id,
        updated_at=max(excluded.updated_at,created_at)";

pub(crate) fn put(db: &Connection, input: &NewAggregate<'_>) -> Result<()> {
    let owner = input.kind.owner();
    if owner.trim().is_empty() {
        return Err(Error::Invalid("extension-aggregate/missing-extension-id"));
    }
    let index = input.index.as_ref().map(serde_json::to_string);
    crate::execute_cached(
        db,
        PUT,
        params![
            new_id(db)?,
            owner,
            input.key.stored()?,
            input.kind.stored(),
            index.transpose()?,
            input.content,
            input.session,
            input.turn_state.as_ref().map(TurnStateId::as_str),
            now_ms()
        ],
    )?;
    Ok(())
}

/// Save what a restart replays of one step.
pub(crate) fn put_replay(db: &Connection, step: &ReplayStep) -> Result<()> {
    crate::execute_cached(
        db,
        "INSERT INTO extension_aggregate(id,extension_id,aggregate_key,kind,content,session_soul_id,session_turn_state_id,created_at,updated_at)
         VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?8)",
        params![
            new_id(db)?,
            AggregateKind::ParkedStep.owner(),
            stored_key(&step.position.to_string())?,
            AggregateKind::ParkedStep.stored(),
            packed_json::column(&step.content),
            step.session,
            step.state.as_str(),
            now_ms()
        ],
    )?;
    Ok(())
}

type Args<'a> = Vec<ToSqlOutput<'a>>;

/// The conditions of a filter. Their values go to `args`.
///
/// One extension can keep a row for each turn of the account, and SQLite prefers the index of
/// extensions. A unary plus hides the other columns from the indexes, so the scope is the seek. A
/// key is a better seek than each scope.
fn selection<'a>(f: &AggregateFilter<'a>, args: &mut Args<'a>) -> Result<[&'static str; 4]> {
    args.push(f.kind.owner().into());
    args.push(f.kind.stored().into());
    let key = match f.key {
        Some(key) => {
            args.push(stored_key(key)?.into());
            " AND aggregate_key=?"
        }
        None => "",
    };
    let is_seek = f.key.is_none();
    let (kind, scope) = match f.scope {
        AggregateScope::Any => ("extension_id=? AND kind=?", ""),
        AggregateScope::Global => (
            "extension_id=? AND kind=?",
            " AND session_soul_id IS NULL AND session_state_id IS NULL AND session_turn_state_id IS NULL
              AND session_turn_iteration_id IS NULL AND session_turn_iteration_block_id IS NULL
              AND session_turn_iteration_block_index IS NULL",
        ),
        AggregateScope::Session(session) => {
            args.push(session.into());
            let scope = " AND session_soul_id=?";
            if is_seek {
                ("+extension_id=? AND +kind=?", scope)
            } else {
                ("extension_id=? AND kind=?", scope)
            }
        }
        AggregateScope::Run(session, state) => {
            args.push(session.into());
            args.push(state.as_str().into());
            if is_seek {
                (
                    "+extension_id=? AND +kind=?",
                    " AND +session_soul_id=? AND session_turn_state_id=?",
                )
            } else {
                (
                    "extension_id=? AND kind=?",
                    " AND session_soul_id=? AND session_turn_state_id=?",
                )
            }
        }
    };
    let index = f.index.map_or("", |index| {
        let (field, value) = match index {
            IndexedBy::IdempotencyKey(value) => ("idempotency_key", value),
            IndexedBy::VoiceSession(value) => ("voice_session_id", value),
        };
        args.extend([field.into(), value.into()]);
        " AND EXISTS(SELECT 1 FROM json_each(index_data) WHERE key=? AND value=?)"
    });
    Ok([kind, key, scope, index])
}

pub(crate) fn delete(db: &Connection, f: &AggregateFilter<'_>) -> Result<usize> {
    let mut args = Args::new();
    let [kind, key, scope, index] = selection(f, &mut args)?;
    let sql = [
        "DELETE FROM extension_aggregate WHERE ",
        kind,
        key,
        scope,
        index,
    ]
    .concat();
    crate::execute_cached(db, &sql, params_from_iter(args))
}

/// The statement and values that read the aggregates of a filter, newest first.
pub(crate) fn read_sql<'a>(f: &AggregateFilter<'a>, limit: i64) -> Result<(String, Args<'a>)> {
    const HEAD: &str = text!("SELECT ", ROW.list, " FROM extension_aggregate WHERE ");
    let mut args = Args::new();
    args.push((!f.without_content).into());
    let [kind, key, scope, index] = selection(f, &mut args)?;
    args.push(limit.into());
    // For a key, too, SQLite would walk an extension in the order of the index. The rowid keeps
    // the order of rows of the same time equal for each index.
    let order = if f.key.is_some() {
        " ORDER BY +updated_at DESC,created_at DESC,rowid DESC LIMIT ?"
    } else {
        " ORDER BY updated_at DESC,created_at DESC,rowid DESC LIMIT ?"
    };
    Ok(([HEAD, kind, key, scope, index, order].concat(), args))
}

impl AggregateStore for SqliteStore {
    fn extension_aggregate_put(&self, input: &NewAggregate<'_>) -> vis_store::Result<()> {
        self.write(|db| put(db, input))
    }

    fn extension_aggregate_get(
        &self,
        f: &AggregateFilter<'_>,
    ) -> vis_store::Result<Option<Aggregate>> {
        self.read(|db| {
            let (sql, args) = read_sql(f, 1)?;
            one(db, &sql, params_from_iter(args), |r| ROW.row(r))
        })
    }

    fn extension_aggregate_list(
        &self,
        f: &AggregateFilter<'_>,
    ) -> vis_store::Result<Vec<Aggregate>> {
        self.read(|db| {
            let (sql, args) = read_sql(f, f.limit.map_or(-1, i64::from))?;
            match rows(db, &sql, params_from_iter(args), |r| ROW.row(r)) {
                Err(Error::Sqlite(rusqlite::Error::FromSqlConversionFailure(_, _, error)))
                    if f.kind == AggregateKind::ParkedStep =>
                {
                    Err(Error::Port(vis_store::Error::Codec(error)))
                }
                result => result,
            }
        })
    }

    fn extension_aggregate_delete(&self, f: &AggregateFilter<'_>) -> vis_store::Result<usize> {
        self.write(|db| delete(db, f))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row<'a>(kind: AggregateKind<'a>, key: &str, session: Option<&str>) -> NewAggregate<'a> {
        NewAggregate {
            kind,
            key: AggregateKey::Text(key.into()),
            index: None,
            content: None,
            session: session.map(Into::into),
            turn_state: None,
        }
    }

    #[test]
    fn damaged_step_bytes_are_codec_errors_not_database_failures() {
        let store = SqliteStore::memory().unwrap();
        let filter = AggregateFilter::of(AggregateKind::ParkedStep);
        let step = row(AggregateKind::ParkedStep, "1", None);
        store.extension_aggregate_put(&step).unwrap();
        store
            .write(|db| {
                db.execute(
                    "UPDATE extension_aggregate SET content=?1",
                    [&[1_u8, 2, 3][..]],
                )?;
                Ok(())
            })
            .unwrap();
        assert!(matches!(
            store.extension_aggregate_list(&filter),
            Err(vis_store::Error::Codec(_))
        ));
        store
            .write(|db| {
                db.execute_batch("DROP TABLE extension_aggregate")?;
                Ok(())
            })
            .unwrap();
        assert!(matches!(
            store.extension_aggregate_list(&filter),
            Err(vis_store::Error::Backend(_))
        ));
    }

    #[test]
    fn rows_of_the_same_time_come_newest_first_for_each_filter() {
        let store = SqliteStore::memory().unwrap();
        let kind = AggregateKind::State("example");
        let session = || {
            let input = NewSession {
                root: "/work".into(),
                ..Default::default()
            };
            store.session_create(&input).unwrap()
        };
        let (first, second) = (session(), session());
        for (key, session) in [("a", &first), ("b", &second), ("c", &first), ("a", &second)] {
            let row = row(kind, key, Some(session));
            store.extension_aggregate_put(&row).unwrap();
        }
        store
            .write(|db| {
                db.execute(
                    "UPDATE extension_aggregate SET created_at=1,updated_at=1",
                    [],
                )?;
                Ok(())
            })
            .unwrap();
        let keys = |scope: AggregateScope<'_>, key: Option<&str>| {
            let filter = AggregateFilter {
                key,
                scope,
                ..AggregateFilter::of(kind)
            };
            let found = store.extension_aggregate_list(&filter).unwrap();
            let newest = store.extension_aggregate_get(&filter).unwrap();
            assert_eq!(newest.as_ref(), found.first());
            let keys = found.into_iter().map(|row| row.key.unwrap());
            keys.collect::<String>()
        };
        let session = AggregateScope::Session;
        assert_eq!(keys(AggregateScope::Any, None), "acba");
        assert_eq!(keys(session(&first), None), "ca");
        assert_eq!(keys(session(&second), None), "ab");
        assert_eq!(keys(session(&second), Some("a")), "a");
        assert_eq!(keys(AggregateScope::Any, Some("a")), "aa");
        assert_eq!(keys(AggregateScope::Global, None), "");
    }
}
