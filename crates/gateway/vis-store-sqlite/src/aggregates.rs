use crate::columns::{Cells, Columns, columns, text};
use crate::types::*;
use crate::{Error, Result, SqliteStore, new_id, now_ms, one, packed_json, payload, rows};
use rusqlite::{Connection, params, params_from_iter, types::Value as Sql};
use serde_json::Value;
use vis_store::codec::{encode_aggregate_key, normalized_aggregate_state};

const SCOPE: Columns<AggregateScope> = columns!(AggregateScope {
    session_soul_id: "session_soul_id",
    session_state_id: "session_state_id" => Cells::id_or_none,
    session_turn_state_id: "session_turn_state_id" => Cells::id_or_none,
    iteration_id: "session_turn_iteration_id",
    iteration_form_index: "session_turn_iteration_block_index",
    iteration_block_id: "session_turn_iteration_block_id",
});
const ROW: Columns<Aggregate> = columns!(Aggregate {
    id: "id",
    extension_id: "extension_id",
    aggregate_key: "aggregate_key" => key,
    kind: "kind" => key,
    index_data: "index_data" => Cells::json,
    content: "content" => content,
    scope: SCOPE.list => SCOPE.read,
    created_at: "created_at",
    updated_at: "updated_at",
});

/// A key or a kind. An extension can use any JSON.
fn key(cells: &mut Cells<'_>) -> rusqlite::Result<Value> {
    Ok(cells.json()?.unwrap_or_default())
}

fn content(cells: &mut Cells<'_>) -> rusqlite::Result<Option<Value>> {
    cells.packed(|text| serde_json::from_slice(text))
}

const INSERT: &str =
    "INSERT INTO extension_aggregate(id,extension_id,aggregate_key,kind,index_data,content,
    session_soul_id,session_state_id,session_turn_state_id,session_turn_iteration_id,
    session_turn_iteration_block_index,session_turn_iteration_block_id,created_at,updated_at)
    VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?13) ";
const CREATE: &str = text!(INSERT, "RETURNING ", ROW.list);
const PUT: &str = text!(
    INSERT,
    "ON CONFLICT(extension_id,aggregate_key,kind,scope_key) DO UPDATE SET index_data=excluded.index_data,
        content=excluded.content,session_soul_id=excluded.session_soul_id,session_state_id=excluded.session_state_id,
        session_turn_state_id=excluded.session_turn_state_id,session_turn_iteration_id=excluded.session_turn_iteration_id,
        session_turn_iteration_block_index=excluded.session_turn_iteration_block_index,
        session_turn_iteration_block_id=excluded.session_turn_iteration_block_id,
        updated_at=max(excluded.updated_at,created_at) RETURNING ",
    ROW.list
);

pub(crate) fn put(db: &Connection, input: &NewAggregate, upsert: bool) -> Result<Aggregate> {
    if input.extension_id.trim().is_empty() {
        return Err(Error::Invalid("extension-aggregate/missing-extension-id"));
    }
    if input.kind.is_null() || input.aggregate_key.is_null() {
        return Err(Error::Invalid("extension-aggregate/missing-key-or-kind"));
    }
    let s = &input.scope;
    if s.iteration_id.is_none()
        && (s.iteration_form_index.is_some() || s.iteration_block_id.is_some())
    {
        return Err(Error::Invalid(
            "extension-aggregate/block-without-iteration",
        ));
    }
    let key = encode_aggregate_key(&input.aggregate_key)?;
    let kind = encode_aggregate_key(&input.kind)?;
    let content = if kind == "\"py-state\"" {
        input
            .content
            .as_ref()
            .map(normalized_aggregate_state)
            .transpose()?
            .map(|v| payload::pack(&v).map(Sql::Text))
            .transpose()?
    } else if input.extension_id == PARKED_STEP_OWNER && input.kind == PARKED_STEP_KIND {
        input.content.as_ref().map(packed_json::pack).transpose()?
    } else {
        input
            .content
            .as_ref()
            .map(|v| payload::pack(v).map(Sql::Text))
            .transpose()?
    };
    let sql = if upsert { PUT } else { CREATE };
    Ok(db.prepare_cached(sql)?.query_row(
        params![
            new_id(db)?,
            input.extension_id,
            key,
            kind,
            input
                .index_data
                .as_ref()
                .map(serde_json::to_string)
                .transpose()?,
            content,
            s.session_soul_id,
            s.session_state_id.as_ref().map(SessionStateId::as_str),
            s.session_turn_state_id.as_ref().map(TurnStateId::as_str),
            s.iteration_id,
            s.iteration_form_index,
            s.iteration_block_id,
            now_ms()
        ],
        |r| ROW.row(r),
    )?)
}

/// Save what a restart replays of one step. Nothing needs the row back, and to read it would
/// unpack the whole step.
pub(crate) fn put_replay(db: &Connection, step: &ReplayStep) -> Result<()> {
    crate::execute_cached(
        db,
        "INSERT INTO extension_aggregate(id,extension_id,aggregate_key,kind,content,session_soul_id,session_turn_state_id,created_at,updated_at)
         VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?8)",
        params![
            new_id(db)?,
            PARKED_STEP_OWNER,
            encode_aggregate_key(&Value::from(step.position.to_string()))?,
            encode_aggregate_key(&Value::from(PARKED_STEP_KIND))?,
            packed_json::column(&step.content),
            step.session,
            step.state.as_str(),
            now_ms()
        ],
    )?;
    Ok(())
}

/// The statement and values that delete the aggregates of a filter.
pub(crate) fn delete_sql(f: &AggregateFilter) -> Result<(String, Vec<Sql>)> {
    let (w, p) = selection(f)?;
    Ok((format!("DELETE FROM extension_aggregate{w}"), p))
}

/// The identity columns of a scope, the widest first.
fn scopes(s: &AggregateScope) -> [(&'static str, Option<&str>); 5] {
    [
        ("session_soul_id", s.session_soul_id.as_deref()),
        (
            "session_state_id",
            s.session_state_id.as_ref().map(SessionStateId::as_str),
        ),
        (
            "session_turn_state_id",
            s.session_turn_state_id.as_ref().map(TurnStateId::as_str),
        ),
        ("session_turn_iteration_id", s.iteration_id.as_deref()),
        (
            "session_turn_iteration_block_id",
            s.iteration_block_id.as_deref(),
        ),
    ]
}

fn narrowest_scope(s: &AggregateScope) -> Option<&'static str> {
    let given = |(column, id): (&'static str, Option<&str>)| id.map(|_| column);
    scopes(s).into_iter().rev().find_map(given)
}

fn selection(f: &AggregateFilter) -> Result<(String, Vec<Sql>)> {
    let mut clauses = Vec::new();
    let mut values = Vec::new();
    // One extension can keep a row for each turn of the account, and SQLite prefers the index of
    // extensions. A unary plus hides the other columns from the indexes, so the scope is the seek.
    let seek = narrowest_scope(&f.scope).filter(|_| f.id.is_none() && f.aggregate_key.is_none());
    let mut compare = |column: &str, v: Option<Sql>, exact: bool| {
        if let Some(v) = v {
            let hide = if seek.is_some_and(|seek| seek != column) {
                "+"
            } else {
                ""
            };
            clauses.push(format!("{hide}{column}=?"));
            values.push(v);
        } else if exact {
            clauses.push(format!("{column} IS NULL"));
        }
    };
    for (column, v) in [("id", &f.id), ("extension_id", &f.extension_id)] {
        compare(column, v.clone().map(Sql::Text), false);
    }
    for (column, v) in [("kind", &f.kind), ("aggregate_key", &f.aggregate_key)] {
        compare(
            column,
            v.as_ref()
                .map(encode_aggregate_key)
                .transpose()?
                .map(Sql::Text),
            false,
        );
    }
    let s = &f.scope;
    for (column, v) in scopes(s) {
        compare(column, v.map(|id| Sql::Text(id.into())), f.exact_scope);
    }
    compare(
        "session_turn_iteration_block_index",
        s.iteration_form_index.map(Sql::Integer),
        f.exact_scope,
    );
    for (k, v) in &f.index_data {
        clauses.push("EXISTS(SELECT 1 FROM json_each(index_data) WHERE key=? AND value=?)".into());
        values.push(k.clone().into());
        values.push(v.clone().into());
    }
    Ok((
        if clauses.is_empty() {
            String::new()
        } else {
            format!(" WHERE {}", clauses.join(" AND "))
        },
        values,
    ))
}

fn find(db: &Connection, f: &AggregateFilter) -> Result<Option<Aggregate>> {
    let (sql, p) = read_sql(f, 1)?;
    one(db, &sql, params_from_iter(p), |r| ROW.row(r))
}

/// The statement and values that read the aggregates of a filter, newest first.
pub(crate) fn read_sql(f: &AggregateFilter, limit: i64) -> Result<(String, Vec<Sql>)> {
    let (w, mut p) = selection(f)?;
    p.push(limit.into());
    p.push(f.offset.max(0).into());
    // For a key, too, SQLite would walk an extension in the order of the index. The rowid keeps
    // the order of rows of the same time equal for each index.
    let updated = if f.aggregate_key.is_some() {
        "+updated_at"
    } else {
        "updated_at"
    };
    Ok((
        format!(
            "SELECT {} FROM extension_aggregate{w} ORDER BY {updated} DESC,created_at DESC,rowid DESC LIMIT ? OFFSET ?",
            ROW.list
        ),
        p,
    ))
}

impl SqliteStore {
    pub fn extension_aggregate_create(&self, input: &NewAggregate) -> vis_store::Result<Aggregate> {
        self.write(|db| put(db, input, false))
    }

    /// A retry can call the edit again. Do not perform external effects here.
    pub fn extension_aggregate_swap(
        &self,
        input: &NewAggregate,
        mut edit: impl FnMut(Option<&Value>) -> Result<Option<Value>>,
    ) -> vis_store::Result<Aggregate> {
        self.write(|db| {
            let current = find(
                db,
                &AggregateFilter {
                    extension_id: Some(input.extension_id.clone()),
                    aggregate_key: Some(input.aggregate_key.clone()),
                    kind: Some(input.kind.clone()),
                    scope: input.scope.clone(),
                    exact_scope: true,
                    ..Default::default()
                },
            )?;
            let mut input = input.clone();
            input.content = edit(current.as_ref().and_then(|v| v.content.as_ref()))?;
            if input.index_data.is_none() {
                input.index_data = current.and_then(|v| v.index_data);
            }
            put(db, &input, true)
        })
    }
}

impl AggregateStore for SqliteStore {
    fn extension_aggregate_put(&self, input: &NewAggregate) -> vis_store::Result<Aggregate> {
        self.write(|db| put(db, input, true))
    }

    fn extension_aggregate_get(&self, f: &AggregateFilter) -> vis_store::Result<Option<Aggregate>> {
        self.read(|db| find(db, f))
    }

    fn extension_aggregate_list(&self, f: &AggregateFilter) -> vis_store::Result<Vec<Aggregate>> {
        self.read(|db| {
            let (sql, p) = read_sql(f, f.limit.map_or(100, |n| if n > 0 { n } else { -1 }))?;
            match rows(db, &sql, params_from_iter(p), |r| ROW.row(r)) {
                Err(Error::Sqlite(rusqlite::Error::FromSqlConversionFailure(_, _, error)))
                    if f.extension_id.as_deref() == Some(PARKED_STEP_OWNER)
                        && f.kind.as_ref().and_then(Value::as_str) == Some(PARKED_STEP_KIND) =>
                {
                    Err(Error::Port(vis_store::Error::Codec(error)))
                }
                result => result,
            }
        })
    }

    fn extension_aggregate_delete(&self, f: &AggregateFilter) -> vis_store::Result<usize> {
        let (sql, p) = delete_sql(f)?;
        self.write(|db| Ok(db.execute(&sql, params_from_iter(&p))?))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn damaged_step_bytes_are_codec_errors_not_database_failures() {
        let store = SqliteStore::memory().unwrap();
        let filter = AggregateFilter {
            extension_id: Some(PARKED_STEP_OWNER.into()),
            kind: Some(Value::from(PARKED_STEP_KIND)),
            ..Default::default()
        };
        let step = store
            .extension_aggregate_put(&NewAggregate {
                extension_id: PARKED_STEP_OWNER.into(),
                aggregate_key: Value::from("1"),
                kind: Value::from(PARKED_STEP_KIND),
                index_data: None,
                content: None,
                scope: Default::default(),
            })
            .unwrap();
        for bad in [Sql::Text("}".into()), Sql::Blob(vec![1, 2, 3])] {
            store
                .write(|db| {
                    db.execute(
                        "UPDATE extension_aggregate SET content=?1 WHERE id=?2",
                        (&bad, &step.id),
                    )?;
                    Ok(())
                })
                .unwrap();
            assert!(matches!(
                store.extension_aggregate_list(&filter),
                Err(vis_store::Error::Codec(_))
            ));
        }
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
        let session = || {
            let input = NewSession {
                root: "/work".into(),
                ..Default::default()
            };
            Some(store.session_create(&input).unwrap())
        };
        let (first, second) = (session(), session());
        for (key, session) in [("a", &first), ("b", &second), ("c", &first), ("a", &second)] {
            store
                .extension_aggregate_put(&NewAggregate {
                    extension_id: "state".into(),
                    aggregate_key: key.into(),
                    kind: "kind".into(),
                    index_data: None,
                    content: None,
                    scope: AggregateScope {
                        session_soul_id: session.clone(),
                        ..Default::default()
                    },
                })
                .unwrap();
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
        let keys = |session: &Option<String>, key: Option<&str>| {
            let filter = AggregateFilter {
                extension_id: Some("state".into()),
                kind: Some("kind".into()),
                aggregate_key: key.map(Into::into),
                scope: AggregateScope {
                    session_soul_id: session.clone(),
                    ..Default::default()
                },
                ..Default::default()
            };
            let found = store.extension_aggregate_list(&filter).unwrap();
            let newest = store.extension_aggregate_get(&filter).unwrap();
            assert_eq!(newest.as_ref(), found.first());
            found
                .into_iter()
                .map(|row| row.aggregate_key.as_str().unwrap().to_owned())
                .collect::<String>()
        };
        assert_eq!(keys(&None, None), "acba");
        assert_eq!(keys(&first, None), "ca");
        assert_eq!(keys(&second, None), "ab");
        assert_eq!(keys(&second, Some("a")), "a");
        assert_eq!(keys(&None, Some("a")), "aa");
    }
}
