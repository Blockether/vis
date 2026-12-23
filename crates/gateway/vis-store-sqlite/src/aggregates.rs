use crate::types::*;
use crate::{
    Error, Result, SqliteStore, json_col, new_id, now_ms, one, packed_json, payload, rows,
};
use rusqlite::{Connection, Row, params, params_from_iter, types::Value as Sql};
use serde_json::Value;
use vis_store::codec::{encode_aggregate_key, normalized_aggregate_state};

fn row(r: &Row<'_>) -> rusqlite::Result<Aggregate> {
    Ok(Aggregate {
        id: r.get("id")?,
        extension_id: r.get("extension_id")?,
        aggregate_key: json_col(r, "aggregate_key")?.unwrap_or(Value::Null),
        kind: json_col(r, "kind")?.unwrap_or(Value::Null),
        index_data: json_col(r, "index_data")?,
        content: packed_json::json(r, "content")?,
        scope: AggregateScope {
            session_soul_id: r.get("session_soul_id")?,
            session_state_id: r.get("session_state_id")?,
            session_turn_state_id: r.get("session_turn_state_id")?,
            iteration_id: r.get("session_turn_iteration_id")?,
            iteration_form_index: r.get("session_turn_iteration_block_index")?,
            iteration_block_id: r.get("session_turn_iteration_block_id")?,
        },
        created_at: r.get("created_at")?,
        updated_at: r.get("updated_at")?,
    })
}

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
    let sql=format!("INSERT INTO extension_aggregate(id,extension_id,aggregate_key,kind,index_data,content,session_soul_id,session_state_id,session_turn_state_id,session_turn_iteration_id,session_turn_iteration_block_index,session_turn_iteration_block_id,created_at,updated_at)
        VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?13) {} RETURNING *",if upsert {"ON CONFLICT(extension_id,aggregate_key,kind,scope_key) DO UPDATE SET index_data=excluded.index_data,content=excluded.content,session_soul_id=excluded.session_soul_id,
        session_state_id=excluded.session_state_id,session_turn_state_id=excluded.session_turn_state_id,session_turn_iteration_id=excluded.session_turn_iteration_id,
        session_turn_iteration_block_index=excluded.session_turn_iteration_block_index,session_turn_iteration_block_id=excluded.session_turn_iteration_block_id,updated_at=max(excluded.updated_at,created_at)"} else {""});
    Ok(db.query_row(
        &sql,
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
            s.session_state_id,
            s.session_turn_state_id,
            s.iteration_id,
            s.iteration_form_index,
            s.iteration_block_id,
            now_ms()
        ],
        row,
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
            step.state,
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

fn selection(f: &AggregateFilter) -> Result<(String, Vec<Sql>)> {
    let mut clauses = Vec::new();
    let mut values = Vec::new();
    let mut compare = |column: &str, v: Option<Sql>, exact: bool| {
        if let Some(v) = v {
            clauses.push(format!("{column}=?"));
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
    for (column, v) in [
        ("session_soul_id", &s.session_soul_id),
        ("session_state_id", &s.session_state_id),
        ("session_turn_state_id", &s.session_turn_state_id),
        ("session_turn_iteration_id", &s.iteration_id),
        ("session_turn_iteration_block_id", &s.iteration_block_id),
    ] {
        compare(column, v.clone().map(Sql::Text), f.exact_scope);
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
    let (w, mut p) = selection(f)?;
    p.push(f.offset.max(0).into());
    one(
        db,
        &format!(
            "SELECT * FROM extension_aggregate{w} ORDER BY updated_at DESC,created_at DESC LIMIT 1 OFFSET ?"
        ),
        params_from_iter(p),
        row,
    )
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
        let (w, mut p) = selection(f)?;
        p.push(f.limit.map_or(100, |n| if n > 0 { n } else { -1 }).into());
        p.push(f.offset.max(0).into());
        self.read(|db| {
            let sql = format!("SELECT * FROM extension_aggregate{w} ORDER BY updated_at DESC,created_at DESC LIMIT ? OFFSET ?");
            match rows(db, &sql, params_from_iter(p), row) {
                Err(Error::Sqlite(rusqlite::Error::FromSqlConversionFailure(_, _, error)))
                    if f.extension_id.as_deref() == Some(PARKED_STEP_OWNER)
                        && f.kind.as_ref().and_then(Value::as_str) == Some(PARKED_STEP_KIND) => {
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
}
