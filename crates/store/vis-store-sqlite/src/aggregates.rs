use crate::{
    Error, Result, SqliteStore, column_error, json_col, new_id, now_ms, one, payload, rows,
};
use rusqlite::{Connection, Row, params, params_from_iter, types::Value as Sql};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use vis_codec::{
    storage::{self, StoredValue as S, TextTag},
    wire::{self, EngineValue as E, Key},
};

#[derive(Clone, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct AggregateScope {
    pub session_soul_id: Option<String>,
    pub session_state_id: Option<String>,
    pub session_turn_state_id: Option<String>,
    pub iteration_id: Option<String>,
    pub iteration_form_index: Option<i64>,
    pub iteration_block_id: Option<String>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct NewAggregate {
    pub extension_id: String,
    pub aggregate_key: S,
    pub kind: S,
    pub index_data: Option<Value>,
    pub content: Option<S>,
    pub scope: AggregateScope,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Aggregate {
    pub id: String,
    pub extension_id: String,
    pub aggregate_key: Value,
    pub kind: Value,
    pub index_data: Option<Value>,
    pub content: Option<S>,
    pub scope: AggregateScope,
    pub created_at: i64,
    pub updated_at: i64,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct AggregateFilter {
    pub id: Option<String>,
    pub extension_id: Option<String>,
    pub aggregate_key: Option<S>,
    pub kind: Option<S>,
    pub scope: AggregateScope,
    pub exact_scope: bool,
    pub index_data: std::collections::BTreeMap<String, String>,
    pub limit: Option<i64>,
    pub offset: i64,
}

/// Convert JSON to an aggregate payload with string map keys.
pub fn aggregate_content_from_json(value: &Value) -> S {
    payload::typed(value, false)
}

/// Convert an aggregate payload to JSON for a host service.
pub fn aggregate_content_to_json(value: S) -> Result<Value> {
    payload::project(value)
}

pub fn encode_aggregate_key(value: &S) -> Result<String> {
    Ok(wire::aggregate_json_str(&normalize(value)?)?)
}

fn normalize(v: &S) -> Result<E> {
    let seq = |items: &[S]| items.iter().map(normalize).collect::<Result<Vec<_>>>();
    let invalid = || Error::Wire(wire::Error::AggregateValue);
    Ok(match v {
        S::Null => E::Json(Value::Null),
        S::Bool(v) => E::Json((*v).into()),
        S::String(v) => E::Text(v.clone()),
        S::Integer(v) => E::Json((*v).into()),
        S::I8(v) => E::Json((*v).into()),
        S::I16(v) => E::Json((*v).into()),
        S::I32(v) => E::Json((*v).into()),
        S::Char(v) => E::Text(
            char::from_u32(u32::from(*v))
                .ok_or_else(invalid)?
                .to_string(),
        ),
        S::Keyword(ns, name) | S::Symbol(ns, name) => {
            E::Named(payload::name(ns.clone(), name.clone()))
        }
        S::Tagged(TextTag::Uuid, n) => E::Text(n.clone()),
        S::Tagged(TextTag::BigInt | TextTag::Decimal, n) => E::Decimal(n.clone()),
        S::F32(v) => E::F32(f32::from_bits(*v)),
        S::F64(v) => E::F64(f64::from_bits(*v)),
        S::Vector(items) | S::List(items) | S::Queue(items) => E::Array(seq(items)?),
        S::Set(items) | S::SortedSet(items) => E::Set(seq(items)?),
        S::Map(items) | S::SortedMap(items) => E::Map(
            items
                .iter()
                .map(|(key, value)| Ok((map_key(key)?, normalize(value)?)))
                .collect::<Result<_>>()?,
        ),
        S::Entry(pair) => E::Array(vec![normalize(&pair.0)?, normalize(&pair.1)?]),
        S::Metadata(pair) => return normalize(&pair.1),
        _ => return Err(invalid()),
    })
}

fn map_key(v: &S) -> Result<Key> {
    Ok(match v {
        S::Null => Key::Null,
        S::String(s) => Key::String(s.clone()),
        S::Keyword(ns, s) | S::Symbol(ns, s) => Key::Named(payload::name(ns.clone(), s.clone())),
        S::Bool(v) => Key::Other(v.to_string()),
        S::Integer(v) => Key::Other(v.to_string()),
        _ => Key::Other(match normalize(v)? {
            E::Text(s) | E::Decimal(s) => s,
            E::Json(v) => v.to_string(),
            v @ (E::F32(_) | E::F64(_)) => wire::aggregate_json_str(&v)?,
            _ => return Err(Error::Wire(wire::Error::AggregateValue)),
        }),
    })
}

fn row(r: &Row<'_>) -> rusqlite::Result<Aggregate> {
    Ok(Aggregate {
        id: r.get("id")?,
        extension_id: r.get("extension_id")?,
        aggregate_key: json_col(r, "aggregate_key")?.unwrap_or(Value::Null),
        kind: json_col(r, "kind")?.unwrap_or(Value::Null),
        index_data: json_col(r, "index_data")?,
        content: r
            .get::<_, Option<Vec<u8>>>("content")?
            .map(|v| payload::unpack(&v))
            .transpose()
            .map_err(|e| column_error(r, "content", e))?,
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
    if matches!(input.kind, S::Null) || matches!(input.aggregate_key, S::Null) {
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
            .map(normalized_state)
            .transpose()?
            .map(|v| storage::pack(&v))
            .transpose()?
    } else {
        input.content.as_ref().map(storage::pack).transpose()?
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

// Preserve numeric source types during normalization; the TEXT identifier writer is separate.
fn normalized_state(v: &S) -> Result<S> {
    Ok(match v {
        S::Map(items) | S::SortedMap(items) => {
            let mut out = Vec::new();
            for (key, value) in items {
                let key = match map_key(key)? {
                    Key::Null => "null".into(),
                    Key::String(k) | Key::Named(k) | Key::Other(k) => k,
                };
                out.push((key, normalized_state(value)?));
            }
            out.sort_by(|a, b| a.0.encode_utf16().cmp(b.0.encode_utf16()));
            if let Some(key) = out.windows(2).find_map(|pair| match pair {
                [a, b] if a.0 == b.0 => Some(a.0.clone()),
                _ => None,
            }) {
                return Err(Error::Wire(wire::Error::AggregateKeyConflict(key)));
            }
            S::Map(out.into_iter().map(|(k, v)| (S::String(k), v)).collect())
        }
        S::Set(items) | S::SortedSet(items) => {
            let mut out = items
                .iter()
                .map(|v| Ok((encode_aggregate_key(v)?, normalized_state(v)?)))
                .collect::<Result<Vec<_>>>()?;
            out.sort_by(|a, b| a.0.encode_utf16().cmp(b.0.encode_utf16()));
            S::Vector(out.into_iter().map(|(_, v)| v).collect())
        }
        S::Vector(items) | S::List(items) | S::Queue(items) => {
            S::Vector(items.iter().map(normalized_state).collect::<Result<_>>()?)
        }
        S::Entry(pair) => S::Vector(vec![normalized_state(&pair.0)?, normalized_state(&pair.1)?]),
        S::Metadata(pair) => return normalized_state(&pair.1),
        other => match normalize(other)? {
            E::Text(s) | E::Named(s) => S::String(s),
            value => {
                wire::aggregate_json_str(&value)?;
                other.clone()
            }
        },
    })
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
    pub fn extension_aggregate_create(&self, input: &NewAggregate) -> Result<Aggregate> {
        self.write(|db| put(db, input, false))
    }
    pub fn extension_aggregate_put(&self, input: &NewAggregate) -> Result<Aggregate> {
        self.write(|db| put(db, input, true))
    }
    pub fn extension_aggregate_get(&self, f: &AggregateFilter) -> Result<Option<Aggregate>> {
        self.read(|db| find(db, f))
    }
    pub fn extension_aggregate_list(&self, f: &AggregateFilter) -> Result<Vec<Aggregate>> {
        let (w, mut p) = selection(f)?;
        p.push(f.limit.map_or(100, |n| if n > 0 { n } else { -1 }).into());
        p.push(f.offset.max(0).into());
        self.read(|db|rows(db,&format!("SELECT * FROM extension_aggregate{w} ORDER BY updated_at DESC,created_at DESC LIMIT ? OFFSET ?"),params_from_iter(p),row))
    }
    pub fn extension_aggregate_delete(&self, f: &AggregateFilter) -> Result<usize> {
        let (sql, p) = delete_sql(f)?;
        self.write(|db| Ok(db.execute(&sql, params_from_iter(&p))?))
    }
    /// A retry can call the edit again. Do not perform external effects here.
    pub fn extension_aggregate_swap(
        &self,
        input: &NewAggregate,
        mut edit: impl FnMut(Option<&S>) -> Result<Option<S>>,
    ) -> Result<Aggregate> {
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
