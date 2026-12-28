//! Synchronous native storage. Call on the host's store thread.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

mod activity;
#[cfg(feature = "authority")]
pub mod admission;
mod agents;
mod aggregates;
pub mod artifacts;
mod attachments;
#[cfg(feature = "authority")]
pub mod authority;
mod automation;
mod checkpoints;
mod cipher;
mod connection;
mod council;
#[cfg(feature = "authority")]
pub mod credentials;
#[cfg(feature = "authority")]
pub mod federation;
mod forks;
mod fts_rebuild;
mod history;
mod iterations;
mod maintenance;
mod messages;
mod navigation;
#[cfg(feature = "authority")]
pub mod ownership;
mod packed_json;
mod payload;
mod payload_maintenance;
mod private;
#[cfg(feature = "authority")]
pub mod profiles;
mod queue;
mod request_data;
mod roots;
mod search;
mod secrets;
mod transcript_search;

mod sessions;
mod settings;
mod snapshot;
mod snapshot_plan;
pub mod spaces;
#[cfg(feature = "authority")]
pub mod steering;
mod steps;
mod tasks;
mod turns;
mod usage;

pub use connection::{GENERATION, SchemaError, SqliteStore};
use vis_store::StoreVersion;

/// The row types of the storage port, with the local error type of this crate.
pub(crate) mod types {
    pub(crate) use vis_store::*;
}
use rusqlite::{Connection, OptionalExtension, Params, Row, RowIndex};
use std::fmt;
use types::*;

#[derive(Debug)]
pub enum Error {
    Sqlite(rusqlite::Error),
    Io(std::io::Error),
    Json(serde_json::Error),
    Wire(vis_codec::wire::Error),
    Schema(SchemaError),
    Invalid(&'static str),
    /// Another write won.
    Conflict(Conflict),
    /// An error of a caller step, returned without change.
    Port(vis_store::Error),
    Closed,
}

impl Error {
    /// Whether SQLite rejected the statement because of a constraint.
    pub fn is_constraint_violation(&self) -> bool {
        matches!(self, Self::Sqlite(error)
            if error.sqlite_error_code() == Some(rusqlite::ErrorCode::ConstraintViolation))
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Sqlite(error) => error.fmt(f),
            Self::Io(error) => error.fmt(f),
            Self::Json(error) => error.fmt(f),
            Self::Wire(error) => error.fmt(f),
            Self::Schema(error) => f.write_str(error.message()),
            Self::Invalid(message) => f.write_str(message),
            Self::Conflict(conflict) => vis_store::Error::Conflict(*conflict).fmt(f),
            Self::Port(error) => error.fmt(f),
            Self::Closed => f.write_str("The SQLite store is closed."),
        }
    }
}

impl std::error::Error for Error {}

impl From<vis_store::Error> for Error {
    fn from(error: vis_store::Error) -> Self {
        Self::Port(error)
    }
}

impl From<Error> for vis_store::Error {
    #[cold]
    fn from(error: Error) -> Self {
        if error.is_constraint_violation() {
            return Self::Conflict(Conflict::Constraint);
        }
        match error {
            Error::Port(error) => error,
            Error::Conflict(conflict) => Self::Conflict(conflict),
            Error::Invalid(message) => Self::Invalid(message),
            Error::Closed => Self::Closed,
            Error::Io(error) => Self::Io(error),
            Error::Json(error) => Self::Codec(Box::new(error)),
            Error::Wire(error) => Self::Codec(Box::new(error)),
            Error::Sqlite(error)
                if error.sqlite_error_code() == Some(rusqlite::ErrorCode::DiskFull) =>
            {
                Self::Io(std::io::ErrorKind::StorageFull.into())
            }
            error @ (Error::Sqlite(_) | Error::Schema(_)) => Self::backend(error),
        }
    }
}

macro_rules! from_error {
    ($kind:ident, $ty:ty) => {
        impl From<$ty> for Error {
            fn from(error: $ty) -> Self {
                Self::$kind(error)
            }
        }
    };
}
from_error!(Sqlite, rusqlite::Error);
from_error!(Io, std::io::Error);
from_error!(Json, serde_json::Error);
from_error!(Wire, vis_codec::wire::Error);

pub type Result<T> = std::result::Result<T, Error>;

/// Read a turn status column.
fn turn_status(row: &Row<'_>, column: impl RowIndex) -> rusqlite::Result<TurnStatus> {
    parse_turn_status(&row.get::<_, String>(column)?)
}

/// Read the status column of a turn that a row may not have.
fn latest_turn_status(
    row: &Row<'_>,
    column: impl RowIndex,
) -> rusqlite::Result<Option<TurnStatus>> {
    let status: Option<String> = row.get(column)?;
    status.as_deref().map(parse_turn_status).transpose()
}

fn parse_turn_status(status: &str) -> rusqlite::Result<TurnStatus> {
    status.parse().map_err(|_| rusqlite::Error::InvalidQuery)
}

fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |time| time.as_millis() as i64)
}

// Keep preparation and stepping out of each row decoder.
type RowMap<'a> = dyn FnMut(&Row<'_>) -> rusqlite::Result<()> + 'a;

fn one<T>(
    db: &Connection,
    sql: &str,
    params: impl Params,
    mut map: impl FnMut(&Row<'_>) -> rusqlite::Result<T>,
) -> Result<Option<T>> {
    let mut value = None;
    select_one(db, sql, params, &mut |row| {
        value = Some(map(row)?);
        Ok(())
    })?;
    Ok(value)
}

#[inline(never)]
fn select_one(db: &Connection, sql: &str, params: impl Params, map: &mut RowMap<'_>) -> Result<()> {
    db.prepare_cached(sql)?.query_row(params, map).optional()?;
    Ok(())
}

fn rows<T>(
    db: &Connection,
    sql: &str,
    params: impl Params,
    mut map: impl FnMut(&Row<'_>) -> rusqlite::Result<T>,
) -> Result<Vec<T>> {
    let mut values = Vec::new();
    select_rows(db, sql, params, &mut |row| {
        values.push(map(row)?);
        Ok(())
    })?;
    Ok(values)
}

#[inline(never)]
fn select_rows(
    db: &Connection,
    sql: &str,
    params: impl Params,
    map: &mut RowMap<'_>,
) -> Result<()> {
    let mut statement = db.prepare_cached(sql)?;
    let mut cursor = statement.query(params)?;
    while let Some(row) = cursor.next()? {
        map(row)?;
    }
    Ok(())
}

fn execute_cached(db: &Connection, sql: &str, params: impl Params) -> Result<usize> {
    Ok(db.prepare_cached(sql)?.execute(params)?)
}

fn new_id(db: &Connection) -> Result<String> {
    Ok(db
        .prepare_cached(
            "SELECT lower(hex(randomblob(4)) || '-' || hex(randomblob(2)) || '-4' ||
        substr(hex(randomblob(2)),2) || '-' || substr('89ab', (random() & 3) + 1, 1) ||
        substr(hex(randomblob(2)),2) || '-' || hex(randomblob(6)))",
        )?
        .query_row([], |r| r.get(0))?)
}

fn json_col<T: serde::de::DeserializeOwned>(
    r: &Row<'_>,
    column: &str,
) -> rusqlite::Result<Option<T>> {
    let raw: Option<String> = r.get(column)?;
    raw.as_deref()
        .map(serde_json::from_str)
        .transpose()
        .map_err(|error| {
            rusqlite::Error::FromSqlConversionFailure(
                r.as_ref().column_index(column).unwrap_or(0),
                rusqlite::types::Type::Text,
                Box::new(error),
            )
        })
}

fn column_error(
    r: &Row<'_>,
    col: &str,
    error: impl std::error::Error + Send + Sync + 'static,
) -> rusqlite::Error {
    let index = r.as_ref().column_index(col).unwrap_or(0);
    let kind = r
        .get_ref(index)
        .map_or(rusqlite::types::Type::Null, |v| v.data_type());
    rusqlite::Error::FromSqlConversionFailure(index, kind, Box::new(error))
}
/// A word of a closed list. A word that the contract does not have is an error of the column.
fn read_word<T>(
    r: &Row<'_>,
    col: &str,
    from_wire: fn(&str) -> Option<T>,
) -> rusqlite::Result<Option<T>> {
    let text = r.get_ref(col)?.as_str_or_null();
    let Some(text) = text.map_err(|error| column_error(r, col, error))? else {
        return Ok(None);
    };
    from_wire(text).map(Some).ok_or_else(|| {
        let message = format!("Unknown word {text:?} in column {col}.");
        column_error(r, col, std::io::Error::other(message))
    })
}

fn blob_text(r: &Row<'_>, col: &str) -> rusqlite::Result<Option<String>> {
    r.get(col)
}

mod schema;
mod sql;

#[cfg(test)]
mod read_cost_tests;
#[cfg(test)]
mod stored_words_tests;

#[cfg(test)]
mod query_tests {
    use super::*;

    #[test]
    fn full_database_reports_storage_full() {
        let db = Connection::open_in_memory().unwrap();
        db.execute_batch("CREATE TABLE t(data); PRAGMA max_page_count=2;")
            .unwrap();
        let error = db
            .execute("INSERT INTO t VALUES(zeroblob(100000))", [])
            .unwrap_err();
        assert!(
            matches!(vis_store::Error::from(Error::Sqlite(error)), vis_store::Error::Io(e) if e.kind() == std::io::ErrorKind::StorageFull)
        );
    }

    #[test]
    fn one_stops_after_the_first_row() {
        let db = Connection::open_in_memory().unwrap();
        let sql = "SELECT ?1 UNION ALL SELECT 'not an integer'";
        assert_eq!(
            one(&db, sql, [3], |row| row.get::<_, i64>(0)).unwrap(),
            Some(3)
        );
        assert_eq!(
            one(&db, "SELECT 1 WHERE 0", [], |row| row.get::<_, i64>(0)).unwrap(),
            None
        );
    }

    #[test]
    fn mapped_rows_stop_at_an_error_and_release_the_statement() {
        let db = Connection::open_in_memory().unwrap();
        let sql = "SELECT ?1 UNION ALL SELECT ?2 UNION ALL SELECT ?3";
        let mut count = 0;
        let result = rows(&db, sql, rusqlite::params![2, "bad", 3], |row| {
            count += 1;
            row.get::<_, i64>(0)
        });
        assert!(matches!(
            result,
            Err(Error::Sqlite(rusqlite::Error::InvalidColumnType(..)))
        ));
        assert_eq!(count, 2);
        assert_eq!(
            rows(&db, sql, [4, 5, 6], |row| row.get::<_, i64>(0)).unwrap(),
            [4, 5, 6]
        );
    }
}
