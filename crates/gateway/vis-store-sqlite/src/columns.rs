//! One place for the columns of a row and their reader.
//!
//! `columns!` makes the list of a `SELECT` and the reader of its cells from the same lines, so a
//! field cannot get the cell of another column. The reader goes by position: a search for the name
//! of each column is a text comparison for each field of each row.

use crate::Result;
use rusqlite::{
    Connection, Params, Row,
    types::{FromSql, FromSqlError, ValueRef},
};
use serde::de::DeserializeOwned;
use serde_json::Value;
use std::collections::BTreeMap;

/// The cells of a row, from left to right.
pub(crate) struct Cells<'r> {
    row: &'r Row<'r>,
    /// The number of cells that are read.
    read: usize,
}

impl<'r> Cells<'r> {
    pub(crate) fn new(row: &'r Row<'r>) -> Self {
        Self { row, read: 0 }
    }

    fn place(&mut self) -> usize {
        let place = self.read;
        self.read = place.saturating_add(1);
        place
    }

    /// The next cell.
    pub(crate) fn get<T: FromSql>(&mut self) -> rusqlite::Result<T> {
        let place = self.place();
        self.row.get(place)
    }

    /// The next cell without a copy.
    pub(crate) fn raw(&mut self) -> rusqlite::Result<ValueRef<'r>> {
        let place = self.place();
        self.row.get_ref(place)
    }

    /// The text of the next cell without a copy.
    pub(crate) fn text(&mut self) -> rusqlite::Result<Option<&'r str>> {
        let cell = self.raw()?;
        cell.as_str_or_null().map_err(|error| self.refuse(error))
    }

    /// The next cell as an ID type.
    pub(crate) fn id<T: From<String>>(&mut self) -> rusqlite::Result<T> {
        self.get::<String>().map(T::from)
    }

    /// The same for a cell that can be empty.
    pub(crate) fn id_or_none<T: From<String>>(&mut self) -> rusqlite::Result<Option<T>> {
        Ok(self.get::<Option<String>>()?.map(T::from))
    }

    /// The next cell, a word of a closed list. A word that the contract does not have is an error.
    pub(crate) fn word<T>(
        &mut self,
        from_wire: fn(&str) -> Option<T>,
    ) -> rusqlite::Result<Option<T>> {
        let Some(text) = self.text()? else {
            return Ok(None);
        };
        let unknown = || self.refuse(std::io::Error::other(format!("Unknown word {text:?}.")));
        from_wire(text).map(Some).ok_or_else(unknown)
    }

    /// The JSON value of the next cell.
    pub(crate) fn json<T: DeserializeOwned>(&mut self) -> rusqlite::Result<Option<T>> {
        self.parse(serde_json::from_str)
    }

    /// The same for a list. An empty cell is an empty list.
    pub(crate) fn list<T: DeserializeOwned>(&mut self) -> rusqlite::Result<Vec<T>> {
        Ok(self.json()?.unwrap_or_default())
    }

    /// The same for a cell that an older gateway can have written in a shape that only `older`
    /// reads.
    pub(crate) fn json_or<T: DeserializeOwned>(
        &mut self,
        older: impl FnOnce(Value) -> Option<T>,
    ) -> rusqlite::Result<Option<T>> {
        let read = |text| {
            serde_json::from_str(text)
                .map(Some)
                .or_else(|_| serde_json::from_str(text).map(older))
        };
        Ok(self.parse(read)?.flatten())
    }

    /// The same for a list whose rows `older` reads one by one. Another value is no list.
    pub(crate) fn rows_or<T: DeserializeOwned>(
        &mut self,
        older: fn(Value) -> Option<T>,
    ) -> rusqlite::Result<Option<Vec<T>>> {
        self.json_or(|rows| {
            let Value::Array(rows) = rows else {
                return None;
            };
            Some(rows.into_iter().filter_map(older).collect())
        })
    }

    /// What `parse` makes of the text of the next cell.
    pub(crate) fn parse<T, E: std::error::Error + Send + Sync + 'static>(
        &mut self,
        parse: impl FnOnce(&'r str) -> std::result::Result<T, E>,
    ) -> rusqlite::Result<Option<T>> {
        let text = self.text()?;
        let value = text.map(parse).transpose();
        value.map_err(|error| self.refuse(error))
    }

    /// What `parse` makes of the JSON text of the next cell, which can be a Zstandard frame.
    pub(crate) fn packed<T>(
        &mut self,
        parse: impl FnOnce(&[u8]) -> serde_json::Result<T>,
    ) -> rusqlite::Result<Option<T>> {
        let cell = self.raw()?;
        self.unpack(cell, parse)
    }

    /// The same for the cell that was read last.
    pub(crate) fn unpack<T>(
        &self,
        cell: ValueRef<'_>,
        parse: impl FnOnce(&[u8]) -> serde_json::Result<T>,
    ) -> rusqlite::Result<Option<T>> {
        let value = match cell {
            ValueRef::Null => return Ok(None),
            ValueRef::Text(text) => parse(text),
            ValueRef::Blob(frame) => {
                let text = crate::packed_json::unpack(frame).map_err(|error| self.refuse(error))?;
                parse(&text)
            }
            ValueRef::Integer(_) | ValueRef::Real(_) => {
                return Err(self.refuse(FromSqlError::InvalidType));
            }
        };
        value.map(Some).map_err(|error| self.refuse(error))
    }

    /// The text of the cell that was read last, which can be a Zstandard frame.
    pub(crate) fn unpack_text(&self, cell: ValueRef<'_>) -> rusqlite::Result<Option<String>> {
        let text = match cell {
            ValueRef::Null => return Ok(None),
            ValueRef::Text(text) => text.to_vec(),
            ValueRef::Blob(frame) => {
                crate::packed_json::unpack(frame).map_err(|error| self.refuse(error))?
            }
            ValueRef::Integer(_) | ValueRef::Real(_) => {
                return Err(self.refuse(FromSqlError::InvalidType));
            }
        };
        let text = String::from_utf8(text);
        text.map(Some).map_err(|error| self.refuse(error))
    }

    /// The columns of a joined row, which are the last ones of the query. When the join found no
    /// row, all of them are empty.
    pub(crate) fn joined<T>(
        &mut self,
        is_found: bool,
        columns: &Columns<T>,
    ) -> rusqlite::Result<Option<T>> {
        if is_found {
            return (columns.read)(self).map(Some);
        }
        self.read = self.row.as_ref().column_count();
        Ok(None)
    }

    /// Check that the query has no more columns than its reader.
    pub(crate) fn end(&self) {
        debug_assert_eq!(
            self.read,
            self.row.as_ref().column_count(),
            "a column of the query has no field"
        );
    }

    /// The error of the cell that was read last.
    pub(crate) fn refuse(
        &self,
        error: impl std::error::Error + Send + Sync + 'static,
    ) -> rusqlite::Error {
        let place = self.read.saturating_sub(1);
        let kind = self.row.get_ref(place);
        let kind = kind.map_or(rusqlite::types::Type::Null, |cell| cell.data_type());
        rusqlite::Error::FromSqlConversionFailure(place, kind, Box::new(error))
    }
}

type Reader<T> = fn(&mut Cells<'_>) -> rusqlite::Result<T>;

/// The columns of `T` in a `SELECT`, and the reader of their cells. Made by `columns!`.
pub(crate) struct Columns<T> {
    pub(crate) list: &'static str,
    pub(crate) read: Reader<T>,
}

impl<T> Columns<T> {
    /// Read a row that has these columns and no others.
    pub(crate) fn row(&self, row: &Row<'_>) -> rusqlite::Result<T> {
        read_all(self.read, row)
    }
}

/// A query and the reader of its rows. Made by `select!`.
pub(crate) struct Select<T> {
    pub(crate) sql: &'static str,
    pub(crate) read: Reader<T>,
}

impl<T> Select<T> {
    /// The first row.
    pub(crate) fn one(&self, db: &Connection, params: impl Params) -> Result<Option<T>> {
        crate::one(db, self.sql, params, |row| read_all(self.read, row))
    }

    pub(crate) fn all(&self, db: &Connection, params: impl Params) -> Result<Vec<T>> {
        crate::rows(db, self.sql, params, |row| read_all(self.read, row))
    }

    /// Give each row to `keep`, without a list of all of them.
    pub(crate) fn each(
        &self,
        db: &Connection,
        params: impl Params,
        mut keep: impl FnMut(T) -> Result<()>,
    ) -> Result<()> {
        crate::select_rows(db, self.sql, params, &mut |row| {
            keep(read_all(self.read, row)?)
        })
    }
}

impl<T> Select<(String, T)> {
    /// Add each row to the list of its key.
    pub(crate) fn group(
        &self,
        db: &Connection,
        params: impl Params,
        found: &mut BTreeMap<String, Vec<T>>,
    ) -> Result<()> {
        self.each(db, params, |(key, row)| {
            found.entry(key).or_default().push(row);
            Ok(())
        })
    }
}

fn read_all<T>(read: Reader<T>, row: &Row<'_>) -> rusqlite::Result<T> {
    let mut cells = Cells::new(row);
    let value = read(&mut cells)?;
    cells.end();
    Ok(value)
}

/// The bytes of `parts`, with `between` between two of them.
pub(crate) const fn length(mut parts: &[&str], between: &str) -> usize {
    let mut size = 0_usize;
    while let [part, rest @ ..] = parts {
        size = size.saturating_add(part.len());
        if !rest.is_empty() {
            size = size.saturating_add(between.len());
        }
        parts = rest;
    }
    size
}

/// Write `text` at the start of `free` and return what is free after it.
const fn put<'a>(mut free: &'a mut [u8], text: &str) -> &'a mut [u8] {
    let mut text = text.as_bytes();
    while let [byte, rest @ ..] = text {
        let Some((place, after)) = free.split_first_mut() else {
            return &mut [];
        };
        *place = *byte;
        (free, text) = (after, rest);
    }
    free
}

pub(crate) const fn join<const N: usize>(mut parts: &[&str], between: &str) -> [u8; N] {
    let mut out = [0; N];
    let mut free: &mut [u8] = &mut out;
    while let [part, rest @ ..] = parts {
        free = put(free, part);
        if !rest.is_empty() {
            free = put(free, between);
        }
        parts = rest;
    }
    out
}

/// A SQL text that the compiler puts together: `text!("SELECT ", LIST, " FROM t")`.
macro_rules! text {
    (between $between:literal: $($part:expr),+ $(,)?) => {{
        const PARTS: &[&str] = &[$($part),+];
        const BYTES: [u8; $crate::columns::length(PARTS, $between)] =
            $crate::columns::join(PARTS, $between);
        match std::str::from_utf8(&BYTES) {
            Ok(text) => text,
            Err(_) => "",
        }
    }};
    ($($part:expr),+ $(,)?) => { $crate::columns::text!(between "": $($part),+) };
}

/// The columns of a struct or a tuple.
///
/// A line is `field: "column"`, or `field: "column" => reader` with a function of `Cells`. `with`
/// gives the fields that no column has. The columns of a part are `part: PART.list => PART.read`.
macro_rules! columns {
    (($($sql:expr $(=> $read:expr)?),+ $(,)?)) => {
        $crate::columns::Columns {
            list: $crate::columns::text!(between ",": $($sql),+),
            read: |cells| Ok(($($crate::columns::columns!(@cell cells $($read)?),)+)),
        }
    };
    ($row:ident { $($field:ident: $sql:expr $(=> $read:expr)?),+ $(,)? }
        $(with { $($other:ident: $value:expr),+ $(,)? })?) => {
        $crate::columns::Columns {
            list: $crate::columns::text!(between ",": $($sql),+),
            read: |cells| Ok($row {
                $($field: $crate::columns::columns!(@cell cells $($read)?),)+
                $($($other: $value,)+)?
            }),
        }
    };
    (@cell $cells:ident) => { $cells.get()? };
    (@cell $cells:ident $read:expr) => { ($read)($cells)? };
}

/// A query that selects `columns!`: `select!(PROJECT, "FROM project p WHERE p.id=?1")`. The parts
/// before `=>` come before the `SELECT`.
macro_rules! select {
    ($($head:expr),+ => $columns:expr, $($tail:expr),+ $(,)?) => {
        $crate::columns::Select {
            sql: $crate::columns::text!($($head,)+ " SELECT ", $columns.list, " ", $($tail),+),
            read: $columns.read,
        }
    };
    ($columns:expr, $($tail:expr),+ $(,)?) => {
        $crate::columns::Select {
            sql: $crate::columns::text!("SELECT ", $columns.list, " ", $($tail),+),
            read: $columns.read,
        }
    };
}

pub(crate) use {columns, select, text};

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Debug, PartialEq)]
    struct Point {
        x: i64,
        y: i64,
        label: String,
    }

    #[derive(Debug, PartialEq)]
    struct Named {
        name: Option<String>,
        point: Point,
        words: Vec<String>,
    }

    fn label(cells: &mut Cells<'_>) -> rusqlite::Result<String> {
        Ok(cells.text()?.unwrap_or("none").to_owned())
    }

    const POINT: Columns<Point> = columns!(Point { x: "p.x", y: "p.y", label: "p.label" => label });
    const NAMED: Columns<Named> = columns!(Named {
        name: "p.name",
        point: POINT.list => POINT.read,
    } with { words: Vec::new() });
    const ALL: Select<Named> = select!(NAMED, "FROM point p ORDER BY p.x");
    const PAIR: Columns<(i64, Point)> = columns!(("p.y", POINT.list => POINT.read));
    const PAIRS: Select<(i64, Point)> =
        select!("WITH p AS (SELECT * FROM point)" => PAIR, "FROM p WHERE p.x=", "?1");

    fn points() -> Connection {
        let db = Connection::open_in_memory().unwrap();
        db.execute_batch(
            "CREATE TABLE point(label,name,y,x);
             INSERT INTO point VALUES('l','n',2,1),(NULL,NULL,4,3);",
        )
        .unwrap();
        db
    }

    #[test]
    fn the_order_of_the_fields_is_the_order_of_the_query() {
        let db = points();
        assert_eq!(
            ALL.sql,
            "SELECT p.name,p.x,p.y,p.label FROM point p ORDER BY p.x"
        );
        let point = |x, y, label: &str| Point {
            x,
            y,
            label: label.into(),
        };
        let named = |name: Option<&str>, point| Named {
            name: name.map(Into::into),
            point,
            words: Vec::new(),
        };
        assert_eq!(
            ALL.all(&db, []).unwrap(),
            [
                named(Some("n"), point(1, 2, "l")),
                named(None, point(3, 4, "none"))
            ]
        );
        assert_eq!(PAIRS.one(&db, [3]).unwrap(), Some((4, point(3, 4, "none"))));
        assert_eq!(PAIRS.one(&db, [5]).unwrap(), None);
    }

    #[test]
    fn a_missing_column_is_an_error() {
        let db = points();
        db.execute_batch("ALTER TABLE point DROP COLUMN y").unwrap();
        assert!(ALL.all(&db, []).is_err());
    }

    #[test]
    #[should_panic(expected = "a column of the query has no field")]
    fn a_column_without_a_field_stops_the_test() {
        let db = points();
        let _ = crate::one(&db, "SELECT x,y,label,name FROM point", [], |row| {
            POINT.row(row)
        });
    }

    #[test]
    fn an_error_names_the_cell() {
        let db = points();
        let read = |sql, read: fn(&mut Cells<'_>) -> rusqlite::Result<()>| {
            let error = crate::one(&db, sql, [], |row| read(&mut Cells::new(row))).unwrap_err();
            error.to_string()
        };
        let unknown = read("SELECT 1,'red'", |cells| {
            cells.get::<i64>()?;
            cells.word(|_| None::<()>).map(|_| ())
        });
        assert_eq!(
            unknown,
            "Conversion error from type Text at index: 1, Unknown word \"red\"."
        );
        let json = read("SELECT '{'", |cells| cells.json::<Vec<i64>>().map(|_| ()));
        assert!(
            json.starts_with("Conversion error from type Text at index: 0, "),
            "{json}"
        );
    }
}
