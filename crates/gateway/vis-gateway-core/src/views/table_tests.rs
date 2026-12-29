use super::{copy_numbers, number, numbers};
use crate::views::{materialize::apply, ops::Op};
use serde::Deserialize;
use serde_json::{Value, json};
use vis_contract::{
    open,
    view::{Component, ComponentTable, LiveView, Row},
};

/// `contract/fixtures/table-order.json`.
#[derive(Deserialize)]
struct Fixture {
    cases: Vec<Case>,
}

#[derive(Deserialize)]
struct Case {
    name: String,
    table: Value,
}

fn table(mut fields: Value) -> ComponentTable {
    for (key, value) in [
        ("id", json!("t")),
        ("max_rows", json!(9)),
        ("order", json!("insertion")),
    ] {
        let fields = fields.as_object_mut().unwrap();
        fields.entry(key).or_insert(value);
    }
    serde_json::from_value(fields).unwrap()
}

fn row(id: &str, cell: &str) -> Row {
    Row::new(id.into(), vec![cell.into()])
}

#[test]
fn the_gateway_sets_the_fixture_numbers() {
    let text = include_str!("../../../../../contract/fixtures/table-order.json");
    let fixture: Fixture = serde_json::from_str(text).unwrap();
    assert!(!fixture.cases.is_empty());
    for Case { name, table: given } in fixture.cases {
        let expected = table(given);
        let mut read = expected.clone();
        for column in &mut read.columns {
            column.is_numeric = None;
        }
        for row in &mut read.rows {
            row.numbers = None;
        }
        numbers(&mut read);
        assert_eq!(read.columns, expected.columns, "{name}");
        // 10 and 10.0 are the same here.
        let values = |table: &ComponentTable| -> Vec<_> {
            let read = |number: &Option<open::Number>| number.map(open::Number::as_f64);
            let rows = table.rows.iter();
            rows.map(|row| Some(row.numbers.as_ref()?.iter().map(read).collect::<Vec<_>>()))
                .collect()
        };
        assert_eq!(values(&read), values(&expected), "{name}");
    }
}

#[test]
fn numbers_read_like_javascript() {
    let finite = [
        ("12", 12.0),
        (" 1.5 ", 1.5),
        ("0x1F", 31.0),
        ("0o17", 15.0),
        ("0B101", 5.0),
        ("-2e-1", -0.2),
    ];
    for (text, value) in finite {
        assert_eq!(number(text.trim()), Some(value), "{text}");
    }
    for text in [
        "inf",
        "-infinity",
        "NaN",
        "0x",
        "0xG",
        "-0x1",
        "1e400",
        "1_0",
        ".",
    ] {
        assert_eq!(number(text), None, "{text}");
    }
    // 2^57 + 17 rounds up once; rounding after each digit would round down.
    assert_eq!(number("0x200000000000011"), Some(2_f64.powi(57) + 32.0));
    let long = format!("0x1{}", "0".repeat(300));
    assert_eq!(number(&long), None, "over f64 range");
}

#[test]
fn a_table_without_numbers_keeps_its_rows() {
    let mut table = table(
        json!({"columns":[{"id":"a","label":"A"}],"rows":[{"id":"r","cells":["x"],"numbers":[1]}]}),
    );
    assert!(!numbers(&mut table));
    assert_eq!(table.rows, [row("r", "x")]);
    assert_eq!(table.columns[0].is_numeric, None);
}

#[test]
fn a_row_has_a_number_for_each_column() {
    let mut table = table(json!({
        "columns": [{"id":"a","label":"A"}, {"id":"b","label":"B"}, {"id":"c","label":"C"}],
        "rows": [{"id":"r","cells":["1","x"]}, {"id":"s","cells":["","2","3"]}],
    }));
    assert!(numbers(&mut table));
    let rows: Vec<_> = table.rows.iter().map(|row| json!(row.numbers)).collect();
    assert_eq!(rows, [json!([1.0, null, null]), json!([null, null, 3.0])]);
}

#[test]
fn an_op_carries_the_numbers_of_its_rows() {
    let mut table = table(json!({"columns":[{"id":"n","label":"N"}],"rows":[]}));
    table.rows = vec![row("a", "1"), row("b", "2")];
    numbers(&mut table);
    let mut rows = [row("b", "2"), row("gone", "3")];
    copy_numbers(&table, &mut rows);
    assert_eq!(json!(rows[0].numbers), json!([2.0]));
    assert_eq!(rows[1].numbers, None);
}

#[test]
fn a_text_cell_ends_a_numeric_column() {
    let mut table = table(json!({"columns":[{"id":"n","label":"N"}],"rows":[]}));
    table.rows = vec![row("a", "1")];
    assert!(numbers(&mut table));
    assert!(!numbers(&mut table));
    table.rows.push(row("b", "x"));
    assert!(numbers(&mut table));
    assert_eq!(table.columns[0].is_numeric, None);
    assert!(table.rows.iter().all(|row| row.numbers.is_none()));
}

/// A client changes only the rows of an operation, so it needs the other ones too.
#[test]
fn a_changed_numeric_column_sends_the_whole_table() {
    let mut table = table(json!({"columns":[{"id":"n","label":"N"}],"rows":[]}));
    table.rows = vec![row("a", "1")];
    numbers(&mut table);
    let nodes = vec![Component::Table(table.into())];
    let mut view = LiveView::new("v".into(), "Table".into(), Vec::new(), nodes, 0, 1, 0);
    let mut sent = |cell: &str| {
        let op = json!({"op":"append","node_id":"t","rows":[{"id":"b","cells":[cell]}]});
        let ops = vec![Op::read(op).unwrap()];
        let (next, ops) = apply(view.clone(), ops, 1, 0).unwrap();
        view = next;
        json!(ops)
    };
    let row = |cell: &str| json!({"id": "b", "cells": [cell]});
    let numeric = json!({"id": "b", "cells": ["2"], "numbers": [2.0]});
    assert_eq!(
        sent("2"),
        json!([{"op": "append", "node_id": "t", "rows": [numeric]}])
    );
    let table = json!({
        "op": "set", "node_id": "t", "columns": [{"id": "n", "label": "N"}],
        "rows": [{"id": "a", "cells": ["1"]}, row("x")],
    });
    assert_eq!(
        sent("x"),
        json!([{"op": "append", "node_id": "t", "rows": [row("x")]}, table])
    );
}
