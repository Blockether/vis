use super::{derive, number, numbers};
use crate::views::ops::Op;
use serde_json::{Value, json};

fn fixture() -> Value {
    let text = include_str!("../../../../../contract/fixtures/table-order.json");
    serde_json::from_str(text).expect("table-order.json is JSON")
}

/// Drop what the gateway sets, so a test can set it again.
fn authored(mut table: Value) -> Value {
    for key in ["columns", "rows"] {
        for item in table[key].as_array_mut().into_iter().flatten() {
            if let Some(item) = item.as_object_mut() {
                item.shift_remove("is_numeric");
                item.shift_remove("numbers");
            }
        }
    }
    table
}

/// Numbers compare by value, so 10 and 10.0 are the same.
fn same(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Number(x), Value::Number(y)) => x.as_f64() == y.as_f64(),
        (Value::Array(x), Value::Array(y)) => {
            x.len() == y.len() && x.iter().zip(y).all(|(x, y)| same(x, y))
        }
        (Value::Object(x), Value::Object(y)) => {
            x.len() == y.len() && x.iter().all(|(k, v)| y.get(k).is_some_and(|w| same(v, w)))
        }
        _ => a == b,
    }
}

#[test]
fn the_gateway_sets_the_fixture_numbers() {
    for case in fixture()["cases"].as_array().into_iter().flatten() {
        let mut table = authored(case["table"].clone());
        numbers(&mut table);
        assert!(same(&table, &case["table"]), "{}: {table}", case["name"]);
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
    let mut table =
        json!({"columns":[{"id":"a","label":"A"}],"rows":[{"id":"r","cells":["x"],"numbers":[1]}]});
    numbers(&mut table);
    assert_eq!(table["rows"][0].get("numbers"), None);
    assert_eq!(table["columns"][0].get("is_numeric"), None);
}

/// The operation after `derive`, and the one that comes after it.
fn derived(table: &mut Value, op: Value) -> (Value, Option<Value>) {
    let Ok(Op::Node(mut op)) = Op::read(op) else {
        panic!("a node operation");
    };
    let next = derive(table, &mut op).map(|next| Op::Node(next).into_wire());
    (Op::Node(op).into_wire(), next)
}

#[test]
fn an_op_carries_the_numbers_of_its_rows() {
    let mut table = json!({"id":"t","columns":[{"id":"n","label":"N"}],"rows":[{"id":"a","cells":["1"]},{"id":"b","cells":["2"]}]});
    numbers(&mut table);
    let op = json!({"op":"append","node_id":"t","rows":[{"id":"b","cells":["2"]}]});
    let (op, next) = derived(&mut table, op);
    assert_eq!(next, None);
    assert_eq!(op["rows"][0]["numbers"], json!([2.0]));
}

#[test]
fn a_changed_numeric_column_sends_the_whole_table() {
    let mut table = json!({"id":"t","columns":[{"id":"n","label":"N"}],"rows":[{"id":"a","cells":["1"]},{"id":"b","cells":["x"]}]});
    let op = json!({"op":"append","node_id":"t","rows":[{"id":"b","cells":["x"]}]});
    // Before the op, the column was numeric; the text cell turns it to text.
    table["columns"][0]["is_numeric"] = json!(true);
    let set = derived(&mut table, op).1.expect("a whole-table set");
    assert_eq!(set["op"], "set");
    assert_eq!(set["node_id"], "t");
    assert_eq!(set["columns"][0].get("is_numeric"), None);
    assert_eq!(set["rows"][0].get("numbers"), None);
}
