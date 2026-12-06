use serde_json::{Value, json};
use vis_tui_text::{columns as c, format as f, table as t, util};

fn fixture() -> Value {
    serde_json::from_str(include_str!("../../../golden/text/helpers.json")).unwrap()
}

#[test]
fn column_plans_match_reference() {
    let fixture = fixture();
    let cases = fixture["columns"].as_array().unwrap();
    let children = [
        (14, 1, false, true),
        (20, 3, true, false),
        (11, 2, false, true),
        (6, 1, true, false),
    ]
    .map(|(width, rows, grows, keeps_width)| c::Child {
        node: (width, rows),
        grows,
        keeps_width,
    });
    for case in cases {
        let l = &case["layout"];
        let align = match l["align"].as_str() {
            Some("center") => c::Align::Center,
            Some("end") => c::Align::End,
            _ => c::Align::Stretch,
        };
        let justify = match l["justify"].as_str() {
            Some("between") => c::Justify::Between,
            Some("end") => c::Justify::End,
            _ => c::Justify::Start,
        };
        let gap = match l["gap"].as_str().unwrap() {
            "none" => c::Gap::None,
            "xs" => c::Gap::Xs,
            "sm" => c::Gap::Sm,
            "lg" => c::Gap::Lg,
            _ => unreachable!(),
        };
        let mode = match l["type"].as_str().unwrap() {
            "grid" => c::Layout::Grid {
                columns: l["columns"].as_u64().map(|n| n as usize),
                min: if l["min-width"] == "xs" {
                    c::MinWidth::Xs
                } else {
                    c::MinWidth::Lg
                },
            },
            "flex" if l["direction"] == "row" => c::Layout::FlexRow {
                wraps: l["is-wrapping"] == true,
                align,
                justify,
            },
            "flex" => c::Layout::FlexColumn { align },
            _ => c::Layout::Stack,
        };
        let width = case["width"].as_u64().map(|n| n as usize);
        let plan = c::layout(
            mode,
            width,
            gap,
            &children,
            |&(want, rows), width| c::Part {
                rows: (0..rows).map(|i| format!("{want}/{width}/{i}")).collect(),
                stretch: Some("stretch".into()),
            },
            |width, part| width.min(part.rows[0].split_once('/').unwrap().0.parse().unwrap()),
        );
        let rows: Vec<_> = plan.rows.iter().map(|line| match line {
            c::Row::Single(s) => json!(s),
            c::Row::Columns { slots, cells } => {
                json!({"slots": slots.iter().map(|s| [s.x, s.width]).collect::<Vec<_>>(), "cells": cells})
            },
            c::Row::Overflow => json!("…"),
            c::Row::Blank => Value::Null,
        }).collect();
        let parts: Vec<_> = plan.parts.into_iter().map(|p| p.rows).collect();
        assert_eq!(json!(rows), case["rows"], "{mode:?} at {width:?}");
        assert_eq!(json!(parts), case["parts"], "{mode:?} at {width:?}");
    }
    eprintln!("columns: {}/{} plans", cases.len(), cases.len());
}

#[test]
fn csv_matches_reference() {
    let f = fixture();
    let csv = &f["csv"];
    let rows = t::parse_csv(csv["source"].as_str().unwrap());
    assert_eq!(json!(rows), csv["rows"]);
    assert_eq!(
        t::csv_natural_width(&rows),
        csv["natural"].as_u64().unwrap() as usize
    );
    for (desc, key) in [(false, "asc"), (true, "desc")] {
        assert_eq!(json!(t::sort_csv_rows(&rows[1..], 1, desc)), csv[key]);
    }
    let sizes = csv["sizes"].as_array().unwrap();
    for case in sizes {
        let n = case["width"].as_u64().unwrap() as usize;
        let ws = t::csv_widths(&rows, n);
        assert_eq!(json!(ws), case["widths"]);
        assert_eq!(json!(t::csv_stretch_widths(&ws, n)), case["stretch"]);
        assert_eq!(
            json!(t::csv_grid_lines(&rows, n, t::CsvOptions::default())),
            case["lines"]
        );
    }
    eprintln!("csv: {0}/{0} checks", 4 + 3 * sizes.len());
}

#[test]
fn text_labels_match_reference() {
    let fixture = fixture();
    let format = &fixture["format"];
    let mut checks = 0;
    for (family, fun) in [
        (
            "facts",
            (|v: &Value| json!(f::humanize_fact_key(v.as_str().unwrap()))) as fn(&Value) -> Value,
        ),
        ("bytes", |v| {
            json!(f::format_bytes(v.as_i64().unwrap(), " "))
        }),
        ("durations", |v| {
            json!(f::format_duration(v.as_f64().unwrap()))
        }),
    ] {
        for case in format[family].as_array().unwrap() {
            assert_eq!(fun(&case[0]), case[1], "{family} {}", case[0]);
            checks += 1;
        }
    }
    let selected = f::Model {
        provider: Some("openai"),
        model: Some("org/start"),
    };
    let actual = f::Model {
        provider: Some("other"),
        model: Some("org/new"),
    };
    let events = [
        (f::EventKind::Retry, Some("503"), false),
        (f::EventKind::ProviderFallback, Some("429"), false),
        (f::EventKind::ProviderFallback, None, true),
    ]
    .map(|(kind, status, session_pick)| f::RoutingEvent {
        kind,
        status,
        session_pick,
        destination: actual,
        reason: None,
        error: None,
    });
    let result = f::Meta {
        actual,
        selected,
        fell_back: true,
        trace: &events,
        tokens: f::Tokens {
            input: 11461,
            output: 35,
            cached: 4096,
        },
        tokens_per_second: 42.55,
        cost: 0.007,
        duration_ms: Some(1050.2),
        ..f::Meta::default()
    };
    assert_eq!(
        json!(f::meta_summary_line(
            &result,
            f::ModelOverride::Auto,
            &[],
            &[]
        )),
        format["summary"]
    );
    assert_eq!(
        json!(f::format_meta_line(
            &result,
            f::ModelOverride::Hide,
            &["prefix"],
            &["suffix"]
        )),
        format["all"]
    );
    eprintln!("format: {0}/{0} checks", checks + 2);
}

#[test]
fn string_helpers_match_reference() {
    let fixture = fixture();
    let fences = fixture["util"]["fences"].as_array().unwrap();
    for case in fences {
        let input = case[0].as_str().unwrap();
        assert_eq!(json!(util::fence_delimiter(input)), case[1]);
        assert_eq!(json!(util::fenced(input, "text")), case[2]);
    }
    let trunc = fixture["util"]["trunc"].as_array().unwrap();
    for case in trunc {
        assert_eq!(
            json!(util::truncate_utf16(
                "a😀中",
                case[0].as_i64().unwrap().max(0) as usize
            )),
            case[1]
        );
    }
    eprintln!("util: {0}/{0} checks", 2 * fences.len() + trunc.len());
}
