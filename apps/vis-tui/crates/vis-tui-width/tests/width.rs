use serde_json::Value;
use vis_tui_width::*;

#[test]
fn paint_iteration_preserves_controls_and_grapheme_boundaries() {
    assert_eq!(
        graphemes("a\r\n\t\u{7f}").collect::<Vec<_>>(),
        [("a", 1), ("\r", 1), ("\n", 1), ("\t", 1), ("\u{7f}", 1)]
    );
    assert_eq!(
        graphemes("\n\u{301}猫\u{e110}👩‍💻").collect::<Vec<_>>(),
        [("\n\u{301}", 1), ("猫", 2), ("\u{e110}", 0), ("👩‍💻", 2)]
    );
}

#[test]
fn width_and_columns_follow_expected_unicode_rules() {
    let corpus: Vec<Value> =
        serde_json::from_str(include_str!("../../../fixtures/text/width.json")).unwrap();
    let mut diffs = Vec::new();
    let mut checks = 0;
    for sample in &corpus {
        let text = sample["text"].as_str().unwrap();
        checks += 2;
        if sample["width"] != width(text) {
            diffs.push(format!(
                "{text:?}: width {} != {}",
                width(text),
                sample["width"]
            ));
        }
        if sample["tabs"] != expand_tabs(text).as_ref() {
            diffs.push(format!("{text:?}: tabs"));
        }
        for b in sample["budget"].as_array().unwrap() {
            let w = b["columns"].as_u64().unwrap() as usize;
            for (method, actual) in [
                ("prefix", serde_json::json!(truncate(text, w))),
                ("truncate", serde_json::json!(truncate_columns(text, w))),
                ("middle", serde_json::json!(truncate_middle(text, w))),
                ("ellipsis", serde_json::json!(ellipsize(text, w))),
                ("fold", serde_json::json!(fold_columns(text, w))),
                ("wrap", serde_json::json!(word_wrap(text, w))),
            ] {
                checks += 1;
                if b[method] != actual {
                    diffs.push(format!(
                        "{text:?} ({w}): {method} {actual:?} != {:?}",
                        b[method]
                    ));
                }
            }
        }
    }
    for (text, expected) in [
        ("x", 1),
        ("界a", 3),
        ("🚀", 2),
        ("👩‍💻", 2),
        ("┌─┐", 3),
        ("🇵🇱", 2),
        ("┌─┤│●", 5),
        ("中é🚀┌", 6),
        ("⬆️", 2),
        ("여", 2),
        ("a中b", 4),
        ("café", 4),
        ("東京", 4),
        ("🌋", 2),
        ("●◉▶▼", 4),
    ] {
        checks += 1;
        let actual = width(text);
        if actual != expected {
            diffs.push(format!("{text:?}: width {actual} != {expected}"));
        }
    }
    eprintln!(
        "width: {}/{} checks ({} strings)",
        checks - diffs.len(),
        checks,
        corpus.len()
    );
    assert!(diffs.is_empty(), "{}", diffs.join("\n"));
}

#[test]
#[ignore = "print code point differences after a Unicode update"]
fn changes_from_unicode_width() {
    use unicode_width::UnicodeWidthChar;
    let corpus: Vec<(u32, usize)> =
        serde_json::from_str(include_str!("../../../fixtures/text/codepoint-widths.json")).unwrap();
    let mut differences = Vec::new();
    let mut runs = corpus.into_iter().peekable();
    while let Some((start, expected)) = runs.next() {
        let end = runs.peek().map_or(0x110000, |pair| pair.0);
        for cp in start.max(128)..end {
            let Some(ch) = char::from_u32(cp) else {
                continue;
            };
            if ch.width().unwrap_or(0) != expected {
                if let Some((_, last, w)) = differences.last_mut()
                    && cp == *last + 1
                    && expected == *w
                {
                    *last = cp;
                } else {
                    differences.push((cp, cp, expected));
                }
            }
        }
    }
    for (lo, hi, width) in differences {
        eprintln!("({lo:#07x}, {hi:#07x}, {width}),");
    }
}
