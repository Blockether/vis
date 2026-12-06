use serde_json::Value;
use vis_tui_width::*;

#[test]
fn width_and_columns_match_lanterna() {
    let corpus: Vec<Value> =
        serde_json::from_str(include_str!("../../../golden/text/width.json")).unwrap();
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
    eprintln!(
        "width: {}/{} checks ({} strings)",
        checks - diffs.len(),
        checks,
        corpus.len()
    );
    assert!(diffs.is_empty(), "{}", diffs.join("\n"));
}
