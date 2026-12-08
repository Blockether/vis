use crate::transcript::{Bubble, Disclosure, render_excerpt};
use ratatui::{buffer::Buffer, layout::Rect};
use serde_json::{Value, json};
use vis_tui_theme::Palette;

fn activity_bubble(family: &str, input: &Value) -> Bubble {
    let mut bubble = Bubble::assistant(family, "");
    let trace = if family == "nesting" {
        input["format_activity_args"][1].clone()
    } else {
        let entries = input.as_array().unwrap();
        let mut rows: Vec<_> = entries
            .iter()
            .flat_map(|x| x["projection"]["rows"].as_array().into_iter().flatten())
            .cloned()
            .collect();
        for (i, row) in rows.iter_mut().enumerate() {
            row["sequence"] = json!(i + 1);
        }
        let code = entries
            .iter()
            .map(|x| {
                if family == "shell" || x["command"].is_string() {
                    format!(
                        "run({})",
                        serde_json::to_string(x["command"].as_str().unwrap_or_default()).unwrap()
                    )
                } else {
                    format!("{}(...)", x["operation"].as_str().unwrap_or_default())
                }
            })
            .collect::<Vec<_>>()
            .join("\n");
        json!([{"forms":[{"code":code,"stdout":"","duration_ms":1200,"activity":{"state":"succeeded","rows":rows}}]}])
    };
    bubble.iterations = trace.as_array().unwrap().clone();
    bubble
}

pub fn gallery_body(
    family: &str,
    id: &str,
    input: &Value,
    area: Rect,
    b: &mut Buffer,
    palette: &dyn Palette,
) {
    let mut folds = Disclosure::default();
    if id.ends_with("-open") || family == "nesting" {
        folds.set_all(true);
    } else {
        folds.set(format!("{family}:1:digest"), true);
        folds.set(format!("{family}:1:1:#band"), true);
        if family == "shell" {
            let first = &input[0]["projection"]["rows"][0];
            folds.set(
                format!(
                    "shell:1:1:{}#group",
                    first["id"].as_str().unwrap_or_default()
                ),
                true,
            );
        }
    }
    render_excerpt(area, b, &activity_bubble(family, input), &folds, palette);
}
