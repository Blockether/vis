//! Choose the persisted turn through which a new session is copied.

use serde_json::Value;
use vis_tui_width::ellipsize;
use vis_tui_wire::navigator::Mutation;

use super::model::text;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Point {
    pub id: String,
    pub label: String,
    pub hint: String,
}

/// The gateway returns oldest-first turns. The displayed count is one-based.
pub fn points(response: &Value) -> Vec<Point> {
    response["turns"]
        .as_array()
        .into_iter()
        .flatten()
        .enumerate()
        .filter_map(|(i, turn)| {
            let id = turn["turn_id"].as_str()?.to_owned();
            let council = text(turn, "request_kind") == "council";
            let request = text(turn, "request");
            let label = if council {
                let entry = &turn["council"];
                let preview = entry["note"].as_str().unwrap_or_else(|| {
                    entry["content"]
                        .as_str()
                        .unwrap_or(request)
                        .trim()
                        .lines()
                        .next()
                        .unwrap_or_default()
                });
                format!(
                    "Council: {}",
                    if preview.trim().is_empty() {
                        "(no message)"
                    } else {
                        preview
                    }
                )
            } else {
                let request = request.split_whitespace().collect::<Vec<_>>().join(" ");
                if request.is_empty() {
                    "(no message)".into()
                } else {
                    request
                }
            };
            Some(Point {
                id,
                label: ellipsize(&label, 72).into_owned(),
                hint: format!("t{}", turn["position"].as_u64().unwrap_or(i as u64 + 1)),
            })
        })
        .collect()
}

pub fn mutation(session: impl Into<String>, through: Option<&Point>) -> Mutation {
    Mutation::ForkSession {
        id: session.into(),
        through: through.map(|p| p.id.clone()),
    }
}
