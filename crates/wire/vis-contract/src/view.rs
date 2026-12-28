//! A view: what an extension or an SDK program shows, and what a person does with it. `vis-gen`
//! writes the types from `contract/schema/view.json`. The nodes stay JSON.

include!("view_gen.rs");

impl LiveView {
    /// Reads a stored view. A field that does not fit is left out, but not one that each view has.
    /// The nodes move, so no tree is copied.
    #[must_use]
    pub fn read(row: serde_json::Value) -> Option<Self> {
        let serde_json::Value::Object(mut fields) = row else {
            return None;
        };
        let nodes = fields.insert("nodes".to_owned(), serde_json::Value::Array(Vec::new()));
        let Some(serde_json::Value::Array(nodes)) = nodes else {
            return None;
        };
        let view = <Self as serde::Deserialize>::deserialize(&fields).ok();
        let mut view = view.or_else(|| {
            let needed = [
                "id",
                "title",
                "channel_ids",
                "nodes",
                "timeout_ms",
                "seq",
                "created_at",
            ];
            crate::open::fitting(fields, &needed)
        })?;
        view.nodes = nodes;
        Some(view)
    }

    /// The JSON of the view. The nodes move, so no tree is copied.
    #[must_use]
    pub fn into_json(mut self) -> serde_json::Value {
        let nodes = std::mem::take(&mut self.nodes);
        let mut row = serde_json::json!(self);
        if let Some(fields) = row.as_object_mut() {
            fields.insert("nodes".into(), nodes.into());
        }
        row
    }

    /// An app keeps its state after its owner stops.
    #[must_use]
    pub fn is_app(&self) -> bool {
        self.placement == Some(Placement::Attachment)
    }
}

/// An app without its body: `view.json` `/$defs/live_view_summary`.
#[derive(Clone, Copy, Debug)]
pub struct LiveViewSummary<'a>(pub &'a LiveView);

impl serde::Serialize for LiveViewSummary<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let mut view = serde_json::to_value(self.0).map_err(serde::ser::Error::custom)?;
        if let Some(fields) = view.as_object_mut() {
            for body in ["nodes", "log", "submissions", "agent_note"] {
                fields.remove(body);
            }
            fields.insert("is_summary".into(), true.into());
        }
        view.serialize(out)
    }
}

impl From<LiveResult> for LiveClose {
    fn from(result: LiveResult) -> Self {
        Self {
            view_id: result.view_id,
            is_completed: result.is_completed,
            reason: result.reason,
            is_from_human: result.is_from_human,
            note: result.note,
            view: Some(result.view),
            elided: result.elided,
            summary: result.summary,
            artifact_id: result.artifact_id,
            error: result.error,
        }
    }
}

impl ViewEvent {
    /// An event before its feed numbers it.
    #[must_use]
    pub const fn of(kind: ViewEventKind) -> Self {
        Self::new(kind, 0, 0)
    }
}
