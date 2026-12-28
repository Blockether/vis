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
#[derive(Clone, Debug)]
pub struct LiveViewSummary<'a> {
    pub view: &'a LiveView,
    pub drafts: Vec<DraftEntry>,
}

impl<'a> From<&'a LiveView> for LiveViewSummary<'a> {
    fn from(view: &'a LiveView) -> Self {
        let drafts = view.drafts();
        Self { view, drafts }
    }
}

impl serde::Serialize for LiveViewSummary<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let mut view = serde_json::to_value(self.view).map_err(serde::ser::Error::custom)?;
        if let Some(fields) = view.as_object_mut() {
            for body in ["nodes", "log", "submissions", "agent_note"] {
                fields.remove(body);
            }
            fields.insert("is_summary".into(), true.into());
            if !self.drafts.is_empty() {
                let drafts: Vec<_> = self.drafts.iter().take(SUMMARY_DRAFTS).collect();
                fields.insert("drafts".into(), serde_json::json!(drafts));
            }
        }
        view.serialize(out)
    }
}

/// The most drafts in the summary of an app.
const SUMMARY_DRAFTS: usize = 200;

impl LiveView {
    /// The saved drafts of the people, in reading order. A closed app gives none to a message.
    #[must_use]
    pub fn drafts(&self) -> Vec<DraftEntry> {
        let mut drafts = Vec::new();
        if self.is_closed != Some(true) {
            collect_drafts(&self.nodes, &mut drafts);
        }
        drafts
    }
}

fn collect_drafts(nodes: &[serde_json::Value], found: &mut Vec<DraftEntry>) {
    for node in nodes {
        let has_draft = |thread: &&serde_json::Value| is_text(thread.get("draft"));
        let threads = thread_rows(node).iter().filter(has_draft);
        for thread in threads.filter_map(read_thread) {
            let node_id = node.get("id").and_then(serde_json::Value::as_str);
            found.extend(thread.into_draft(node_id.unwrap_or_default()));
        }
        collect_drafts(rows(node, "children"), found);
    }
}

fn is_text(value: Option<&serde_json::Value>) -> bool {
    value.is_some_and(serde_json::Value::is_string)
}

fn rows<'a>(node: &'a serde_json::Value, key: &str) -> &'a [serde_json::Value] {
    let rows = node.get(key).and_then(serde_json::Value::as_array);
    rows.map_or(&[], Vec::as_slice)
}

/// The JSON of each thread of `node`.
fn thread_rows(node: &serde_json::Value) -> &[serde_json::Value] {
    match node.get("type").and_then(serde_json::Value::as_str) {
        Some("thread") => std::slice::from_ref(node),
        Some("diff" | "canvas") => rows(node, "threads"),
        _ => &[],
    }
}

fn read_thread(row: &serde_json::Value) -> Option<Thread> {
    <Thread as serde::Deserialize>::deserialize(row).ok()
}

impl Thread {
    /// The threads of `node`: those of a diff or a canvas, or the thread node itself.
    #[must_use]
    pub fn all_of(node: &serde_json::Value) -> Vec<Self> {
        thread_rows(node).iter().filter_map(read_thread).collect()
    }

    /// The saved draft. The messages of the thread are what it answers.
    fn into_draft(self, node_id: &str) -> Option<DraftEntry> {
        let messages: Vec<_> = self.messages.into_iter().map(|row| row.body).collect();
        Some(DraftEntry {
            anchor: self.anchor,
            item_id: self.item_id,
            quote: (!messages.is_empty()).then(|| messages.join("\n\n")),
            ..DraftEntry::new(node_id.to_owned(), self.id, self.draft?)
        })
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
