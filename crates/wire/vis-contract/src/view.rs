//! A view: what an extension or an SDK program shows, and what a person does with it. `vis-gen`
//! writes the types from `contract/schema/view.json`.

mod nodes;

include!("view_gen.rs");

impl LiveView {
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

/// The keys of an app that its summary has, in the order of `LiveView`.
#[derive(serde::Serialize)]
struct Head<'a> {
    id: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    owner: Option<&'a LiveOwner>,
    #[serde(skip_serializing_if = "Option::is_none")]
    task_id: Option<&'a str>,
    title: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    state: Option<&'a crate::open::Object>,
    #[serde(skip_serializing_if = "Option::is_none")]
    source: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    session_id: Option<&'a crate::ids::SessionId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    placement: Option<Placement>,
    #[serde(skip_serializing_if = "Option::is_none")]
    key: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    extension: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    surfaces: Option<&'a AppSurfaces>,
    #[serde(skip_serializing_if = "Option::is_none")]
    icon: Option<AppIcon>,
    #[serde(skip_serializing_if = "Option::is_none")]
    settings_name: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    settings_key: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<AppScope>,
    #[serde(skip_serializing_if = "Option::is_none")]
    is_persistent: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    is_stale: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    is_reconnectable: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    is_archived: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    is_closed: Option<bool>,
    channel_ids: &'a [String],
    #[serde(skip_serializing_if = "Option::is_none")]
    shortcuts: Option<&'a [Shortcut]>,
    #[serde(skip_serializing_if = "Option::is_none")]
    header: Option<&'a [String]>,
    timeout_ms: u64,
    seq: u64,
    created_at: u64,
    is_summary: bool,
    #[serde(skip_serializing_if = "<[_]>::is_empty")]
    drafts: &'a [DraftEntry],
}

impl serde::Serialize for LiveViewSummary<'_> {
    fn serialize<S: serde::Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let view = self.view;
        let head = Head {
            id: &view.id,
            owner: view.owner.as_ref(),
            task_id: view.task_id.as_deref(),
            title: &view.title,
            description: view.description.as_deref(),
            state: view.state.as_ref(),
            source: view.source.as_deref(),
            session_id: view.session_id.as_ref(),
            placement: view.placement,
            key: view.key.as_deref(),
            extension: view.extension.as_deref(),
            surfaces: view.surfaces.as_ref(),
            icon: view.icon,
            settings_name: view.settings_name.as_deref(),
            settings_key: view.settings_key.as_deref(),
            scope: view.scope,
            is_persistent: view.is_persistent,
            is_stale: view.is_stale,
            is_reconnectable: view.is_reconnectable,
            is_archived: view.is_archived,
            is_closed: view.is_closed,
            channel_ids: &view.channel_ids,
            shortcuts: view.shortcuts.as_deref(),
            header: view.header.as_deref(),
            timeout_ms: view.timeout_ms,
            seq: view.seq,
            created_at: view.created_at,
            is_summary: true,
            drafts: self.drafts.get(..SUMMARY_DRAFTS).unwrap_or(&self.drafts),
        };
        head.serialize(out)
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
            nodes::collect_drafts(&self.nodes, &mut drafts);
        }
        drafts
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
