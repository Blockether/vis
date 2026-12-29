//! What a door of a view answers. Each answer is written once, without a tree of JSON.

use serde::{Serialize, Serializer};
use serde_json::{Value, json};
use vis_contract::view::{
    DraftEntry, LiveView, LiveViewSummary, Submission, ViewEvents, ViewOpened, ViewState,
    ViewStatus, ViewWatchReply,
};

/// The answer to the owner of a view.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum ViewAnswer {
    Opened(Box<ViewOpened>),
    State(Box<ViewState>),
    Status(Box<ViewStatus>),
    Archived(Archived),
    Verdict(Verdict),
    Moved(Box<Moved>),
    Replied(Box<Replied>),
    Watch(Box<ViewWatchReply>),
    Events(Box<ViewEvents>),
}

impl ViewAnswer {
    /// The answer as a tree, for a host that checks or changes it. The nodes move.
    #[must_use]
    pub fn into_json(mut self) -> Value {
        let nodes = self.view_mut().map(|view| std::mem::take(&mut view.nodes));
        let mut row = json!(self);
        if let (Some(nodes), Some(place)) = (nodes, row.pointer_mut("/view/nodes")) {
            *place = nodes.into();
        }
        row
    }

    pub(super) fn view_mut(&mut self) -> Option<&mut LiveView> {
        match self {
            Self::Opened(opened) => Some(&mut opened.view),
            Self::State(state) => state.view.as_mut(),
            Self::Status(_)
            | Self::Archived(_)
            | Self::Verdict(_)
            | Self::Moved(_)
            | Self::Replied(_)
            | Self::Watch(_)
            | Self::Events(_) => None,
        }
    }
}

impl From<ViewOpened> for ViewAnswer {
    fn from(opened: ViewOpened) -> Self {
        Self::Opened(opened.into())
    }
}

impl From<ViewStatus> for ViewAnswer {
    fn from(status: ViewStatus) -> Self {
        Self::Status(status.into())
    }
}

/// An app that its owner archived.
#[derive(Debug, Serialize)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is a field of the answer"
)]
pub struct Archived {
    pub(super) view_id: String,
    pub(super) is_open: bool,
    pub(super) is_closed: bool,
    pub(super) is_archived: bool,
}

/// Whether the app still waits for the answer to its `validate` event.
#[derive(Debug, Serialize)]
pub struct Verdict {
    pub(super) view_id: String,
    pub(super) is_open: bool,
    pub(super) is_accepted: bool,
}

/// A submission after its step.
#[derive(Debug, Serialize)]
pub struct Moved {
    pub(super) view_id: String,
    pub(super) is_open: bool,
    pub(super) submission: Submission,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) seq: Option<u64>,
}

/// A new message of a thread.
#[derive(Debug, Serialize)]
pub struct Replied {
    pub(super) view_id: String,
    pub(super) is_open: bool,
    pub(super) node_id: String,
    pub(super) thread_id: String,
    pub(super) message_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) submission: Option<Submission>,
    pub(super) seq: u64,
}

/// One row of a list of views.
#[derive(Debug)]
pub(crate) struct Listed {
    pub(super) view: LiveView,
    /// The drafts of an app that comes without its body.
    pub(super) drafts: Option<Vec<DraftEntry>>,
}

impl Serialize for Listed {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let view = &self.view;
        let Some(drafts) = self.drafts.clone() else {
            return view.serialize(out);
        };
        LiveViewSummary { view, drafts }.serialize(out)
    }
}
