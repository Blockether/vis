//! What a door of a view answers. Each answer is written once, without a tree of JSON.

use serde::{Serialize, Serializer};
use vis_contract::view::{
    DraftEntry, LiveView, LiveViewSummary, ViewArchived, ViewEvents, ViewMoved, ViewOpened,
    ViewReplied, ViewState, ViewStatus, ViewValidated, ViewWatchReply,
};

/// The answer to the owner of a view.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub enum ViewAnswer {
    Opened(Box<ViewOpened>),
    State(Box<ViewState>),
    Status(Box<ViewStatus>),
    Archived(ViewArchived),
    Validated(ViewValidated),
    Moved(Box<ViewMoved>),
    Replied(Box<ViewReplied>),
    Watch(Box<ViewWatchReply>),
    Events(Box<ViewEvents>),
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
