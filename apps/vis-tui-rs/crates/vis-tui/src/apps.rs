//! App surface, review controls and picker projections. The shell runs its effects.

pub mod diff;
pub mod fleet;
pub mod log;
mod map;
mod model;
mod paint;
mod plan;
mod update;

pub use model::{
    Anchor, Outcome, PickerItem, PickerState, Placement, Reveal, RevealStep, Side, Status, Target,
    draft_action, find_node, inline, pending_drafts, picker_items, picker_state, picker_views,
    preview_lines, session_target, submit_action,
};
pub use paint::{Hit, HitKind, cursor, hits, render, render_log};
pub use plan::{Geometry, geometry};
pub use update::update;

use crate::{
    composer::editor::Editor, dialogs::Metrics, live_views::canvas_map::Camera,
    media::picture::PicturePanel,
};
use crossterm::event::{KeyEvent, MouseEvent};
use ratatui::layout::{Position, Rect};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Debug)]
pub struct AppsState {
    pub view: Option<Value>,
    pub placement: Placement,
    pub selected: usize,
    pub scroll: usize,
    pub horizontal: usize,
    pub side: Side,
    pub diff: diff::Options,
    pub receipts_open: bool,
    pub editor: Option<ReviewEditor>,
    pub search: Option<String>,
    pub log: Option<log::LogState>,
    pub(crate) log_in_chat: bool,
    pub notice: Option<String>,
    pub disclosures: BTreeMap<String, bool>,
    pub area: Rect,
    pub metrics: Metrics,
    pub now_ms: u64,
    pub utc_offset_seconds: Option<i32>,
    pub map: Option<MapState>,
    pub key_menu: Option<usize>,
    pub(super) save: Option<Save>,
    pub(super) send: Option<Send>,
    pub(super) request: u64,
    pub(super) prefix: bool,
    pub(super) flipped: BTreeSet<String>,
    pub(super) dismissed: BTreeSet<String>,
    pub(super) menu: Vec<(String, usize)>,
    pub(super) focus: Option<(usize, usize)>,
    pub(super) form_id: Option<String>,
    pub(super) background_focus: Option<Focus>,
}

impl AppsState {
    pub(crate) fn pane_holds_prefix(&self) -> bool {
        self.key_menu.is_some()
    }
}

impl Default for AppsState {
    fn default() -> Self {
        Self {
            view: None,
            placement: Placement::Chat,
            selected: 0,
            scroll: 0,
            horizontal: 0,
            side: Side::New,
            diff: diff::Options::default(),
            receipts_open: false,
            editor: None,
            search: None,
            log: None,
            log_in_chat: false,
            notice: None,
            disclosures: BTreeMap::new(),
            area: Rect::ZERO,
            metrics: Metrics::default(),
            now_ms: 0,
            utc_offset_seconds: None,
            map: None,
            key_menu: None,
            save: None,
            send: None,
            request: 0,
            prefix: false,
            flipped: BTreeSet::new(),
            dismissed: BTreeSet::new(),
            menu: Vec::new(),
            focus: None,
            form_id: None,
            background_focus: None,
        }
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub(super) struct Focus {
    pub selected: usize,
    pub scroll: usize,
    pub cell: Option<(usize, usize)>,
}

#[derive(Clone, Debug, Default)]
pub struct MapState {
    pub node_id: String,
    pub camera: Camera,
    pub focus: usize,
    pub zoom: i32,
    pub manual: bool,
    drag: Option<map::Drag>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReviewEditor {
    pub target: Target,
    pub input: Editor,
    pub base_seq: Option<u64>,
    pub retry_seq: Option<u64>,
}

#[derive(Clone, Debug)]
pub enum AppsMsg {
    /// A normalized app view from the root state. No SSE data enters this module.
    Open {
        view: Value,
        placement: Placement,
    },
    Sync(Value),
    OpenCanvasMap(String),
    Close,
    Resize {
        area: Rect,
        metrics: Metrics,
    },
    Tick(u64),
    LocalTimeOffset(i32),
    Key(KeyEvent),
    Pointer(MouseEvent, i32),
    Click(Position),
    Scroll(isize),
    Paste(String),
    /// A fresh contract idempotency key comes from the effect host.
    SendKey(String),
    Saved {
        request: u64,
        outcome: Value,
    },
    Sent {
        request: u64,
        outcome: Value,
    },
}

#[derive(Clone, Debug)]
pub enum Effect {
    OpenOwner(String),
    Close,
    Reload(String),
    Action {
        view_id: String,
        action: Value,
    },
    Save {
        view_id: String,
        request: u64,
        action: Value,
    },
    Send {
        view_id: String,
        request: u64,
        action: Value,
    },
    NeedSendKey,
    Comment(String),
    Copy(String),
    EditField(Value),
    OpenLink(String),
    Reveal {
        owner: String,
        key: String,
    },
    Picture(Box<PicturePanel>),
    Media {
        node: Value,
        play: bool,
    },
}

#[derive(Clone, Debug)]
pub(super) enum Save {
    Saving {
        request: u64,
        editor: Box<ReviewEditor>,
        body: Option<String>,
    },
    Saved(u64),
    Skipped(&'static str),
    Refused(Outcome, Option<String>),
}
#[derive(Clone, Debug)]
pub(super) enum Send {
    Sending { request: u64, key: String },
    Sent(String),
    Refused(Outcome, String),
}
