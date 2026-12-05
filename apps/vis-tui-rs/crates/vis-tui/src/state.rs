//! Root state and message reduction. I/O runs outside this module.

use vis_tui_theme::{Scheme, Theme};
use vis_tui_wire::model::Session;

#[derive(Debug)]
pub enum Message {
    Sessions(Vec<Session>),
    Opened(Session),
    ClosedSession,
    GatewayError(String),
    Scheme(Scheme),
    Move(i32),
    Resize,
}

pub struct App {
    pub sessions: Vec<Session>,
    pub selected: usize,
    pub opened: Option<Session>,
    pub status: String,
    pub scheme: Scheme,
    pub theme_id: Option<String>,
}

impl App {
    pub fn new(theme_id: Option<String>) -> Self {
        Self {
            sessions: Vec::new(),
            selected: 0,
            opened: None,
            status: "Connecting to the gateway…".into(),
            scheme: Scheme::Light,
            theme_id,
        }
    }

    pub fn theme(&self) -> &'static Theme {
        Theme::resolve(self.theme_id.as_deref(), self.scheme)
    }

    pub fn selected_session(&self) -> Option<&Session> {
        self.sessions.get(self.selected)
    }

    /// Return true if the screen must be painted.
    pub fn update(&mut self, message: Message) -> bool {
        match message {
            Message::Sessions(sessions) => {
                let unchanged = self.sessions == sessions && self.status.is_empty();
                let selected = self.selected_session().map(|session| session.id.as_str());
                self.selected = selected
                    .and_then(|id| sessions.iter().position(|session| session.id == id))
                    .unwrap_or(self.selected.min(sessions.len().saturating_sub(1)));
                self.sessions = sessions;
                self.status.clear();
                !unchanged
            }
            Message::Opened(session) => {
                let changed = self.opened.as_ref() != Some(&session);
                self.opened = Some(session);
                changed
            }
            Message::ClosedSession => self.opened.take().is_some(),
            Message::GatewayError(error) => {
                let changed = self.status != error;
                self.status = error;
                changed
            }
            Message::Scheme(scheme) => {
                let theme = self.theme().name.as_str();
                self.scheme = scheme;
                self.theme().name != theme
            }
            Message::Move(offset) => {
                let to = self
                    .selected
                    .saturating_add_signed(offset as isize)
                    .min(self.sessions.len().saturating_sub(1));
                let changed = self.selected != to;
                self.selected = to;
                changed
            }
            Message::Resize => true,
        }
    }
}
