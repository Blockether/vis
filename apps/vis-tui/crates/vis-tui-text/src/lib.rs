//! Text layout for Vis terminal clients.

pub mod ansi;
pub mod columns;
pub mod file_link;
pub mod format;
pub mod markdown;
pub mod table;
pub mod util;
pub mod web_link;

pub use vis_tui_width::*;

/// Colors are theme roles, not concrete theme values.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Style {
    pub fg: &'static str,
    pub bg: &'static str,
    pub bold: bool,
    pub italic: bool,
    pub underline: bool,
    pub strike: bool,
    pub reverse: bool,
}

impl Style {
    pub const fn new(fg: &'static str, bg: &'static str) -> Self {
        Self {
            fg,
            bg,
            bold: false,
            italic: false,
            underline: false,
            strike: false,
            reverse: false,
        }
    }
}

pub const CODE: Style = Style::new("code-block-fg", "code-block-bg");
pub const ANSWER: Style = Style::new("answer-fg", "answer-bg");
pub const DIALOG: Style = Style::new("dialog-fg", "dialog-bg");

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct StyledRun {
    pub text: String,
    pub style: Style,
}

impl StyledRun {
    pub fn new(text: impl Into<String>, style: Style) -> Self {
        Self {
            text: text.into(),
            style,
        }
    }
}
