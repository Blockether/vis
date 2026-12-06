//! Terminal clipboard fallback. The host writes this only after a copy action.

use base64::{Engine as _, engine::general_purpose::STANDARD};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Multiplexer {
    #[default]
    None,
    Tmux,
    Screen,
}

impl Multiplexer {
    pub fn detect(tmux: bool, sty: bool, term: Option<&str>) -> Self {
        if tmux {
            Self::Tmux
        } else if sty && term.is_some_and(|term| term.starts_with("screen")) {
            Self::Screen
        } else {
            Self::None
        }
    }
}

pub fn osc52(text: &str, mux: Multiplexer) -> String {
    let encoded = STANDARD.encode(text);
    let plain = format!("\x1b]52;c;{encoded}\x07");
    match mux {
        Multiplexer::None => plain,
        Multiplexer::Tmux => format!(
            "{plain}\x1bPtmux;{}\x1b\\",
            plain.replace('\x1b', "\x1b\x1b")
        ),
        Multiplexer::Screen => {
            let chunks = encoded
                .as_bytes()
                .chunks(76)
                .map(|p| std::str::from_utf8(p).expect("ASCII base64"))
                .collect::<Vec<_>>()
                .join("\x1b\\\x1bP");
            format!("\x1bP\x1b]52;c;{chunks}\x07\x1b\\")
        }
    }
}
