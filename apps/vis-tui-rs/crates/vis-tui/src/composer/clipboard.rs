//! Native clipboard and terminal fallback. A copy must come from a user action.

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

/// Keep the native handle alive: on X11 it owns the selection it sets.
#[derive(Default)]
pub struct Clipboard(Option<arboard::Clipboard>);

impl Clipboard {
    pub fn copy(&mut self, out: &mut impl std::io::Write, text: &str) -> std::io::Result<()> {
        let mux = Multiplexer::detect(
            std::env::var_os("TMUX").is_some(),
            std::env::var_os("STY").is_some(),
            std::env::var("TERM").ok().as_deref(),
        );
        copy_with(out, text, mux, |text| {
            if self.0.is_none() {
                self.0 = arboard::Clipboard::new().ok();
            }
            self.0
                .as_mut()
                .is_some_and(|clipboard| clipboard.set_text(text).is_ok())
        })
    }
}

fn copy_with(
    out: &mut impl std::io::Write,
    text: &str,
    mux: Multiplexer,
    native: impl FnOnce(&str) -> bool,
) -> std::io::Result<()> {
    if !native(text) {
        out.write_all(osc52(text, mux).as_bytes())?;
        out.flush()?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn copies_with_native_clipboard_first_then_osc52() {
        let mut out = Vec::new();
        copy_with(&mut out, "é", Multiplexer::None, |text| text == "é").unwrap();
        assert!(out.is_empty());
        copy_with(&mut out, "é", Multiplexer::Tmux, |_| false).unwrap();
        assert_eq!(
            out,
            b"\x1b]52;c;w6k=\x07\x1bPtmux;\x1b\x1b]52;c;w6k=\x07\x1b\\"
        );
    }
}
