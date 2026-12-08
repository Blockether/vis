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

const HELPERS: &[&[&str]] = &[
    &["pbcopy"],
    &["wl-copy"],
    &["xclip", "-selection", "clipboard"],
    &["xsel", "--clipboard", "--input"],
    &["clip.exe"],
];

#[derive(Default)]
enum Strategy {
    #[default]
    Unknown,
    Helper(usize),
    Osc52,
}

/// Resolve the helper once. If it stops working, try the ordered list again.
#[derive(Default)]
pub struct Clipboard(Strategy);

impl Clipboard {
    pub async fn copy(&mut self, out: &mut impl std::io::Write, text: &str) -> std::io::Result<()> {
        if let Strategy::Helper(i) = self.0 {
            if helper(HELPERS[i], text).await {
                return Ok(());
            }
            self.0 = Strategy::Unknown;
        }
        if matches!(self.0, Strategy::Unknown) {
            for (i, argv) in HELPERS.iter().enumerate() {
                if helper(argv, text).await {
                    self.0 = Strategy::Helper(i);
                    return Ok(());
                }
            }
            self.0 = Strategy::Osc52;
        }
        let mux = Multiplexer::detect(
            std::env::var_os("TMUX").is_some(),
            std::env::var_os("STY").is_some(),
            std::env::var("TERM").ok().as_deref(),
        );
        write_osc52(out, text, mux)
    }

    pub fn large_fallback(&self, text: &str) -> bool {
        matches!(self.0, Strategy::Osc52) && text.len().saturating_mul(4) / 3 > 100_000
    }
}

async fn helper(argv: &[&str], text: &str) -> bool {
    use std::{process::Stdio, time::Duration};
    use tokio::{io::AsyncWriteExt, process::Command, time::timeout};
    let Ok(mut child) = Command::new(argv[0])
        .args(&argv[1..])
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .kill_on_drop(true)
        .spawn()
    else {
        return false;
    };
    let result = timeout(Duration::from_secs(1), async {
        if let Some(mut input) = child.stdin.take() {
            if argv[0] == "clip.exe" {
                let bytes: Vec<_> = std::iter::once(0xfeff)
                    .chain(text.encode_utf16())
                    .flat_map(u16::to_le_bytes)
                    .collect();
                input.write_all(&bytes).await?;
            } else {
                input.write_all(text.as_bytes()).await?;
            }
        }
        child.wait().await
    })
    .await;
    match result {
        Ok(Ok(status)) => status.success(),
        _ => {
            let _ = child.kill().await;
            false
        }
    }
}

fn write_osc52(out: &mut impl std::io::Write, text: &str, mux: Multiplexer) -> std::io::Result<()> {
    out.write_all(osc52(text, mux).as_bytes())?;
    out.flush()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn osc52_tmux_uses_both_paths_and_screen_chunks() {
        let mut out = Vec::new();
        write_osc52(&mut out, "é", Multiplexer::Tmux).unwrap();
        assert_eq!(
            out,
            b"\x1b]52;c;w6k=\x07\x1bPtmux;\x1b\x1b]52;c;w6k=\x07\x1b\\"
        );
        use Multiplexer as M;
        for (text, mux, expected) in [
            ("é", M::None, "\x1b]52;c;w6k=\x07"),
            ("ą", M::None, "\x1b]52;c;xIU=\x07"),
            (
                "hi",
                M::Tmux,
                "\x1b]52;c;aGk=\x07\x1bPtmux;\x1b\x1b]52;c;aGk=\x07\x1b\\",
            ),
        ] {
            assert_eq!(osc52(text, mux), expected, "{text}");
        }
        assert_eq!(M::detect(true, true, Some("screen")), M::Tmux);
        for text in ["é".repeat(32), "x".repeat(70)] {
            let screen = osc52(&text, M::Screen);
            assert_eq!(
                screen
                    .strip_prefix("\x1bP\x1b]52;c;")
                    .unwrap()
                    .find("\x1b\\\x1bP"),
                Some(76),
                "{text}"
            );
        }
    }
}
