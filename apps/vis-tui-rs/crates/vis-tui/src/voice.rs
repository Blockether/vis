//! Voice state, status paint, and effects for the terminal client.

#[macro_use]
mod sample;
mod picker;
mod playback;
pub mod recorder;
pub mod recordings;
mod runtime;
mod state;

#[cfg(test)]
mod tests;
#[cfg(test)]
mod wire_tests;

pub use picker::{
    RECORDINGS_DIALOG, recording_input, recording_modal, recording_selection, sync_recording_modal,
};
pub use runtime::VoiceRuntime;
pub use state::{
    Level, RecordingPicker, Status, VoiceEffect, VoiceMsg, VoiceOwner, VoiceState, update,
};

use cpal::traits::HostTrait;
use ratatui::{
    buffer::{Buffer, CellDiffOption},
    layout::Rect,
    style::{Color, Modifier, Style},
};
use std::{
    env,
    io::{self, Write},
    num::NonZeroU16,
};
use vis_tui_theme::Palette;

/// Query supported devices and paths without opening a stream.
pub fn diagnostics(
    os: &str,
    providers: usize,
    mixers: usize,
    input: &str,
    output: &str,
    path: impl Fn(&str) -> Option<std::path::PathBuf>,
) -> String {
    use std::fmt::Write as _;
    let mut text = format!(
        "providers={providers}\nmixers={mixers}\ntarget-line={input}\nsource-line={output}\n"
    );
    for backend in recorder::programs(os) {
        let found = path(backend.command);
        let found = found.as_deref().map(|p| p.to_string_lossy());
        let _ = writeln!(
            text,
            "{}={}",
            backend.name,
            found.as_deref().unwrap_or("unavailable")
        );
    }
    text
}

/// CLI entry point for `--check-audio`.
pub fn check() {
    let host = cpal::default_host();
    let mixers = host.devices().map_or(0, Iterator::count);
    let providers = cpal::available_hosts().len();
    let input = host.default_input_device().map_or_else(
        || "unavailable: no default input device".into(),
        |device| line_status(recorder::input_config(&device)),
    );
    let output = host.default_output_device().map_or_else(
        || "unavailable: no default output device".into(),
        |device| line_status(playback::output_config(&device, 1, 16000)),
    );
    let text = diagnostics(
        env::consts::OS,
        providers,
        mixers,
        &input,
        &output,
        recorder::executable_path,
    );
    let _ = io::stdout().write_all(text.as_bytes());
}

fn line_status<T>(status: Result<T, cpal::Error>) -> String {
    status.map_or_else(|e| format!("unavailable: {e}"), |_| "available".into())
}

/// Paint the voice status inside the space that the header reserves for it.
/// The surrounding header owns the background, title, and action chips.
pub fn render(area: Rect, buffer: &mut Buffer, state: &VoiceState, palette: &dyn Palette) {
    if let Some(status) = state.status() {
        render_status(area, buffer, status, palette);
    }
}

pub fn render_status(area: Rect, buffer: &mut Buffer, status: &Status, palette: &dyn Palette) {
    let area = area.intersection(buffer.area);
    if area.is_empty() || status.text.is_empty() {
        return;
    }
    let style = Style::default()
        .fg(palette.color(status.level.role()).unwrap_or(Color::Reset))
        .bg(palette.color("terminal-bg").unwrap_or(Color::Reset))
        .add_modifier(Modifier::BOLD);
    let text = vis_tui_width::ellipsize(&status.text, usize::from(area.width));
    paint_cells(area, buffer, &text, style);
}

fn paint_cells(area: Rect, buffer: &mut Buffer, text: &str, style: Style) {
    let mut x = area.x;
    for (cell, width) in vis_tui_width::graphemes(text) {
        let Some(width) = NonZeroU16::new(width as u16) else {
            continue;
        };
        if x.saturating_add(width.get()) > area.right() {
            break;
        }
        let symbol = if cell.chars().any(char::is_control) {
            " "
        } else {
            cell
        };
        buffer[(x, area.y)]
            .set_symbol(symbol)
            .set_style(style)
            .set_diff_option(CellDiffOption::ForcedWidth(width));
        for follow in 1..width.get() {
            buffer[(x + follow, area.y)].reset();
        }
        x += width.get();
    }
}

/// The reference passes its answer as a single text paragraph. Fold runs of
/// ASCII whitespace around a line feed, but keep inline spacing and markup.
fn speech_text(text: &str) -> String {
    fn whitespace(byte: u8) -> bool {
        matches!(byte, b' ' | b'\t'..=b'\r')
    }
    let mut out = String::new();
    let mut start = 0;
    for (i, byte) in text.bytes().enumerate() {
        if byte != b'\n' || i < start {
            continue;
        }
        out.push_str(
            text[start..i].trim_end_matches(|c: char| c.is_ascii() && whitespace(c as u8)),
        );
        out.push(' ');
        start = i
            + 1
            + text.as_bytes()[i + 1..]
                .iter()
                .take_while(|&&byte| whitespace(byte))
                .count();
    }
    out.push_str(&text[start..]);
    out.trim_matches(|c| c <= '\u{20}').into()
}
