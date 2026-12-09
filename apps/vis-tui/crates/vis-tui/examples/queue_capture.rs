//! Capture the queue and prompt with the production painters.
use anyhow::Result;
use ratatui::{buffer::Buffer, layout::Rect, style::Style};
use std::{env, fs, path::PathBuf};
use vis_tui::composer::{self, ComposerState, keymap::BUILTIN, queue};
use vis_tui_grid::{Grid, write_capture_png};
use vis_tui_theme::Theme;

fn main() -> Result<()> {
    let out = PathBuf::from(
        env::args()
            .nth(1)
            .unwrap_or_else(|| "/tmp/vis-queue".into()),
    );
    fs::create_dir_all(&out)?;
    let rows = [
        queue::Row {
            text: "Usuń nieużywaną komendę channels.".into(),
            turn_id: Some("first".into()),
            ..Default::default()
        },
        queue::Row {
            text: "Sprawdź też podpowiedzi w /help.".into(),
            turn_id: Some("second".into()),
            ..Default::default()
        },
    ];
    for theme in ["vis-light", "vis-dark"] {
        let palette = Theme::by_id(theme).unwrap();
        for focused in [false, true] {
            let focus = queue::Focus::default();
            let tray = queue::Tray {
                rows: &rows,
                focus: focused.then_some(&focus),
                running: true,
                session_id: "preview",
                ..Default::default()
            };
            let h = queue::height(tray) as u16;
            let cols = 100;
            let mut buffer = Buffer::empty(Rect::new(0, 0, cols, h + 4));
            for cell in &mut buffer.content {
                cell.set_style(
                    Style::default()
                        .fg(palette.color("text-fg"))
                        .bg(palette.color("terminal-bg")),
                );
            }
            queue::render(
                Rect::new(0, 0, cols, h),
                &mut buffer,
                tray,
                palette,
                &BUILTIN,
                palette.zebra_bg(palette.zebra_bg(palette.color("terminal-bg"))),
            );
            composer::render(
                Rect::new(0, h, cols, 3),
                &mut buffer,
                &ComposerState::default(),
                palette,
            );
            let grid = Grid::from_buffer(&buffer, theme);
            let name = format!("{theme}-{}", if focused { "focus" } else { "rest" });
            fs::write(
                out.join(format!("{name}.json")),
                serde_json::to_vec_pretty(&grid)?,
            )?;
            write_capture_png(&grid, out.join(format!("{name}.png")), false)?;
        }
    }
    println!("{}", out.display());
    Ok(())
}
