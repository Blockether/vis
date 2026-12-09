#[path = "support/render.rs"]
mod render_check;

use ratatui::{Terminal, backend::TestBackend};
use serde_json::Value;
use std::{fs, path::Path};
use vis_tui::shell::{
    self, Model, ShellState,
    footer::{self, Footer, Usage},
    header::{self, Header},
    hit::HitMap,
    layout::{self, Heights, Slot},
    paint,
    paint::Chrome,
};
use vis_tui_theme::Theme;

#[test]
fn shell_keeps_chrome_in_its_rows() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../fixtures/shell/inputs");
    let mut entries: Vec<_> = fs::read_dir(root)
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect();
    entries.sort();
    assert_eq!(entries.len(), 13);
    for input_path in &entries {
        let input: Value = serde_json::from_slice(&fs::read(input_path).unwrap()).unwrap();
        let kind = input_path.file_stem().unwrap().to_str().unwrap();
        for (cols, full_rows) in [(80, 24), (120, 40), (200, 60)] {
            let rows = if kind.starts_with("header") {
                3
            } else if kind.contains("footer") {
                2
            } else {
                full_rows
            };
            for theme in Theme::all() {
                let now = input["now-ms"].as_u64().unwrap();
                let mut footer: Footer = serde_json::from_value(input.clone()).unwrap();
                footer.reasoning = Some("balanced".into());
                for message in input["messages"].as_array().into_iter().flatten() {
                    footer.usage = Usage {
                        input: message["tokens"]["input"].as_i64().unwrap(),
                        output: message["tokens"]["output"].as_i64().unwrap(),
                        cached: message["tokens"]["cached"].as_i64().unwrap(),
                        cost: message["cost"]["total_cost"].as_f64().unwrap(),
                    };
                }
                let header: Header = serde_json::from_value(input.clone()).unwrap();
                let mut terminal = Terminal::new(TestBackend::new(cols, rows)).unwrap();
                terminal
                    .draw(|frame| {
                        let area = frame.area();
                        let buf = frame.buffer_mut();
                        let mut hits = HitMap::default();
                        match kind {
                            "header" | "header-long" => header::render(
                                buf,
                                area,
                                &header,
                                now,
                                &mut Chrome {
                                    hits: &mut hits,
                                    pointer: None,
                                    palette: theme,
                                    keymap: &vis_tui::composer::keymap::BUILTIN,
                                },
                            ),
                            "footer" | "footer-quota" | "footer-grouped" | "model-footer" => {
                                footer::render(
                                    buf,
                                    area,
                                    &footer,
                                    now,
                                    kind == "model-footer",
                                    &mut Chrome {
                                        hits: &mut hits,
                                        pointer: None,
                                        palette: theme,
                                        keymap: &vis_tui::composer::keymap::BUILTIN,
                                    },
                                )
                            }
                            "frame" => {
                                let n = |k: &str| input[k].as_u64().unwrap() as u16;
                                let layout = layout::frame(
                                    area,
                                    Heights {
                                        header: 3,
                                        dock: n("dock"),
                                        queue: 0,
                                        attachments: n("attachments"),
                                        composer: n("composer"),
                                        footer: 2,
                                    },
                                );
                                for (slot, glyph, role) in [
                                    (Slot::Header, "H", "header-fg"),
                                    (Slot::HeaderGap, "·", "text-fg"),
                                    (Slot::Transcript, "T", "text-fg"),
                                    (Slot::Dock, "D", "footer-fg-strong"),
                                    (Slot::Echo, "E", "footer-fg-muted"),
                                    (Slot::Attachments, "A", "dialog-fg"),
                                    (Slot::Composer, "C", "box-fg"),
                                    (Slot::Footer, "F", "footer-fg"),
                                ] {
                                    paint::fill(
                                        buf,
                                        layout.area(slot),
                                        glyph,
                                        paint::ink(theme, role),
                                    );
                                }
                            }
                            _ => {
                                let model = Model {
                                    header,
                                    footer,
                                    empty: true,
                                    zen: input["zen"].as_bool().unwrap_or(false),
                                    loading: input["loading"].as_bool().unwrap_or(false),
                                    building: input["building"].as_bool().unwrap_or(false),
                                    subagent: input["parent"].is_string(),
                                    now_ms: now,
                                    ..Model::default()
                                };
                                shell::render(
                                    area,
                                    buf,
                                    &ShellState::default(),
                                    &model,
                                    &mut (),
                                    theme,
                                );
                            }
                        }
                    })
                    .unwrap();
                let expected: &[&str] = match kind {
                    "header" => &["Chat", "Recording", "#123e4567"],
                    "header-long" => &["A current conversation", "#123e4567"],
                    "footer" => &["reasoning: balanced", "vis (main", "Loading limits"],
                    "footer-grouped" => &["Codex 5h", "7d"],
                    "footer-quota" => &["Chat unlimited", "Completions unlimited"],
                    "model-footer" => &["openai/google/gemma-4-12b-qat"],
                    "frame" => &["HHH", "TTT", "CCC", "FFF"],
                    "empty-agent" => &["Child", "#123e4567"],
                    "empty-loading" => &["Loading session", "cancel"],
                    "empty-building" => &["Starting session"],
                    "empty-zen" => &["──"],
                    _ => &["Untitled session"],
                };
                let buffer = terminal.backend().buffer();
                render_check::assert_text(buffer, kind, expected);
                if kind == "frame" {
                    let rows = render_check::rows(buffer);
                    assert!(rows[..3].iter().all(|row| row.starts_with("HHH")));
                    assert!(!rows[3..].iter().any(|row| row.starts_with("HHH")));
                    let footer_start = rows.len() - 2;
                    assert!(
                        rows[footer_start..]
                            .iter()
                            .all(|row| row.starts_with("FFF"))
                    );
                    assert!(
                        !rows[..footer_start]
                            .iter()
                            .any(|row| row.starts_with("FFF"))
                    );
                }
            }
        }
    }
}
