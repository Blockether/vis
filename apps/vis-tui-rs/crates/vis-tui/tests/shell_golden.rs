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
use vis_tui_grid::{Grid, assert_grid};
use vis_tui_theme::Theme;

#[test]
fn shell_matches_reference_cells() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut matched = 0;
    let mut failures = Vec::new();
    let mut entries: Vec<_> = fs::read_dir(root.join("golden/shell"))
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.extension().is_some_and(|e| e == "json"))
        .collect();
    entries.sort();
    for path in &entries {
        let expected = serde_json::from_slice::<Grid>(&fs::read(path).unwrap()).unwrap();
        let theme = Theme::by_id(&expected.theme).unwrap();
        let input_path = root.join(&expected.source.input);
        let input: Value = serde_json::from_slice(&fs::read(&input_path).unwrap()).unwrap();
        let kind = input_path.file_stem().unwrap().to_str().unwrap();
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
        let mut terminal =
            Terminal::new(TestBackend::new(expected.cols as u16, expected.rows as u16)).unwrap();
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
                            paint::fill(buf, layout.area(slot), glyph, paint::ink(theme, role));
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
                        shell::render(area, buf, &ShellState::default(), &model, &mut (), theme);
                    }
                }
            })
            .unwrap();
        match std::panic::catch_unwind(|| assert_grid(terminal.backend().buffer(), path)) {
            Ok(()) => matched += 1,
            Err(_) => failures.push(expected.id),
        }
    }
    println!("{matched}/{} shell grids match", entries.len());
    assert!(entries.len() >= 390);
    assert!(
        failures.is_empty(),
        "{} grid differences: {failures:?}",
        failures.len()
    );
}
