use ratatui::{Terminal, backend::TestBackend, layout::Rect};
use serde_json::Value;
use vis_tui::live_views::{
    Pane, PanelState,
    form::{self, FormState},
    model::{count, flag, items, text},
    paint,
};
use vis_tui_theme::Theme;

fn pane(input: &Value) -> Pane {
    let mut p = Pane::opened(input["view"].clone());
    p.offset = count(&input["offset"]);
    p.following = flag(&input["is_following"]);
    p.minimized = flag(&input["is_minimized"]);
    p.stop = input["stop"].as_str().map(str::to_owned);
    p.disclosures = serde_json::from_value(input["disclosures"].clone()).unwrap_or_default();
    p.expanded = serde_json::from_value(input["expanded"].clone()).unwrap_or_default();
    p.widths = serde_json::from_value(input["widths"].clone()).unwrap_or_default();
    p.fresh_nodes = serde_json::from_value(input["fresh"]["nodes"].clone()).unwrap_or_default();
    p.fresh_items = serde_json::from_value(input["fresh"]["items"].clone()).unwrap_or_default();
    p
}
fn ask(input: &Value) -> FormState {
    let mut state = FormState::new(input["request"].clone());
    state.values = serde_json::from_value(input["values"].clone()).unwrap_or_default();
    state.errors = serde_json::from_value(input["errors"].clone()).unwrap_or_default();
    state.focus = count(&input["focus"]);
    state
}
pub fn render_fixture(input: &Value, theme: &Theme) -> Terminal<TestBackend> {
    let (surface, spec) = if input.get("human_input").is_some() {
        ("ask", &input["human_input"])
    } else if input.get("live_view").is_some() {
        ("band", &input["live_view"])
    } else {
        (text(&input["surface"]), input)
    };
    let size = (count(&spec["cols"]) as u16, count(&spec["rows"]) as u16);
    let mut terminal = Terminal::new(TestBackend::new(size.0, size.1)).unwrap();
    terminal
        .draw(|frame| {
            let area = frame.area();
            let buffer = frame.buffer_mut();
            let prompt = spec["prompt_h"].as_u64().unwrap_or(3) as u16;
            let now = spec["now_ms"].as_i64().unwrap_or(0);
            let content_top = spec["content_top"].as_u64().unwrap_or(1) as u16;
            let body = Rect::new(0, content_top, area.width, area.height - content_top);
            match surface {
                "ask" => {
                    form::render(body, buffer, &ask(&spec["form"]), theme, prompt);
                }
                "band" => {
                    let panes = if spec.get("panes").is_some() {
                        items(&spec["panes"]).iter().map(pane).collect()
                    } else if let Some(record) = spec["recording"].as_str() {
                        vec![Pane::recorded(record, "s1").unwrap()]
                    } else {
                        vec![pane(&spec["pane"])]
                    };
                    paint::band(body, buffer, &panes, theme, prompt, now);
                }
                "inline" => {
                    let pane = if let Some(record) = spec["recording"].as_str() {
                        Pane::recorded(record, "s1").unwrap()
                    } else {
                        pane(&spec["pane"])
                    };
                    paint::inline(Rect::new(2, 4, area.width - 4, 1), buffer, &pane, theme);
                }
                "panel" => {
                    paint::panel(
                        area,
                        buffer,
                        &[pane(&spec["pane"])],
                        &PanelState::default(),
                        theme,
                        now,
                    );
                }
                _ => panic!("Unknown fixture surface: {surface}"),
            }
        })
        .unwrap();
    terminal
}
