//! The live C-x key map as a transient band above the prompt.

use ratatui::{buffer::Buffer, layout::Rect};
use serde_json::Value;
use vis_tui_theme::Palette;

use crate::{
    agent_team::model,
    dialogs::transient::{self, BandRegion, BandState},
    media::terminal_image,
    state::App,
    voice::recordings,
};

use super::{
    layout::{Layout, Slot},
    runtime::Runtime,
};

impl Runtime {
    pub(crate) fn paint_prefix(
        &self,
        app: &App,
        layout: &Layout,
        buf: &mut Buffer,
        palette: &dyn Palette,
    ) -> Rect {
        let Some(group) = self.prompt.editor.prefix_group() else {
            return Rect::ZERO;
        };
        let hints = self
            .prompt
            .editor
            .keymap()
            .prefix_hints(group, |tag| self.prefix_show(app, tag));
        let spec = transient::Spec {
            title: Some(hints.title),
            groups: vec![transient::Group {
                title: hints.heading,
                items: hints
                    .items
                    .into_iter()
                    .map(|hint| transient::Item {
                        key: hint.key,
                        kind: transient::Kind::Action,
                        id: hint.key.to_string(),
                        label: hint.label,
                        description: hint.description,
                        arg: None,
                        prompt: None,
                        mask: None,
                        secret: None,
                    })
                    .collect(),
            }],
            ..transient::Spec::default()
        };
        let body = layout.area(Slot::Transcript);
        let window = layout.area(Slot::Overlay);
        let area = Rect::new(body.x, window.y, body.width, window.height);
        let region = BandRegion::over_prompt(
            area,
            body.y.saturating_add(layout.area(Slot::Dock).height),
            layout.area(Slot::Composer).height,
        );
        transient::render_band(area, buf, region, &spec, &BandState::default(), palette)
    }

    fn prefix_show(&self, app: &App, tag: &str) -> bool {
        if tag == "has-apps" {
            return app
                .fleet_apps
                .marker(
                    app.active_session()
                        .map_or(0, |s| self.session_app_count(&s.id)),
                )
                .is_some();
        }
        let Some(session) = app.active_session() else {
            return false;
        };
        let turns = || {
            session
                .turns
                .iter()
                .chain(session.active_turn.iter().map(|a| &a.turn))
        };
        let image = |v: &Value| {
            v["storage"] != "reference"
                && v["media_type"]
                    .as_str()
                    .is_some_and(|s| s.starts_with("image/"))
        };
        let images = || {
            turns().any(|t| {
                t.attachments.iter().any(image)
                    || t.trace.iter().any(|i| i.attachments.iter().any(image))
            })
        };
        match tag {
            "multi-tab" => {
                app.tabs()
                    .filter(|s| s.project_id == session.project_id)
                    .take(2)
                    .count()
                    > 1
            }
            "has-turns" => turns().next().is_some(),
            "has-group" => session.group_id.as_ref().is_some_and(|id| !id.is_empty()),
            "codex" => session
                .model
                .as_ref()
                .is_some_and(|m| m["provider"] == "openai-codex"),
            "has-panel" => self
                .live
                .get(&session.id)
                .is_some_and(|l| l.panes.iter().any(|p| p.placement() == "panel")),
            "has-background" => !self.background.rows.is_empty() || self.background.agent_count > 0,
            "has-images" => images(),
            "image-viewer" => {
                images()
                    && terminal_image::detect(|k| std::env::var(k).ok())
                        != terminal_image::Protocol::Text
            }
            "has-recordings" => turns().any(|t| {
                recordings::recording_descriptors(t.id.as_deref(), &t.attachments)
                    .next()
                    .is_some()
                    || t.trace.iter().any(|i| {
                        i.attachments
                            .iter()
                            .any(|a| recordings::produced_recording(i.id.as_deref(), a).is_some())
                    })
            }),
            "has-agents" => !session.team.agents.is_empty(),
            "child-session" => model::breadcrumb(&session.id, &self.agents).is_some(),
            _ => true,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn prefix_lists_apps_when_the_global_picker_has_a_view() {
        let runtime = Runtime::default();
        let mut app = App::new(None);
        assert!(!runtime.prefix_show(&app, "has-apps"));
        app.fleet_apps
            .loaded(json!([{"id":"board", "is_closed":false}]));
        assert!(runtime.prefix_show(&app, "has-apps"));
        app.fleet_apps
            .loaded(json!([{"id":"board", "is_closed":true, "seq":1}]));
        assert!(!runtime.prefix_show(&app, "has-apps"));
    }
}
