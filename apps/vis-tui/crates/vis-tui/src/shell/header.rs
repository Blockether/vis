use ratatui::{buffer::Buffer, layout::Rect};
use serde::Deserialize;
use vis_tui_width::{ellipsize, width};

use super::{
    hit::Action,
    paint::{Chrome, bold, colors, fill, ink, row, text},
};

pub const HEIGHT: u16 = 3;
const GAP: usize = 3;

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct Header {
    pub title: Option<String>,
    pub session_id: Option<String>,
    pub channel_status: Vec<ChannelStatus>,
    pub breadcrumb: Option<Breadcrumb>,
}

#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default, rename_all = "kebab-case")]
pub struct ChannelStatus {
    pub text: String,
    pub phase: String,
    pub level: String,
    pub until: Option<u64>,
    pub updated_at_ms: u64,
}

#[derive(Clone, Debug, Deserialize)]
pub struct Breadcrumb {
    pub text: String,
    pub parent_id: String,
}

pub fn placeholder(title: Option<&str>) -> String {
    title
        .and_then(crate::view::session_preview)
        .unwrap_or_else(|| "Untitled session".into())
}

/// The copied form of a session id: `vis_session_id#<uuid>`, as in the Companion.
pub fn copied_session_id(id: &str) -> Option<String> {
    let id = id.trim();
    (!id.is_empty()).then(|| format!("vis_session_id#{id}"))
}

pub fn button(
    buf: &mut Buffer,
    area: Rect,
    col: usize,
    label: &str,
    action: Action,
    ctx: &mut Chrome<'_>,
) {
    let bounds = Rect::new(
        area.x.saturating_add(col as u16),
        area.y,
        width(label) as u16,
        area.height,
    )
    .intersection(area);
    let hovered = ctx.pointer.is_some_and(|p| bounds.contains(p));
    let palette = ctx.palette;
    let style = if hovered {
        bold(colors(
            palette,
            "header-active-tab-fg",
            "header-active-tab-accent",
        ))
    } else {
        colors(palette, "button-fg", "button-bg")
    };
    text(buf, area, col, label, style);
    ctx.hits.register(bounds, action);
}

pub fn render(buf: &mut Buffer, area: Rect, s: &Header, now_ms: u64, ctx: &mut Chrome<'_>) {
    if area.height == 0 {
        return;
    }
    let palette = ctx.palette;
    let cols = usize::from(area.width);
    let content = row(area, 1);
    let rule = ink(palette, "footer-fg-muted");
    fill(buf, row(area, 0), "─", rule);
    fill(buf, content, " ", ink(palette, "footer-fg"));
    fill(buf, row(area, HEIGHT - 1), "─", rule);
    let share = cols * 3 / 10;
    let left_w = share.min(60);
    let right_w = share.min(50).min(cols - left_w);
    let short = s
        .session_id
        .as_ref()
        .filter(|id| !id.is_empty())
        .map(|id| format!(" #{} ", id.chars().take(8).collect::<String>()));
    let badge_at = (cols - right_w).max(cols.saturating_sub(1 + short.as_deref().map_or(0, width)));
    let help = (cols > 120).then(|| {
        format!(
            " help ({}) ",
            ctx.keymap.chord("toggle-help").unwrap_or_default()
        )
    });
    let cluster_at = 1.max(badge_at.saturating_sub(1 + help.as_deref().map_or(0, width)));
    let limit = cluster_at.saturating_sub(GAP);
    let status = s
        .channel_status
        .iter()
        .filter(|entry| {
            !entry.text.is_empty()
                && entry.phase != "ready"
                && entry.until.is_none_or(|end| end > now_ms)
        })
        .max_by_key(|entry| entry.updated_at_ms);
    let status_text = status.map(|msg| ellipsize(&msg.text, left_w.saturating_sub(2)));
    let status_room = status_text.as_ref().map_or(0, |text| GAP + width(text));
    let crumb = s
        .breadcrumb
        .as_ref()
        .map(|crumb| format!("< {}", crumb.text));
    let title = crumb.unwrap_or_else(|| placeholder(s.title.as_deref()));
    let title = ellipsize(&title, limit.saturating_sub(1 + status_room));
    let title_width = width(&title);
    let status_at = 1 + title_width + usize::from(title_width > 0) * GAP;
    if let Some((status, label)) = status.zip(status_text)
        && status_at + width(&label) <= limit
    {
        let role = match status.level.as_str() {
            "success" => "footer-fg-strong",
            "warn" => "footer-warning-fg",
            "error" => "footer-error-fg",
            "info" => "footer-spinner-fg",
            _ => "footer-fg-muted",
        };
        text(buf, content, status_at, &label, bold(ink(palette, role)));
    }
    text(buf, content, 1, &title, bold(ink(palette, "header-fg")));
    if let Some(crumb) = &s.breadcrumb {
        ctx.hits.register(
            Rect::new(
                content.x.saturating_add(1),
                content.y,
                title_width as u16,
                content.height,
            ),
            Action::SwitchSession(crumb.parent_id.clone()),
        );
    }
    if let Some((short, id)) = short.zip(s.session_id.as_ref()) {
        button(
            buf,
            content,
            badge_at,
            &short,
            Action::CopyId(id.clone()),
            ctx,
        );
    }
    if let Some(help) = help {
        button(buf, content, cluster_at, &help, Action::Help, ctx);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::shell::hit::HitMap;
    use vis_tui_theme::{DEFAULT_ID, Theme};

    #[test]
    fn session_badge_copies_the_full_id_and_takes_the_right_slot() {
        let id = "123e4567-e89b-12d3-a456-426614174000";
        let model = Header {
            session_id: Some(id.into()),
            ..Header::default()
        };
        let theme = Theme::by_id(DEFAULT_ID).unwrap();
        for cols in [80, 140] {
            let area = Rect::new(0, 0, cols, HEIGHT);
            let mut buf = Buffer::empty(area);
            let mut hits = HitMap::default();
            render(
                &mut buf,
                area,
                &model,
                0,
                &mut Chrome {
                    palette: theme,
                    keymap: &crate::composer::keymap::BUILTIN,
                    pointer: None,
                    hits: &mut hits,
                },
            );
            hits.commit_frame();
            let mut copies = hits
                .current()
                .iter()
                .filter(|hit| matches!(hit.action, Action::CopyId(_)));
            let copy = copies.next().unwrap();
            let badge = " #123e4567 ";
            let w = width(badge) as u16;
            assert_eq!(copy.bounds, Rect::new(cols - w - 1, 1, w, 1));
            assert_eq!(copy.action, Action::CopyId(id.into()));
            assert!(copies.next().is_none());
        }
        assert_eq!(
            copied_session_id(&format!(" {id} ")),
            Some(format!("vis_session_id#{id}"))
        );
        assert_eq!(copied_session_id(" "), None);
    }
}
