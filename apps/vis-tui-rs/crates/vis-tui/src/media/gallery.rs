//! The session picture gallery. The terminal layer places the selected frame.

use ratatui::layout::{Position, Rect};
use serde_json::Value;

use super::{
    artifact_inspector::{Viewer, ViewerAction, ViewerFrame, ViewerKey},
    terminal_image::Pixels,
};
use crate::dialogs::{Key, Pointer, PointerKind};

pub const ID: &str = "image-gallery";

#[derive(Debug, Clone)]
pub struct Gallery {
    pub images: Vec<Value>,
    pub viewer: Viewer,
    pub area: Rect,
    drag: Option<Position>,
}

impl Gallery {
    pub fn newest(images: Vec<Value>) -> Self {
        let viewer = Viewer {
            index: images.len().saturating_sub(1),
            ..Viewer::default()
        };
        Self {
            images,
            viewer,
            area: Rect::ZERO,
            drag: None,
        }
    }

    pub fn title(&self) -> String {
        format!("Image {} of {}", self.viewer.index + 1, self.images.len())
    }

    fn size(&self) -> Option<Pixels> {
        let image = self.images.get(self.viewer.index)?;
        Some(Pixels {
            width: u32::try_from(image["width"].as_u64()?).ok()?,
            height: u32::try_from(image["height"].as_u64()?).ok()?,
        })
    }

    pub fn frame(&self, cell: Pixels) -> Option<(&Value, ViewerFrame)> {
        let image = self.images.get(self.viewer.index)?;
        let frame = self.viewer.frame(self.size()?, self.area, cell)?;
        Some((image, frame))
    }

    pub fn input(&mut self, key: Key, cell: Pixels) -> Option<ViewerAction> {
        let key = match key {
            Key::Pointer(pointer) => {
                self.pointer(pointer, cell);
                return None;
            }
            Key::Escape => ViewerKey::Close,
            Key::Enter => ViewerKey::Open,
            Key::Left => ViewerKey::Left,
            Key::Right => ViewerKey::Right,
            Key::Up => ViewerKey::Up,
            Key::Down => ViewerKey::Down,
            Key::Home => ViewerKey::Home,
            Key::End => ViewerKey::End,
            Key::PageUp => ViewerKey::PageUp,
            Key::PageDown => ViewerKey::PageDown,
            Key::Char {
                ch,
                ctrl: false,
                alt: false,
            } => match ch {
                'q' | 'Q' => ViewerKey::Close,
                'o' | 'O' => ViewerKey::Open,
                '+' | '=' => ViewerKey::ZoomIn,
                '-' | '_' => ViewerKey::ZoomOut,
                '0' => ViewerKey::Fit,
                '1'..='9' => ViewerKey::Number(ch.to_digit(10)? as usize),
                _ => return None,
            },
            _ => return None,
        };
        self.drag = None;
        let geom = self.size().map(|size| (size, self.area, cell));
        self.viewer.update(key, self.images.len(), geom)
    }

    fn pointer(&mut self, pointer: Pointer, cell: Pixels) {
        let Some(size) = self.size() else { return };
        let Some(frame) = self.viewer.frame(size, self.area, cell) else {
            return;
        };
        let inside = frame.area.contains(pointer.point);
        let Position { x, y } = pointer.point;
        match pointer.kind {
            PointerKind::Wheel(n) if inside && n != 0 => {
                let zoom = if n < 0 { 1.25 } else { 1.0 / 1.25 };
                self.drag = None;
                self.viewer
                    .zoom_at(zoom, Some((x, y)), size, self.area, cell);
            }
            PointerKind::Down if inside && self.viewer.zoom > 1.0 => {
                self.drag = Some(pointer.point);
            }
            PointerKind::Drag if self.drag.is_some() => {
                let Some(from) = self.drag else { return };
                let dx = (f64::from(from.x) - f64::from(x)) * frame.scale * f64::from(cell.width);
                let dy = (f64::from(from.y) - f64::from(y)) * frame.scale * f64::from(cell.height);
                self.viewer.pan(dx, dy, size, self.area, cell);
                self.drag = Some(pointer.point);
            }
            PointerKind::Up => self.drag = None,
            _ => {}
        }
    }
}
