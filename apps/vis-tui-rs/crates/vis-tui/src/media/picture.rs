//! Image dimensions, bounded decoding, and the app picture panel.
use std::{
    io::Cursor,
    sync::{Arc, LazyLock},
};

use base64::{Engine as _, engine::general_purpose::STANDARD};
use image::{
    DynamicImage, ImageFormat, ImageReader, Rgba, RgbaImage,
    imageops::{FilterType, overlay, resize},
};
use ratatui::{buffer::Buffer, layout::Rect, style::Color};
use serde_json::Value;
use vis_tui_theme::Palette;
use vis_tui_width::{ellipsize, pad_right};

use super::terminal_image::{Crop, Pixels};
use super::{fill, ink, put};

static BOUNDS: LazyLock<(usize, u64)> = LazyLock::new(|| {
    let schema: Value = serde_json::from_str(include_str!(
        "../../../../../../packages/vis-contract/resources/vis-contract/schema/view.json"
    ))
    .expect("view schema");
    let picture = &schema["$defs"]["picture"];
    (
        picture["properties"]["data"]["maxLength"]
            .as_u64()
            .expect("picture byte bound") as usize,
        picture["x-vis-max-pixels"]
            .as_u64()
            .expect("picture pixel bound"),
    )
});

pub const MAX_PICTURE_ROWS: u16 = 12;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Picture {
    pub mime: String,
    pub data: Option<Arc<str>>,
    pub width: Option<u32>,
    pub height: Option<u32>,
    pub bytes: Option<u64>,
}

impl Picture {
    pub fn from_wire(value: &Value) -> Self {
        let get = |key| value[key].as_u64().and_then(|n| u32::try_from(n).ok());
        Self {
            mime: value["media_type"].as_str().unwrap_or_default().into(),
            data: value["data"]
                .as_str()
                .filter(|s| !s.is_empty())
                .map(Arc::from),
            width: get("width"),
            height: get("height"),
            bytes: value["bytes"].as_u64(),
        }
    }

    pub fn info(&self) -> String {
        let mut info = self
            .mime
            .strip_prefix("image/")
            .unwrap_or(&self.mime)
            .to_ascii_uppercase();
        if let Some((w, h)) = self.width.zip(self.height) {
            info += &format!(" · {w}x{h}");
        }
        if let Some(n) = self
            .bytes
            .or_else(|| self.data.as_ref().map(|s| byte_count(s)))
        {
            info += " · ";
            info += &size_text(n);
        }
        info
    }
}

pub fn byte_count(data: &str) -> u64 {
    (data.len() as u64 * 3 / 4)
        .saturating_sub(data.bytes().rev().take_while(|&b| b == b'=').count() as u64)
}

pub fn size_text(n: u64) -> String {
    if n < 1024 {
        format!("{n} B")
    } else if n < 1 << 20 {
        format!("{} KB", (n as f64 / 1024.0).round())
    } else {
        format!("{:.1} MB", (n as f64 / 1_048_576.0 * 10.0).round() / 10.0)
    }
}

pub fn data_bytes(data: &str) -> Option<Vec<u8>> {
    let encoded = if data.bytes().any(|b| b.is_ascii_whitespace()) {
        std::borrow::Cow::Owned(
            data.chars()
                .filter(|c| !c.is_ascii_whitespace())
                .collect::<String>(),
        )
    } else {
        std::borrow::Cow::Borrowed(data)
    };
    if encoded.len() > BOUNDS.0 {
        return None;
    }
    STANDARD.decode(encoded.as_bytes()).ok().or_else(|| {
        base64::engine::general_purpose::STANDARD_NO_PAD
            .decode(encoded.as_bytes())
            .ok()
    })
}

fn u16be(data: &[u8], i: usize) -> Option<u32> {
    Some(u16::from_be_bytes(data.get(i..i + 2)?.try_into().ok()?).into())
}
fn u16le(data: &[u8], i: usize) -> Option<u32> {
    Some(u16::from_le_bytes(data.get(i..i + 2)?.try_into().ok()?).into())
}
fn u32be(data: &[u8], i: usize) -> Option<u32> {
    Some(u32::from_be_bytes(data.get(i..i + 4)?.try_into().ok()?))
}
fn u32le(data: &[u8], i: usize) -> Option<u32> {
    Some(u32::from_le_bytes(data.get(i..i + 4)?.try_into().ok()?))
}

/// Header only. No pixel allocation is needed for placement.
pub fn image_dimensions(data: &[u8], mime: &str) -> Option<Pixels> {
    let (width, height) = match mime {
        "image/png" => (u32be(data, 16)?, u32be(data, 20)?),
        "image/gif" => (u16le(data, 6)?, u16le(data, 8)?),
        "image/bmp" => (u32le(data, 18)?, (u32le(data, 22)? as i32).unsigned_abs()),
        "image/webp" => match (data.get(12..16)?, data.len() >= 30) {
            (b"VP8 ", true) => (u16le(data, 26)? & 0x3fff, u16le(data, 28)? & 0x3fff),
            (b"VP8L", true) => {
                let bits = u32le(data, 21)?;
                (1 + (bits & 0x3fff), 1 + ((bits >> 14) & 0x3fff))
            }
            (b"VP8X", true) => (
                1 + (u32le(data, 24)? & 0xff_ffff),
                1 + u32le(data, 26)? / 256,
            ),
            _ => return None,
        },
        "image/jpeg" => {
            let mut off = 2;
            loop {
                if data.len().saturating_sub(off) <= 9 {
                    return None;
                }
                if data[off] != 0xff {
                    off += 1;
                    continue;
                }
                if matches!(data[off + 1], 0xc0..=0xc2) {
                    break (u16be(data, off + 7)?, u16be(data, off + 5)?);
                }
                let size = u16be(data, off + 2)? as usize;
                if size < 2 {
                    return None;
                }
                off += 2 + size;
            }
        }
        _ => return None,
    };
    Some(Pixels { width, height })
}

pub(crate) fn pixel_bound(size: Pixels) -> bool {
    size.width > 0 && size.height > 0 && u64::from(size.width) * u64::from(size.height) <= BOUNDS.1
}

pub fn decode_image(data: &[u8], mime: &str) -> Option<RgbaImage> {
    let size = image_dimensions(data, mime)?;
    if !pixel_bound(size) {
        return None;
    }
    let mut reader = ImageReader::new(Cursor::new(data))
        .with_guessed_format()
        .ok()?;
    let mut limits = image::Limits::default();
    limits.max_image_width = Some(size.width);
    limits.max_image_height = Some(size.height);
    limits.max_alloc = Some(256 * 1024 * 1024);
    reader.limits(limits);
    Some(reader.decode().ok()?.into_rgba8())
}

pub(crate) fn fit_pixels(im: RgbaImage, target: Pixels, crop: Option<Crop>) -> RgbaImage {
    let im = if let Some(view) = crop {
        let x = view.x.min(im.width() - 1);
        let y = view.y.min(im.height() - 1);
        image::imageops::crop_imm(
            &im,
            x,
            y,
            view.width.clamp(1, im.width() - x),
            view.height.clamp(1, im.height() - y),
        )
        .to_image()
    } else {
        im
    };
    let scale = (f64::from(target.width) / f64::from(im.width()))
        .min(f64::from(target.height) / f64::from(im.height()))
        .min(1.0);
    if scale < 1.0 {
        resize(
            &im,
            (f64::from(im.width()) * scale).round().max(1.0) as u32,
            (f64::from(im.height()) * scale).round().max(1.0) as u32,
            FilterType::Lanczos3,
        )
    } else {
        im
    }
}

pub fn encode_png(im: RgbaImage) -> Option<Vec<u8>> {
    let mut output = Cursor::new(Vec::new());
    DynamicImage::ImageRgba8(im)
        .write_to(&mut output, ImageFormat::Png)
        .ok()?;
    Some(output.into_inner())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Layout {
    Single,
    Side,
    Stacked,
}

pub fn layout(cols: u16, has_before: bool, flipped: bool) -> Layout {
    if !has_before {
        Layout::Single
    } else if cols >= 50 && !flipped {
        Layout::Side
    } else {
        Layout::Stacked
    }
}

pub fn fit_cells(source: Pixels, cols: u16, rows: u16, aspect: f64) -> (u16, u16) {
    let w = f64::from(source.width.max(1));
    let h = f64::from(source.height.max(1));
    let aspect = aspect.max(0.5);
    let cols = u32::from(cols.max(1)).min(source.width.max(1)) as u16;
    let rows = rows.max(1);
    let vertical = f64::from(cols) * h / (w * aspect);
    if vertical <= f64::from(rows) {
        (cols, vertical.round().max(1.0) as u16)
    } else {
        (
            ((f64::from(rows) * w * aspect / h).round() as u16).clamp(1, cols),
            rows,
        )
    }
}

/// Decode on a worker; keep the small RGBA frame in the paint state.
pub fn raster(picture: &Picture, cols: u16, rows: u16, cell: Pixels) -> Option<RgbaImage> {
    let im = decode_image(&data_bytes(picture.data.as_deref()?)?, &picture.mime)?;
    let source = Pixels {
        width: im.width(),
        height: im.height(),
    };
    let (w, h) = fit_cells(
        source,
        cols,
        rows,
        f64::from(cell.height.max(1)) / f64::from(cell.width.max(1)),
    );
    let mut background = RgbaImage::from_pixel(im.width(), im.height(), Rgba([11, 14, 20, 255]));
    overlay(&mut background, &im, 0, 0);
    Some(resize(
        &background,
        u32::from(w),
        2 * u32::from(h),
        FilterType::Triangle,
    ))
}

#[derive(Debug, Clone, Default)]
pub struct PicturePanel {
    pub after: Picture,
    pub before: Option<Picture>,
    pub alt: String,
    pub label: Option<String>,
    pub flipped: bool,
    pub after_frame: Option<Arc<RgbaImage>>,
    pub before_frame: Option<Arc<RgbaImage>>,
}

impl PicturePanel {
    pub fn from_wire(node: &Value) -> Self {
        Self {
            after: Picture::from_wire(node),
            before: node["before"]
                .is_object()
                .then(|| Picture::from_wire(&node["before"])),
            alt: node["alt"].as_str().unwrap_or("").into(),
            label: node["label"].as_str().map(str::to_owned),
            flipped: node["is_flipped"].as_bool().unwrap_or(false),
            ..Self::default()
        }
    }

    pub fn viewer_entries(&self) -> Vec<ViewerEntry<'_>> {
        let title = self
            .label
            .as_deref()
            .or((!self.alt.is_empty()).then_some(self.alt.as_str()))
            .unwrap_or("Picture");
        let entry = |picture: &Picture, label: Option<&str>| {
            picture.data.as_ref().map(|_| {
                (
                    label.map_or_else(|| title.to_owned(), |label| format!("{title} · {label}")),
                    picture.info(),
                )
            })
        };
        let mut out = Vec::new();
        if let Some(before) = &self.before
            && let Some((name, info)) = entry(before, Some("Before"))
        {
            out.push(ViewerEntry {
                picture: before,
                name,
                info,
            });
        }
        if let Some((name, info)) = entry(&self.after, self.before.as_ref().map(|_| "After")) {
            out.push(ViewerEntry {
                picture: &self.after,
                name,
                info,
            });
        }
        out
    }

    pub fn pane_columns(&self, cols: u16) -> u16 {
        if layout(cols, self.before.is_some(), self.flipped) == Layout::Side {
            (cols - 2) / 2
        } else {
            cols.max(8)
        }
    }
}

pub struct ViewerEntry<'a> {
    pub picture: &'a Picture,
    pub name: String,
    pub info: String,
}

pub fn paint_half_blocks(area: Rect, buf: &mut Buffer, raster: &RgbaImage) {
    for dy in 0..area.height.min((raster.height() / 2) as u16) {
        for dx in 0..area.width.min(raster.width() as u16) {
            let col = |part| {
                let [r, g, b, _] = raster.get_pixel(u32::from(dx), 2 * u32::from(dy) + part).0;
                Color::Rgb(r, g, b)
            };
            if let Some(cell) = buf.cell_mut((area.x + dx, area.y + dy)) {
                cell.set_symbol("▀").set_fg(col(0)).set_bg(col(1));
            }
        }
    }
}

fn placeholder(alt: &str, info: &str, cols: u16) -> [String; 4] {
    let cols = usize::from(cols.max(6));
    let line = |s: &str| format!("│ {} │", pad_right(&ellipsize(s, cols - 4), cols - 4));
    [
        format!("┌{}┐", "─".repeat(cols - 2)),
        line(alt),
        line(info),
        format!("└{}┘", "─".repeat(cols - 2)),
    ]
}

/// Paint the component body, including comparison captions and the Open row.
pub fn render(area: Rect, buf: &mut Buffer, state: &PicturePanel, palette: &dyn Palette) {
    let text_w = area.width.saturating_sub(3);
    let shape = layout(text_w, state.before.is_some(), state.flipped);
    let cols = state.pane_columns(text_w);
    let base = ink(palette, "dialog-fg");
    let hint = ink(palette, "dialog-hint");
    let hint_key = ink(palette, "dialog-hint-key");
    fill(buf, area, base);
    let mut paint_pane =
        |col: u16, row: u16, pic: &Picture, frame: Option<&RgbaImage>, caption: Option<&str>| {
            let height = frame.map_or(4, |i| (i.height() / 2) as u16);
            let pad = frame.map_or(0, |i| cols.saturating_sub(i.width() as u16) / 2);
            let x = area.x + 1 + col;
            let w = text_w.saturating_sub(col).min(cols);
            if let Some(caption) = caption
                && row < area.height
            {
                put(
                    buf,
                    x + pad,
                    area.y + row,
                    w.saturating_sub(pad),
                    caption,
                    hint_key,
                );
            }
            let row = row.saturating_add(u16::from(caption.is_some()));
            if row < area.height && w > 0 {
                if let Some(frame) = frame {
                    paint_half_blocks(
                        Rect::new(
                            x + pad,
                            area.y + row,
                            w.saturating_sub(pad),
                            area.height - row,
                        ),
                        buf,
                        frame,
                    );
                } else {
                    for (n, line) in placeholder(&state.alt, &pic.info(), cols)
                        .iter()
                        .take(usize::from(area.height - row))
                        .enumerate()
                    {
                        put(buf, x, area.y + row + n as u16, w, line, hint);
                    }
                }
            }
            row.saturating_add(height)
        };
    let before = state.before.as_ref().map_or(0, |pic| {
        paint_pane(0, 0, pic, state.before_frame.as_deref(), Some("Before"))
    });
    let after = paint_pane(
        if shape == Layout::Side { cols + 2 } else { 0 },
        if shape == Layout::Stacked { before } else { 0 },
        &state.after,
        state.after_frame.as_deref(),
        state.before.as_ref().map(|_| "After"),
    );
    let row = before.max(after);
    if row < area.height {
        let extra = match shape {
            Layout::Single => "",
            Layout::Side => "  ·  side by side",
            Layout::Stacked => "  ·  stacked",
        };
        let text = format!("[ Open ]  {}{extra}", state.after.info());
        fill(buf, Rect::new(area.x, area.y + row, area.width, 1), hint);
        put(
            buf,
            area.x + 1,
            area.y + row,
            text_w,
            &ellipsize(&text, usize::from(text_w)),
            hint,
        );
    }
}
