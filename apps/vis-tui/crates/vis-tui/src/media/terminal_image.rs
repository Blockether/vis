//! Terminal graphics capabilities, cell metrics and native escape sequences.
use std::fmt::Write;

use base64::{Engine as _, engine::general_purpose::STANDARD};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Protocol {
    Kitty,
    Iterm2,
    /// A positive terminal device-attributes reply advertises Sixel.
    Sixel,
    #[default]
    Text,
}

/// The Env lookup preserves an empty value: a present TMUX also disables images.
pub fn detect(mut env: impl FnMut(&str) -> Option<String>) -> Protocol {
    let term = env("TERM").unwrap_or_default().to_ascii_lowercase();
    let program = env("TERM_PROGRAM").unwrap_or_default().to_ascii_lowercase();
    if env("TMUX").is_some() || term.starts_with("tmux") || term.starts_with("screen") {
        return Protocol::Text;
    }
    if matches!(
        program.as_str(),
        "kitty" | "ghostty" | "wezterm" | "warpterminal"
    ) || term.contains("ghostty")
        || [
            "KITTY_WINDOW_ID",
            "GHOSTTY_RESOURCES_DIR",
            "WEZTERM_PANE",
            "WARP_SESSION_ID",
            "WARP_TERMINAL_SESSION_UUID",
        ]
        .iter()
        .any(|key| env(key).is_some())
    {
        return Protocol::Kitty;
    }
    if program == "iterm.app" || env("ITERM_SESSION_ID").is_some() {
        let version = (program == "iterm.app")
            .then(|| env("TERM_PROGRAM_VERSION"))
            .flatten()
            .or_else(|| {
                env("LC_TERMINAL").filter(|s| s.eq_ignore_ascii_case("iterm2"))?;
                env("LC_TERMINAL_VERSION")
            });
        if version
            .as_deref()
            .and_then(iterm_version)
            .is_some_and(|v| v >= (3, 6))
        {
            return Protocol::Kitty;
        }
        return Protocol::Iterm2;
    }
    Protocol::Text
}

fn iterm_version(s: &str) -> Option<(u32, u32)> {
    let (a, b) = s.split_once('.')?;
    let b = b
        .as_bytes()
        .iter()
        .take(4)
        .take_while(|c| c.is_ascii_digit())
        .count();
    let minor = s.get(a.len() + 1..a.len() + 1 + b)?;
    (a.len() <= 4 && a.bytes().all(|b| b.is_ascii_digit())).then_some(())?;
    Some((a.parse().ok()?, minor.parse().ok()?))
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Pixels {
    pub width: u32,
    pub height: u32,
}
impl Default for Pixels {
    fn default() -> Self {
        Self {
            width: 9,
            height: 18,
        }
    }
}
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Crop {
    pub x: u32,
    pub y: u32,
    pub width: u32,
    pub height: u32,
}

pub fn parse_cell_size_report(s: &str) -> Option<Pixels> {
    let lookup = |code: &str| {
        s.match_indices(code).find_map(|(i, _)| {
            let params = s[i + code.len()..].split_once('t')?.0;
            let (h, w) = params.split_once(';')?;
            if !h.bytes().chain(w.bytes()).all(|b| b.is_ascii_digit()) {
                return None;
            }
            Some((h.parse::<i32>().ok()? as u32, w.parse::<i32>().ok()? as u32))
        })
    };
    if let Some((height, width)) = lookup("\x1b[6;").filter(|&(h, w)| h > 0 && w > 0) {
        return Some(Pixels { width, height });
    }
    let (h, w) = lookup("\x1b[4;").filter(|&(h, w)| h > 0 && w > 0)?;
    let (rows, cols) = lookup("\x1b[8;").filter(|&(h, w)| h > 0 && w > 0)?;
    Some(Pixels {
        width: w / cols,
        height: h / rows,
    })
}

pub fn cell_size(image: Pixels, cols: u16, rows: Option<u16>, cell: Pixels) -> (u16, u16) {
    let cw = f64::from(cell.width.max(1));
    let ch = f64::from(cell.height.max(1));
    let iw = f64::from(image.width.max(1));
    let ih = f64::from(image.height.max(1));
    let cols = cols.max(1);
    let ws = f64::from(cols) * cw / iw;
    let hs = rows.map_or(ws, |r| f64::from(r.max(1)) * ch / ih);
    let scale = ws.min(hs);
    (
        ((iw * scale / cw).ceil() as u16).clamp(1, cols),
        ((ih * scale / ch).ceil() as u16).clamp(1, rows.unwrap_or(u16::MAX).max(1)),
    )
}

pub fn cover_view(image: Pixels, cols: u16, rows: u16, cell: Pixels) -> Crop {
    let aspect = (f64::from(cols.max(1)) * f64::from(cell.width.max(1)))
        / (f64::from(rows.max(1)) * f64::from(cell.height.max(1)));
    let width = ((f64::from(image.height) * aspect).round() as u32)
        .min(image.width)
        .max(1);
    let height = ((f64::from(image.width) / aspect).round() as u32)
        .min(image.height)
        .max(1);
    Crop {
        x: image.width.saturating_sub(width) / 2,
        y: image.height.saturating_sub(height) / 2,
        width,
        height,
    }
}

pub fn box_pixels(cols: u16, rows: u16, cell: Pixels) -> u32 {
    u32::from(if cols == 0 { 80 } else { cols })
        .saturating_mul(cell.width)
        .max(u32::from(rows).saturating_mul(cell.height))
        .max(64)
}

#[derive(Default, Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Placement {
    pub cols: u16,
    pub rows: u16,
    pub crop_top: u16,
    pub crop_bottom: u16,
    pub image_width: u32,
    pub image_height: u32,
}
impl Placement {
    fn append(self, header: &mut String, is_place: bool) {
        let visible = self
            .rows
            .saturating_sub(self.crop_top)
            .saturating_sub(self.crop_bottom)
            .max(1);
        if self.cols > 0 {
            write!(header, ",c={}", self.cols).unwrap();
        }
        write!(header, ",r={visible}").unwrap();
        if self.rows == 0 || self.image_height == 0 || (self.crop_top == 0 && self.crop_bottom == 0)
        {
            return;
        }
        let scale = f64::from(self.image_height) / f64::from(self.rows);
        let y = (f64::from(self.crop_top) * scale).round() as i64;
        let h = ((f64::from(visible) * scale).round() as i64)
            .max(1)
            .min(i64::from(self.image_height) - y);
        write!(header, ",x=0,y={y}").unwrap();
        if is_place || self.image_width > 0 {
            write!(header, ",w={}", self.image_width).unwrap();
        }
        write!(header, ",h={h}").unwrap();
    }
}

const APC: &str = "\x1b_G";
const ST: &str = "\x1b\\";
// 3072 bytes always encode to exactly 4096 characters without padding.
const RAW_CHUNK: usize = 3072;
fn kitty_payload(header: &str, data: &[u8]) -> String {
    let n = data.len().div_ceil(RAW_CHUNK);
    let mut out = String::with_capacity(data.len().div_ceil(3) * 4 + n * 16 + header.len() + 16);
    out.push_str(APC);
    out.push_str(header);
    if n <= 1 {
        out.push(';');
        STANDARD.encode_string(data, &mut out);
        out.push_str(ST);
        return out;
    }
    for (i, chunk) in data.chunks(RAW_CHUNK).enumerate() {
        if i == 0 {
            out.push(',');
        } else {
            out.push_str(APC);
        }
        out.push_str(if i + 1 == n { "m=0;" } else { "m=1;" });
        STANDARD.encode_string(chunk, &mut out);
        out.push_str(ST);
    }
    out
}

pub fn encode_kitty(data: &[u8], placement: Placement) -> String {
    let mut header = "a=T,f=100,q=2,C=1".to_owned();
    placement.append(&mut header, false);
    kitty_payload(&header, data)
}

pub fn encode_iterm2(data: &[u8], cols: u16) -> String {
    let mut out =
        format!("\x1b]1337;File=inline=1;width={cols};height=auto;preserveAspectRatio=1:");
    STANDARD.encode_string(data, &mut out);
    out.push('\x07');
    out
}

pub fn kitty_transmit(data: &[u8], id: u32) -> String {
    kitty_payload(&format!("a=t,i={id},f=100,q=2"), data)
}

pub fn kitty_place(id: u32, placement_id: u32, placement: Placement) -> String {
    let mut out = format!("{APC}a=p,i={id},p={placement_id},C=1,q=2");
    placement.append(&mut out, true);
    out.push_str(ST);
    out
}

pub fn kitty_delete_placement(id: u32, placement_id: u32) -> String {
    format!("{APC}a=d,d=i,i={id},p={placement_id},q=2{ST}")
}

pub fn kitty_free_image(id: u32) -> String {
    format!("{APC}a=d,d=I,i={id},q=2{ST}")
}

pub fn cursor_to(col: u16, row: u16) -> String {
    format!("\x1b[{};{}H", u32::from(row) + 1, u32::from(col) + 1)
}

/// The visible rows of a region after clipping it to the transcript band.
pub fn visible_slice(row: i32, rows: u16, top: u16, bottom: u16) -> Option<(u16, u16, u16)> {
    let start = row.max(i32::from(top));
    let end = (row.saturating_add(i32::from(rows))).min(i32::from(bottom));
    (end > start).then(|| (start as u16, (start - row) as u16, (end - start) as u16))
}

/// iTerm2 and Sixel need cropped pixels, not Kitty's placement rectangle.
pub fn slice_source(crop: Crop, full_rows: u16, crop_top: u16, visible: u16) -> Option<Crop> {
    if crop.height == 0 || full_rows == 0 || visible == 0 {
        return None;
    }
    let scale = f64::from(crop.height) / f64::from(full_rows);
    let dy = (f64::from(crop_top) * scale).round() as u32;
    let dy = dy.min(crop.height - 1);
    let dh = ((f64::from(visible) * scale).round() as u32).clamp(1, crop.height - dy);
    Some(Crop {
        y: crop.y.saturating_add(dy),
        height: dh,
        ..crop
    })
}

#[derive(Debug, Clone)]
pub struct Prepare {
    pub path: std::path::PathBuf,
    pub mime: String,
    pub cols: u16,
    pub rows: u16,
    pub cell: Pixels,
    pub protocol: Protocol,
    pub crop: Option<Crop>,
}

#[derive(Debug, Clone)]
pub struct PreparedImage {
    pub size: Pixels,
    pub bytes: Vec<u8>,
    pub sixel: Option<String>,
}

/// Read and decode before paint. For an original PNG, Kitty needs no decode.
pub async fn prepare(request: Prepare) -> Option<PreparedImage> {
    let slot = super::DECODE_SLOTS.acquire().await.ok()?;
    tokio::task::spawn_blocking(move || {
        let _slot = slot;
        prepare_blocking(request)
    })
    .await
    .ok()
    .flatten()
}

fn prepare_blocking(request: Prepare) -> Option<PreparedImage> {
    use super::{attachments, picture, video};
    use std::{fs::File, io::Read};
    if request.protocol == Protocol::Text {
        return None;
    }
    let file = File::open(request.path).ok()?;
    let mut bytes = Vec::new();
    const MAX_SOURCE_BYTES: u64 = 128 * 1024 * 1024;
    if file.metadata().ok()?.len() > MAX_SOURCE_BYTES {
        return None;
    }
    file.take(MAX_SOURCE_BYTES + 1)
        .read_to_end(&mut bytes)
        .ok()?;
    if bytes.len() as u64 > MAX_SOURCE_BYTES {
        return None;
    }
    let clip = attachments::detect_video(&bytes).is_some();
    if request.crop.is_none()
        && !clip
        && (request.protocol == Protocol::Iterm2
            || (request.protocol == Protocol::Kitty
                && request.mime == "image/png"
                && bytes.starts_with(attachments::PNG)))
    {
        let size = picture::image_dimensions(&bytes, &request.mime).unwrap_or(Pixels {
            width: 0,
            height: 0,
        });
        return Some(PreparedImage {
            size,
            bytes,
            sixel: None,
        });
    }
    let target = Pixels {
        width: u32::from(request.cols)
            .saturating_mul(request.cell.width)
            .clamp(1, 4096),
        height: u32::from(request.rows)
            .saturating_mul(request.cell.height)
            .clamp(1, 4096),
    };
    let (frame, crop) = if clip {
        let frame = video::poster(&bytes, target.width.max(target.height).max(64))?;
        let crop = request.crop.and_then(|crop| {
            let src = video::probe(&bytes)?.size;
            let sx = f64::from(frame.width()) / f64::from(src.width.max(1));
            let sy = f64::from(frame.height()) / f64::from(src.height.max(1));
            let scaled = |n: u32, scale: f64| (f64::from(n) * scale).round() as u32;
            Some(Crop {
                x: scaled(crop.x, sx),
                y: scaled(crop.y, sy),
                width: scaled(crop.width, sx),
                height: scaled(crop.height, sy),
            })
        });
        (frame, crop)
    } else {
        (picture::decode_image(&bytes, &request.mime)?, request.crop)
    };
    let frame = if clip && crop.is_none() {
        frame
    } else {
        picture::fit_pixels(frame, target, crop)
    };
    let size = Pixels {
        width: frame.width(),
        height: frame.height(),
    };
    if request.protocol == Protocol::Sixel {
        return Some(PreparedImage {
            size,
            bytes: Vec::new(),
            sixel: Some(encode_sixel(&frame)),
        });
    }
    Some(PreparedImage {
        size,
        bytes: picture::encode_png(frame)?,
        sixel: None,
    })
}

/// Use Sixel only on an explicit positive device report, not when guessing from TERM.
pub fn sixel_report(report: &str) -> bool {
    report.match_indices("\x1b[?").any(|(i, _)| {
        report[i + 3..].split_once('c').is_some_and(|(params, _)| {
            params.bytes().all(|b| b.is_ascii_digit() || b == b';')
                && params.split(';').skip(1).any(|p| p == "4")
        })
    })
}

/// Emit six pixel rows per band with a fixed RGB332 palette; transparent pixels stay clear.
pub fn encode_sixel(im: &image::RgbaImage) -> String {
    let w = im.width() as usize;
    let h = im.height();
    let mut out = format!("\x1bP0;1q\"1;1;{w};{h}");
    let mut planes: std::collections::BTreeMap<u8, Vec<u8>> = Default::default();
    let mut declared = [false; 256];
    for y in (0..h).step_by(6) {
        planes.clear();
        for dy in 0..(h - y).min(6) {
            for x in 0..w {
                let [r, g, b, a] = im[(x as u32, y + dy)].0;
                if a < 128 {
                    continue;
                }
                let color = (r & 0xe0) | ((g >> 3) & 0x1c) | (b >> 6);
                planes.entry(color).or_insert_with(|| vec![0; w])[x] |= 1 << dy;
            }
        }
        for (i, (color, bits)) in planes.iter().enumerate() {
            if i > 0 {
                out.push('$');
            }
            write!(out, "#{color}").unwrap();
            if !declared[usize::from(*color)] {
                let rgb = |n: u8, d: u16| (u16::from(n) * 100 + d / 2) / d;
                write!(
                    out,
                    ";2;{};{};{}",
                    rgb(color >> 5, 7),
                    rgb((color >> 2) & 7, 7),
                    rgb(color & 3, 3)
                )
                .unwrap();
                declared[usize::from(*color)] = true;
            }
            let end = bits.iter().rposition(|b| *b != 0).map_or(0, |i| i + 1);
            let mut start = 0;
            while start < end {
                let b = bits[start];
                let n = 1 + bits[start + 1..end].iter().take_while(|&&v| v == b).count();
                let ch = char::from(63 + b);
                if n >= 4 {
                    write!(out, "!{n}{ch}").unwrap();
                } else {
                    out.extend(std::iter::repeat_n(ch, n));
                }
                start += n;
            }
        }
        if y + 6 < h {
            out.push('-');
        }
    }
    out.push_str(ST);
    out
}

pub struct Region<'a> {
    /// A distinct region identity that includes its source generation and crop.
    pub key: &'a str,
    pub col: u16,
    pub row: u16,
    pub placement: Placement,
    pub image: &'a PreparedImage,
}

#[derive(Default)]
pub struct TerminalImages {
    ids: std::collections::HashMap<String, u32>,
    order: std::collections::VecDeque<String>,
    placed: std::collections::BTreeSet<u32>,
    next_id: u32,
}
impl TerminalImages {
    /// Run after the cell refresh. The caller owns the terminal writer and cursor.
    pub fn frame(&mut self, protocol: Protocol, regions: &[Region<'_>]) -> String {
        if protocol != Protocol::Kitty {
            let mut out = String::new();
            for r in regions {
                let seq = match protocol {
                    Protocol::Iterm2 => Some(encode_iterm2(&r.image.bytes, r.placement.cols)),
                    Protocol::Sixel => r.image.sixel.clone(),
                    _ => None,
                };
                if let Some(seq) = seq {
                    out += &cursor_to(r.col, r.row);
                    out += &seq;
                }
            }
            return out;
        }
        let mut out = String::new();
        let mut placed = std::collections::BTreeSet::new();
        for r in regions {
            let id = if let Some(&id) = self.ids.get(r.key) {
                id
            } else {
                self.next_id = self.next_id.wrapping_add(1).max(1);
                let id = self.next_id;
                self.ids.insert(r.key.to_owned(), id);
                self.order.push_back(r.key.to_owned());
                out += &kitty_transmit(&r.image.bytes, id);
                id
            };
            out += &cursor_to(r.col, r.row);
            out += &kitty_place(
                id,
                id,
                Placement {
                    image_width: r.image.size.width,
                    image_height: r.image.size.height,
                    ..r.placement
                },
            );
            placed.insert(id);
        }
        for id in self.placed.difference(&placed) {
            out += &kitty_delete_placement(*id, *id);
        }
        while self.order.len() > 32 {
            let Some(i) = self
                .order
                .iter()
                .position(|key| !placed.contains(&self.ids[key]))
            else {
                break;
            };
            let key = self.order.remove(i).expect("index from order");
            out += &kitty_free_image(self.ids.remove(&key).expect("uploaded key"));
        }
        self.placed = placed;
        out
    }

    pub fn clear(&mut self) -> String {
        let out: String = self
            .order
            .drain(..)
            .filter_map(|key| self.ids.remove(&key))
            .map(kitty_free_image)
            .collect();
        self.placed.clear();
        out
    }
}
