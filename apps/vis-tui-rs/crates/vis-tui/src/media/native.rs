//! Keep native image preparation off the event loop and paint after terminal cells.

use std::{
    collections::{HashMap, VecDeque},
    io::{self, Write},
    path::PathBuf,
    sync::Arc,
};

use tokio::task::JoinSet;

use super::gallery::Gallery;
use super::terminal_image::{
    self as wire, Crop, Pixels, Placement, Prepare, PreparedImage, Protocol, Region, TerminalImages,
};
#[derive(Debug, PartialEq, Eq, Hash)]
pub struct ImageSource {
    pub path: String,
    pub mime: String,
    pub size: Pixels,
    pub offset: usize,
    pub cols: u16,
    pub rows: u16,
}

/// One visible slice of a native picture, in terminal coordinates.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct InlineImage {
    pub source: Arc<ImageSource>,
    pub col: u16,
    pub row: u16,
    pub top: u16,
    pub rows: u16,
    pub bubble: String,
}

struct Visible {
    key: String,
    crop: Option<Crop>,
    image: InlineImage,
    placement: Placement,
}

/// The shell owns one layer for the physical terminal, not one per open tab.
pub struct NativeGraphics {
    protocol: Protocol,
    roots: Vec<PathBuf>,
    jobs: JoinSet<(String, Option<PreparedImage>)>,
    cache: HashMap<String, Option<PreparedImage>>,
    order: VecDeque<String>,
    terminal: TerminalImages,
    signature: Vec<(String, u16, u16, Placement)>,
    gallery: bool,
}

impl NativeGraphics {
    pub fn new(protocol: Protocol) -> Self {
        let roots = [
            std::env::current_dir().ok(),
            Some(vis_tui_wire::target::vis_home().join("cache/tui-attachments")),
        ]
        .into_iter()
        .flatten()
        .collect();
        Self {
            protocol,
            roots,
            jobs: JoinSet::new(),
            cache: HashMap::new(),
            order: VecDeque::new(),
            terminal: TerminalImages::default(),
            signature: Vec::new(),
            gallery: false,
        }
    }

    pub fn enabled(&self) -> bool {
        self.protocol != Protocol::Text
    }

    pub fn preparing(&self) -> bool {
        !self.jobs.is_empty()
    }

    /// Wait for one result. Tokio can cancel this wait without consuming the result.
    pub async fn ready(&mut self) {
        if let Some(Ok((key, image))) = self.jobs.join_next().await {
            self.order.push_back(key.clone());
            self.cache.insert(key, image);
            while self.order.len() > 32 {
                if let Some(key) = self.order.pop_front() {
                    self.cache.remove(&key);
                }
            }
        }
    }

    fn visible(&self, image: InlineImage, scope: &str, cell: Pixels) -> Option<Visible> {
        let source = &image.source;
        let mut crop = wire::cover_view(source.size, source.cols, source.rows, cell);
        let mut placement = Placement {
            cols: source.cols,
            rows: source.rows,
            crop_top: image.top,
            crop_bottom: source.rows.saturating_sub(image.top + image.rows),
            ..Placement::default()
        };
        if self.protocol != Protocol::Kitty && image.rows != source.rows {
            crop = wire::slice_source(crop, source.rows, image.top, image.rows)?;
            placement = Placement {
                cols: source.cols,
                rows: image.rows,
                ..Placement::default()
            };
        }
        let key = format!(
            "{scope:?}/{:?}/{}/{:?}/{:?}/{:?}/{crop:?}/{}x{}",
            image.bubble,
            source.offset,
            source.path,
            source.mime,
            cell,
            placement.cols,
            placement.rows
        );
        Some(Visible {
            key,
            crop: Some(crop),
            image,
            placement,
        })
    }

    /// Queue the next missing image and emit only a changed placement set.
    pub fn paint(
        &mut self,
        out: &mut impl Write,
        scope: &str,
        images: Vec<InlineImage>,
        cell: Pixels,
    ) -> io::Result<()> {
        if !self.enabled() {
            return Ok(());
        }
        if self.gallery {
            self.hide_for_modal(out)?;
        }
        // Bound both the worker queue and the amount of prepared data kept for one frame.
        let visible: Vec<_> = images
            .into_iter()
            .take(32)
            .filter_map(|image| self.visible(image, scope, cell))
            .collect();
        self.paint_visible(out, &visible, cell)
    }

    pub fn paint_gallery(
        &mut self,
        out: &mut impl Write,
        gallery: &Gallery,
        cell: Pixels,
    ) -> io::Result<()> {
        if !self.gallery {
            self.hide_for_modal(out)?;
            self.gallery = true;
        }
        let visible = gallery.frame(cell).and_then(|(picture, frame)| {
            let path = picture["path"].as_str()?;
            let mime = picture["mime"].as_str()?;
            let (cols, rows) = (frame.area.width, frame.area.height);
            let crop = (gallery.viewer.zoom > 1.0).then_some(frame.crop);
            Some(Visible {
                key: format!("gallery/{path:?}/{mime}/{crop:?}/{cell:?}/{cols}x{rows}"),
                crop,
                image: InlineImage {
                    source: Arc::new(ImageSource {
                        path: path.into(),
                        mime: mime.into(),
                        size: Pixels {
                            width: frame.crop.width,
                            height: frame.crop.height,
                        },
                        offset: 0,
                        cols,
                        rows,
                    }),
                    col: frame.area.x,
                    row: frame.area.y,
                    top: 0,
                    rows,
                    bubble: String::new(),
                },
                placement: Placement {
                    cols,
                    rows,
                    ..Placement::default()
                },
            })
        });
        self.paint_visible(out, visible.as_slice(), cell)
    }

    fn paint_visible(
        &mut self,
        out: &mut impl Write,
        visible: &[Visible],
        cell: Pixels,
    ) -> io::Result<()> {
        if self.jobs.is_empty()
            && let Some(v) = visible
                .iter()
                .find(|region| !self.cache.contains_key(&region.key))
        {
            let roots = self.roots.clone();
            let key = v.key.clone();
            let mut request = Prepare {
                path: PathBuf::from(&v.image.source.path),
                mime: v.image.source.mime.clone(),
                cols: v.placement.cols,
                rows: v.placement.rows,
                cell,
                protocol: self.protocol,
                crop: v.crop,
            };
            self.jobs.spawn(async move {
                // A fence can come from an agent response or a remote gateway. Never read arbitrary paths.
                let requested = request.path.clone();
                let path = tokio::task::spawn_blocking(move || local_image_path(requested, &roots))
                    .await
                    .ok()
                    .flatten();
                let prepared = if let Some(path) = path {
                    request.path = path;
                    wire::prepare(request).await
                } else {
                    None
                };
                (key, prepared)
            });
        }
        // Keep the old image until the next gallery crop is ready to place.
        if self.gallery
            && visible
                .iter()
                .any(|region| !self.cache.contains_key(&region.key))
        {
            return Ok(());
        }
        let regions: Vec<_> = visible
            .iter()
            .filter_map(|v| {
                let image = self.cache.get(&v.key)?.as_ref()?;
                Some(Region {
                    key: &v.key,
                    col: v.image.col,
                    row: v.image.row,
                    placement: v.placement,
                    image,
                })
            })
            .collect();
        let signature: Vec<_> = regions
            .iter()
            .map(|r| (r.key.to_owned(), r.col, r.row, r.placement))
            .collect();
        if signature != self.signature {
            self.signature = signature;
            let seq = self.terminal.frame(self.protocol, &regions);
            if !seq.is_empty() {
                write!(out, "\x1b7{seq}\x1b8")?;
                out.flush()?;
            }
        }
        Ok(())
    }

    /// Reset the graphics layer on a modal boundary, as the alternate screen is still active.
    pub fn hide_for_modal(&mut self, out: &mut impl Write) -> io::Result<()> {
        if self.protocol == Protocol::Kitty && !self.signature.is_empty() {
            out.write_all(b"\x1b_Ga=d,d=A,q=2\x1b\\")?;
            out.flush()?;
        }
        self.gallery = false;
        self.signature.clear();
        self.terminal = TerminalImages::default();
        Ok(())
    }
}

fn local_image_path(path: PathBuf, roots: &[PathBuf]) -> Option<PathBuf> {
    let path = path.canonicalize().ok()?;
    if !roots
        .iter()
        .filter_map(|r| r.canonicalize().ok())
        .any(|root| root.parent().is_some() && path.starts_with(root))
    {
        return None;
    }
    path.is_file().then_some(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fenced_image_cannot_read_outside_the_workspace() {
        let parent = tempfile::tempdir().unwrap();
        let root = parent.path().join("project");
        std::fs::create_dir(&root).unwrap();
        let inside = root.join("in.png");
        let outside = parent.path().join("out.png");
        std::fs::write(&inside, []).unwrap();
        std::fs::write(&outside, []).unwrap();
        let roots = [root.clone()];
        assert_eq!(
            local_image_path(inside.clone(), &roots),
            inside.canonicalize().ok()
        );
        assert!(local_image_path(outside.clone(), &roots).is_none());
        assert!(local_image_path(root.clone(), &roots).is_none());
        #[cfg(unix)]
        {
            let link = root.join("link.png");
            std::os::unix::fs::symlink(outside, &link).unwrap();
            assert!(local_image_path(link, &roots).is_none());
        }
    }
}
