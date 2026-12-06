//! Live image rows. Decode and size pictures with the shared media code.
use super::layout::{Body, Control, DEFAULT_FG, HINT, KEY, Row, plain};
use crate::media::{
    picture::{self, Layout, MAX_PICTURE_ROWS, Picture, PicturePanel},
    terminal_image::Pixels,
};
use ratatui::style::{Color, Modifier};
use serde_json::Value;
use vis_tui_width::{ellipsize, pad_right};

#[derive(Clone, Debug)]
pub enum Part {
    Text {
        col: usize,
        text: String,
        role: &'static str,
    },
    Pixels {
        col: usize,
        colors: Vec<(Color, Color)>,
    },
}

fn pane(picture: &Picture, alt: &str, col: usize, cols: u16, label: Option<&str>) -> Vec<Part> {
    let cols = cols.max(6);
    let raster = picture::raster(
        picture,
        cols,
        MAX_PICTURE_ROWS,
        Pixels {
            width: 1,
            height: 2,
        },
    );
    let pad = raster
        .as_ref()
        .map_or(0, |r| (usize::from(cols) - r.width() as usize) / 2);
    let mut parts = Vec::new();
    if let Some(label) = label {
        parts.push(Part::Text {
            col: col + pad,
            text: label.into(),
            role: KEY,
        });
    }
    if let Some(raster) = raster {
        let color = |x, y| {
            let [r, g, b, _] = raster.get_pixel(x, y).0;
            Color::Rgb(r, g, b)
        };
        parts.extend((0..raster.height() / 2).map(|row| {
            Part::Pixels {
                col: col + pad,
                colors: (0..raster.width())
                    .map(|x| (color(x, row * 2), color(x, row * 2 + 1)))
                    .collect(),
            }
        }));
    } else {
        let width = usize::from(cols);
        let line = |s: &str| format!("│ {} │", pad_right(&ellipsize(s, width - 4), width - 4));
        parts.extend(
            [
                format!("┌{}┐", "─".repeat(width - 2)),
                line(alt),
                line(&picture.info()),
                format!("└{}┘", "─".repeat(width - 2)),
            ]
            .into_iter()
            .map(|text| Part::Text {
                col,
                text,
                role: HINT,
            }),
        );
    }
    parts
}

pub fn rows(node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let panel = PicturePanel::from_wire(node);
    let cols = cols.max(8) as u16;
    let w = panel.pane_columns(cols);
    let shape = picture::layout(cols, panel.before.is_some(), panel.flipped);
    let before = panel
        .before
        .as_ref()
        .map(|p| pane(p, &panel.alt, 0, w, Some("Before")));
    let after = pane(
        &panel.after,
        &panel.alt,
        if shape == Layout::Side {
            usize::from(w) + 2
        } else {
            0
        },
        w,
        before.as_ref().map(|_| "After"),
    );
    let body: Vec<Vec<Part>> = match (shape, before) {
        (Layout::Side, Some(a)) => {
            let len = a.len().max(after.len());
            let mut a = a.into_iter();
            let mut b = after.into_iter();
            (0..len)
                .map(|_| a.next().into_iter().chain(b.next()).collect())
                .collect()
        }
        (_, a) => a
            .into_iter()
            .flatten()
            .chain(after)
            .map(|p| vec![p])
            .collect(),
    };
    let mut rows = body
        .into_iter()
        .map(|parts| Row {
            body: Body::Picture(parts),
            ..plain(id, "", DEFAULT_FG, Modifier::empty())
        })
        .collect::<Vec<_>>();
    let extra = match shape {
        Layout::Single => "",
        Layout::Side => "  ·  side by side",
        Layout::Stacked => "  ·  stacked",
    };
    rows.push(Row {
        control: Some(Control::OpenMedia {
            node: id.into(),
            before: false,
            play: false,
        }),
        ..plain(
            id,
            format!("[ Open ]  {}{extra}", panel.after.info()),
            HINT,
            Modifier::empty(),
        )
    });
    rows
}
