//! Write the production image escape stream to a PTY for byte comparison.

use std::io::{self, Write};
use vis_tui::media::terminal_image::{
    Pixels, Placement, Prepare, Region, TerminalImages, detect, prepare,
};

#[tokio::main(flavor = "current_thread")]
async fn main() -> io::Result<()> {
    let path = std::env::args_os().nth(1).expect("give a PNG path").into();
    let protocol = detect(|name| std::env::var(name).ok());
    let Some(image) = prepare(Prepare {
        path,
        mime: "image/png".into(),
        cols: 8,
        rows: 4,
        cell: Pixels {
            width: 8,
            height: 16,
        },
        protocol,
        crop: None,
    })
    .await
    else {
        return Ok(());
    };
    let region = |row, crop_top| Region {
        key: "picture",
        row,
        col: 3,
        placement: Placement {
            cols: 8,
            rows: 4,
            crop_top,
            ..Placement::default()
        },
        image: &image,
    };
    let mut images = TerminalImages::default();
    let mut out = io::stdout().lock();
    for regions in [&[region(4, 0)][..], &[region(2, 1)][..], &[][..]] {
        out.write_all(images.frame(protocol, regions).as_bytes())?;
    }
    out.flush()
}
