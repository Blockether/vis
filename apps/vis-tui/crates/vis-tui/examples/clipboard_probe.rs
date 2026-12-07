//! Copy the same fixture text twice through the production clipboard backend.

use std::io;
use vis_tui::composer::clipboard::Clipboard;

#[tokio::main(flavor = "current_thread")]
async fn main() -> io::Result<()> {
    let mut clipboard = Clipboard::default();
    let text = std::env::args().nth(1).expect("give test text");
    let mut output = io::stdout();
    clipboard.copy(&mut output, &text).await?;
    clipboard.copy(&mut output, &text).await
}
