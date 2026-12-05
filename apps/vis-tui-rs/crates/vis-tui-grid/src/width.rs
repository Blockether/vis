// Replace this adapter with `vis_tui_width::graphemes` when that crate is in the workspace.
use unicode_segmentation::UnicodeSegmentation;
use unicode_width::UnicodeWidthStr;

pub(crate) fn graphemes(text: &str) -> impl Iterator<Item = (&str, usize)> {
    text.graphemes(true).map(|g| (g, g.width().clamp(1, 2)))
}
