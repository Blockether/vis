//! The media type of a file by its extension. `contract/schema/media.json` owns the table.

use crate::media_gen::BY_EXTENSION;

/// The media type that `contract/schema/media.json` gives the extension of `filename`.
///
/// The extension is the text after the last dot, in any case. A name without a
/// dot, or with an unknown extension, gives `None`.
#[must_use]
pub fn by_filename(filename: &str) -> Option<&'static str> {
    let (stem, extension) = filename.rsplit_once('.')?;
    if stem.is_empty() && !filename.starts_with('.') {
        return None;
    }
    let extension = extension.to_ascii_lowercase();
    BY_EXTENSION
        .binary_search_by(|(known, _)| (*known).cmp(extension.as_str()))
        .ok()
        .and_then(|at| BY_EXTENSION.get(at))
        .map(|(_, media)| *media)
}

#[cfg(test)]
mod tests {
    use super::by_filename;

    #[test]
    fn types_a_file_by_its_extension() {
        for (name, media) in [
            ("council_api_przewodnik.py", Some("text/x-python")),
            ("main.RS", Some("text/x-rust")),
            ("notes.md", Some("text/markdown")),
            ("rows.NDJSON", Some("application/x-ndjson")),
            ("archive.tar.gz", Some("application/gzip")),
            ("Makefile", None),
            ("blob.unknownext", None),
            ("trailing.", None),
        ] {
            assert_eq!(by_filename(name), media, "{name}");
        }
    }
}
