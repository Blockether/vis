//! Load the native release's pinned tokenizer files.

use std::{
    fs::File,
    io::{self, Read},
    path::{Path, PathBuf},
    rc::Rc,
    sync::{Arc, OnceLock},
};
use vis_engine::tokenizer::{CATEGORY_LIMIT, O200k, VOCABULARY_LIMIT};
use vis_model::TokenizerLoader;
use vis_providers::ports::TokenizerPort;

pub(super) const ASSET: &str = "tokenizer/o200k_base.tiktoken";
const CATEGORY_FILE: &str = "categories.txt";

pub(super) type Cache = Arc<OnceLock<Option<Arc<O200k>>>>;

pub(super) fn cached(cache: &Cache, asset: &Path) -> Option<Arc<O200k>> {
    cache
        .get_or_init(|| match load(asset) {
            Ok(tokenizer) => Some(Arc::new(tokenizer)),
            Err(error) => {
                eprintln!("Cannot load the prompt tokenizer: {error}");
                None
            }
        })
        .clone()
}

pub(super) fn loader(cache: Cache, asset: PathBuf) -> TokenizerLoader {
    Rc::new(move || {
        let cache = cache.clone();
        let asset = asset.clone();
        Box::pin(async move {
            crate::host::spawn_blocking(move || cached(&cache, &asset))
                .await
                .ok()
                .flatten()
                .map(|tokenizer| tokenizer as Arc<dyn TokenizerPort + Send + Sync>)
        })
    })
}

pub(super) fn load(path: &Path) -> io::Result<O200k> {
    let read = |path: &Path, limit| -> io::Result<Vec<u8>> {
        let mut bytes = Vec::new();
        File::open(path)?
            .take(limit as u64 + 1)
            .read_to_end(&mut bytes)?;
        Ok(bytes)
    };
    O200k::from_bytes(
        &read(path, VOCABULARY_LIMIT)?,
        &read(&path.with_file_name(CATEGORY_FILE), CATEGORY_LIMIT)?,
    )
    .ok_or_else(|| io::Error::other("Invalid o200k_base vocabulary."))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Run with the staged official vocabulary and tiktoken's reference counts.
    #[test]
    #[ignore = "requires the reference vocabulary and cases"]
    fn counts_match_the_reference() {
        let asset = std::env::var_os("VIS_TEST_O200K").expect("VIS_TEST_O200K");
        let cases = std::env::var_os("VIS_TEST_O200K_CASES").expect("VIS_TEST_O200K_CASES");
        let tokenizer = load(Path::new(&asset)).unwrap();
        let cases: Vec<(String, u64)> =
            serde_json::from_reader(File::open(cases).unwrap()).unwrap();
        for (text, expected) in cases {
            assert_eq!(
                tokenizer.count("o200k_base", &text),
                Some(expected),
                "{text:?}"
            );
        }
    }
}
