//! Text shipped by a language worker.

/// Decode the output of the language build script.
#[expect(
    clippy::expect_used,
    reason = "The build script wrote these bytes, and a test unpacks them."
)]
pub fn unpack(data: &[u8]) -> String {
    let bytes = miniz_oxide::inflate::decompress_to_vec(data).expect("embedded deflate stream");
    String::from_utf8(bytes).expect("embedded UTF-8")
}

/// Inflate each asset once, on first use.
#[macro_export]
macro_rules! language_text {
    ($path:literal) => {{
        static TEXT: std::sync::OnceLock<String> = std::sync::OnceLock::new();
        TEXT.get_or_init(|| {
            let text = $crate::unpack(include_bytes!(concat!(env!("OUT_DIR"), "/", $path)));
            #[cfg(test)]
            assert_eq!(
                text,
                include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/", $path))
            );
            text
        })
        .as_str()
    }};
}
