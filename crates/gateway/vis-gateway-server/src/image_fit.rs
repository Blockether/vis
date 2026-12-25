//! Shrink pictures to a size every vision provider accepts.
//!
//! Anthropic refuses a whole request when one side is over 8000 px, and every
//! provider scales a picture down to about 2000 px before the model sees it.
//! So a larger picture costs bytes and can fail the turn, but shows nothing more.
use image::codecs::png::{CompressionType, FilterType, PngEncoder};
use image::{DynamicImage, ImageFormat, ImageReader, imageops};
use std::io::Cursor;

/// The longest side sent to a model.
pub(crate) const MAX_SIDE: u32 = 2000;

pub(crate) struct Scaled {
    pub bytes: Vec<u8>,
    pub media_type: &'static str,
    /// Width and height before scaling.
    pub from: (u32, u32),
}

impl Scaled {
    pub(crate) fn note(&self) -> String {
        let (w, h) = self.from;
        format!("scaled down from {w}x{h} px; crop the file to read small text")
    }
}

/// `Ok(None)`: send the bytes as they are. `Err`: too large and cannot decode.
pub(crate) fn fit(bytes: &[u8]) -> Result<Option<Scaled>, ()> {
    let reader = || ImageReader::new(Cursor::new(bytes)).with_guessed_format();
    let Ok(Ok((w, h))) = reader().map(ImageReader::into_dimensions) else {
        // Unknown header: leave it to the provider, as before.
        return Ok(None);
    };
    if w.max(h) <= MAX_SIDE {
        return Ok(None);
    }
    let image = reader().map_err(drop)?.decode().map_err(drop)?;
    let small = image.resize(MAX_SIDE, MAX_SIDE, imageops::FilterType::Triangle);
    let mut out = Cursor::new(Vec::new());
    // Photos stay JPEG; screenshots and the rest become lossless PNG.
    let media_type = if image::guess_format(bytes).ok() == Some(ImageFormat::Jpeg) {
        let small = DynamicImage::ImageRgb8(small.to_rgb8());
        small.write_to(&mut out, ImageFormat::Jpeg).map_err(drop)?;
        "image/jpeg"
    } else {
        // Each step sends the picture again. This is 30 % smaller than the fast setting.
        let encoder =
            PngEncoder::new_with_quality(&mut out, CompressionType::Default, FilterType::Adaptive);
        small.write_with_encoder(encoder).map_err(drop)?;
        "image/png"
    };
    Ok(Some(Scaled {
        bytes: out.into_inner(),
        media_type,
        from: (w, h),
    }))
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;

    /// A plain PNG of the given size.
    pub(crate) fn png(width: u32, height: u32) -> Vec<u8> {
        let mut out = Cursor::new(Vec::new());
        DynamicImage::new_rgb8(width, height)
            .write_to(&mut out, ImageFormat::Png)
            .unwrap();
        out.into_inner()
    }

    fn side(bytes: &[u8]) -> (u32, u32) {
        let image = image::load_from_memory(bytes).unwrap();
        (image.width(), image.height())
    }

    #[test]
    fn a_tall_screenshot_keeps_its_ratio_under_the_limit() {
        let scaled = fit(&png(780, 14_000)).unwrap().unwrap();
        assert_eq!(scaled.media_type, "image/png");
        assert_eq!(scaled.from, (780, 14_000));
        assert_eq!(side(&scaled.bytes), (111, 2000));
    }

    #[test]
    fn small_unknown_and_jpeg_pictures() {
        assert!(fit(&png(2000, 30)).unwrap().is_none());
        assert!(fit(b"not a picture").unwrap().is_none());
        let mut jpeg = Cursor::new(Vec::new());
        DynamicImage::new_rgb8(4000, 100)
            .write_to(&mut jpeg, ImageFormat::Jpeg)
            .unwrap();
        let scaled = fit(jpeg.get_ref()).unwrap().unwrap();
        assert_eq!(scaled.media_type, "image/jpeg");
        assert_eq!(side(&scaled.bytes), (2000, 50));
    }
}
