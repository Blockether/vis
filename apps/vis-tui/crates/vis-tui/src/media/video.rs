//! Decode bounded GIF and H.264 MP4 frames outside the paint loop.
use std::{io::Cursor, time::Duration};

use image::{
    AnimationDecoder, Delay, Frame, ImageDecoder, Rgba, RgbaImage,
    codecs::gif::{GifDecoder, GifEncoder, Repeat},
};
use re_mp4::{Mp4, Track, TrackKind};
use rust_h264::{
    decoder::{Decoder, Frame as H264Frame},
    nal::{NalUnit, NalUnitType, parse_avcc, parse_avcc_config},
    sps::parse_sps,
};

use super::{
    attachments::detect_video,
    picture::{fit_pixels, image_dimensions, pixel_bound},
    terminal_image::Pixels,
};

const MAX_FRAME_BYTES: usize = 96 * 1024 * 1024;

#[derive(Debug, Clone)]
pub struct VideoMeta {
    pub size: Pixels,
    pub codec: Option<String>,
    pub frames: usize,
    pub duration: f64,
    pub fps: f64,
    pub has_audio: bool,
}
impl VideoMeta {
    pub fn decodable(&self) -> bool {
        self.codec
            .as_deref()
            .and_then(|s| s.split('.').next())
            .is_some_and(|s| matches!(s, "avc1" | "avc3"))
    }
}

#[derive(Debug, Clone)]
pub struct VideoFrame {
    pub index: usize,
    pub at: Duration,
    pub delay: Duration,
    pub rgba: RgbaImage,
}

#[derive(Debug)]
pub enum DecodeError {
    NotVideo,
    UnsupportedCodec,
    InvalidClip,
    FrameLimit,
}

fn parse(data: &[u8]) -> Result<Mp4, DecodeError> {
    detect_video(data).ok_or(DecodeError::NotVideo)?;
    Mp4::read_bytes(data).map_err(|_| DecodeError::InvalidClip)
}
fn track(mp4: &Mp4) -> Option<&Track> {
    mp4.tracks()
        .values()
        .filter(|t| t.kind == Some(TrackKind::Video))
        .min_by_key(|t| t.track_id)
}
fn metadata(mp4: &Mp4, track: &Track) -> VideoMeta {
    let duration = if track.timescale == 0 {
        0.0
    } else {
        track.duration as f64 / track.timescale as f64
    };
    let frames = track.samples.len();
    VideoMeta {
        size: Pixels {
            width: track.width.into(),
            height: track.height.into(),
        },
        codec: track.codec_string(mp4),
        frames,
        duration,
        fps: if duration > 0.0 {
            frames as f64 / duration
        } else {
            0.0
        },
        has_audio: mp4
            .tracks()
            .values()
            .any(|t| t.kind == Some(TrackKind::Audio)),
    }
}

pub fn probe(data: &[u8]) -> Option<VideoMeta> {
    let mp4 = parse(data).ok()?;
    Some(metadata(&mp4, track(&mp4)?))
}

fn to_rgba(frame: &H264Frame) -> Result<RgbaImage, DecodeError> {
    let size = Pixels {
        width: frame.width,
        height: frame.height,
    };
    let w = size.width as usize;
    if !pixel_bound(size) || frame.y.len() < w * size.height as usize {
        return Err(DecodeError::InvalidClip);
    }
    let cw = w.div_ceil(2);
    Ok(RgbaImage::from_fn(size.width, size.height, |x, y| {
        let x = x as usize;
        let y = y as usize;
        let luma = i32::from(frame.y[y * w + x]) - 16;
        let ci = y / 2 * cw + x / 2;
        let cb = i32::from(*frame.u.get(ci).unwrap_or(&128)) - 128;
        let cr = i32::from(*frame.v.get(ci).unwrap_or(&128)) - 128;
        let f = |n: i32| ((298 * luma + n + 128) >> 8).clamp(0, 255) as u8;
        Rgba([f(409 * cr), f(-100 * cb - 208 * cr), f(516 * cb), 255])
    }))
}

#[derive(Debug, Clone, Copy)]
pub struct DecodeOptions {
    pub max_frames: usize,
    pub stride: usize,
    pub max_dimension: u32,
}
impl Default for DecodeOptions {
    fn default() -> Self {
        Self {
            max_frames: 240,
            stride: 1,
            max_dimension: 480,
        }
    }
}

/// Deliver frames in presentation order. The sink returns false to stop early.
pub fn decode_video(
    data: &[u8],
    options: DecodeOptions,
    mut sink: impl FnMut(VideoFrame) -> bool,
) -> Result<VideoMeta, DecodeError> {
    let mp4 = parse(data)?;
    let track = track(&mp4).ok_or(DecodeError::NotVideo)?;
    let meta = metadata(&mp4, track);
    if !meta.decodable() {
        return Err(DecodeError::UnsupportedCodec);
    }
    if !pixel_bound(meta.size) {
        return Err(DecodeError::FrameLimit);
    }
    let cfg = track
        .raw_codec_config(&mp4)
        .ok_or(DecodeError::InvalidClip)?;
    let cfg = parse_avcc_config(&cfg).map_err(|_| DecodeError::InvalidClip)?;
    let mut dec = Decoder::new();
    for nal in cfg.sps_nals.iter().chain(cfg.pps_nals.iter()) {
        guard_sps(nal)?;
        dec.decode_nal(nal).map_err(|_| DecodeError::InvalidClip)?;
    }
    let samples = &track.samples;
    let mut display: Vec<_> = (0..samples.len()).collect();
    display.sort_by_key(|&i| samples[i].composition_timestamp);
    let mut rank = vec![0; samples.len()];
    for (r, &i) in display.iter().enumerate() {
        rank[i] = r;
    }
    let timestamp = |i: usize| {
        display
            .get(i)
            .and_then(|&j| samples.get(j))
            .map_or(0.0, |sample| {
                if sample.timescale == 0 {
                    0.0
                } else {
                    sample.composition_timestamp as f64 / sample.timescale as f64
                }
            })
    };
    let stride = options.stride.max(1);
    let mut count = 0;
    let mut emit = |i: usize, f: H264Frame| -> Result<bool, DecodeError> {
        if !i.is_multiple_of(stride) {
            return Ok(true);
        }
        let rgba = to_rgba(&f)?;
        let rgba = if options.max_dimension > 0 {
            fit_pixels(
                rgba,
                Pixels {
                    width: options.max_dimension,
                    height: options.max_dimension,
                },
                None,
            )
        } else {
            rgba
        };
        let at = timestamp(i);
        let dt = if i.saturating_add(stride) < samples.len() {
            timestamp(i + stride) - at
        } else if meta.fps > 0.0 {
            stride as f64 / meta.fps
        } else {
            0.0
        };
        count += 1;
        Ok(sink(VideoFrame {
            index: i,
            at: Duration::from_secs_f64(at.max(0.0)),
            delay: Duration::from_secs_f64(dt.max(0.0)),
            rgba,
        }) && count < options.max_frames.max(1))
    };
    let mut pending = Vec::new();
    let mut decoded = 0;
    let mut next = 0;
    for sample in samples {
        let bytes = data
            .get(sample.byte_range())
            .ok_or(DecodeError::InvalidClip)?;
        for nal in parse_avcc(bytes, cfg.length_size) {
            guard_sps(&nal)?;
            if let Some(frame) = dec.decode_nal(&nal).map_err(|_| DecodeError::InvalidClip)? {
                pending.push((rank.get(decoded).copied().unwrap_or(decoded), frame));
                decoded += 1;
                while let Some(p) = pending.iter().position(|(order, _)| *order == next) {
                    let (i, f) = pending.swap_remove(p);
                    next += 1;
                    if !emit(i, f)? {
                        return Ok(meta);
                    }
                }
                let bytes: usize = pending
                    .iter()
                    .map(|(_, f)| f.y.len() + f.u.len() + f.v.len())
                    .sum();
                if bytes > MAX_FRAME_BYTES {
                    return Err(DecodeError::FrameLimit);
                }
            }
        }
    }
    if let Some(frame) = dec.flush() {
        pending.push((rank.get(decoded).copied().unwrap_or(decoded), frame));
    }
    pending.sort_by_key(|(i, _)| *i);
    for (i, f) in pending {
        if !emit(i, f)? {
            break;
        }
    }
    if count == 0 {
        return Err(DecodeError::InvalidClip);
    }
    Ok(meta)
}

fn guard_sps(nal: &NalUnit<'_>) -> Result<(), DecodeError> {
    if nal.nal_unit_type != NalUnitType::Sps {
        return Ok(());
    }
    let sps = parse_sps(&nal.rbsp).map_err(|_| DecodeError::InvalidClip)?;
    let width = sps
        .pic_width_in_mbs_minus1
        .saturating_add(1)
        .saturating_mul(16);
    let height = sps
        .pic_height_in_map_units_minus1
        .saturating_add(1)
        .saturating_mul(if sps.frame_mbs_only_flag { 16 } else { 32 });
    if !pixel_bound(Pixels { width, height }) || sps.max_num_ref_frames > 16 {
        return Err(DecodeError::FrameLimit);
    }
    Ok(())
}

pub fn poster(data: &[u8], max_dimension: u32) -> Option<RgbaImage> {
    let mut out = None;
    decode_video(
        data,
        DecodeOptions {
            max_frames: 1,
            stride: 1,
            max_dimension,
        },
        |f| {
            out = Some(f.rgba);
            false
        },
    )
    .ok()?;
    out
}

pub struct Gif {
    pub size: Pixels,
    pub loop_count: Option<u16>,
    pub frames: Vec<VideoFrame>,
}

pub fn decode_gif(data: &[u8], max_frames: usize) -> Option<Gif> {
    let size = image_dimensions(data, "image/gif")?;
    if !pixel_bound(size) || !matches!(data.get(..6), Some(b"GIF87a" | b"GIF89a")) {
        return None;
    }
    let mut decoded = GifDecoder::new(Cursor::new(data)).ok()?;
    let mut limits = image::Limits::default();
    limits.max_alloc = Some(MAX_FRAME_BYTES as u64);
    decoded.set_limits(limits).ok()?;
    let count = decoded.loop_count();
    let mut frames = Vec::new();
    let mut at = Duration::ZERO;
    let max = max_frames.min(MAX_FRAME_BYTES / (size.width as usize * size.height as usize * 4));
    for (index, frame) in decoded.into_frames().take(max).enumerate() {
        let frame = frame.ok()?;
        let (num, den) = frame.delay().numer_denom_ms();
        let delay = Duration::from_secs_f64(f64::from(num) / f64::from(den) / 1000.0);
        frames.push(VideoFrame {
            index,
            at,
            delay,
            rgba: frame.into_buffer(),
        });
        at += delay;
    }
    let loop_count = match count {
        image::metadata::LoopCount::Infinite => None,
        image::metadata::LoopCount::Finite(n) => Some(n.get().min(u32::from(u16::MAX)) as u16),
    };
    Some(Gif {
        size,
        loop_count,
        frames,
    })
}

pub fn video_to_gif(data: &[u8], options: DecodeOptions) -> Result<Vec<u8>, DecodeError> {
    let mut output = Vec::new();
    let mut write_error = false;
    {
        let mut writer = GifEncoder::new(&mut output);
        writer
            .set_repeat(Repeat::Infinite)
            .map_err(|_| DecodeError::InvalidClip)?;
        decode_video(data, options, |f| {
            let delay = f.delay.as_millis().clamp(10, u128::from(u32::MAX)) as u32;
            write_error = writer
                .encode_frame(Frame::from_parts(
                    f.rgba,
                    0,
                    0,
                    Delay::from_numer_denom_ms(delay, 1),
                ))
                .is_err();
            !write_error
        })?;
    }
    if write_error {
        return Err(DecodeError::InvalidClip);
    }
    Ok(output)
}

pub const PLAYBACK_IMAGE_ID: u32 = 9901;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlaybackFrame {
    pub index: usize,
    pub delay: Duration,
    pub escape: String,
}

/// Encode only the next frame when the playback task asks for it.
/// The terminal owner saves the cursor before the first frame.
pub fn playback_sequences(
    frames: impl IntoIterator<Item = VideoFrame>,
    size: Pixels,
    fps: f64,
    cols: u16,
    rows: Option<u16>,
    cell: Pixels,
    protocol: super::terminal_image::Protocol,
) -> impl Iterator<Item = PlaybackFrame> {
    use super::terminal_image as term;
    let (cols, rows) = term::cell_size(size, cols, rows, cell);
    let fps = if fps > 0.0 && fps.is_finite() {
        fps
    } else {
        12.0
    };
    let delay = Duration::from_millis((1000.0 / fps).round().max(1.0) as u64);
    frames.into_iter().filter_map(move |f| {
        let mut escape = "\x1b8".to_owned();
        match protocol {
            term::Protocol::Text => return None,
            term::Protocol::Sixel => escape += &term::encode_sixel(&f.rgba),
            protocol => {
                let size = Pixels {
                    width: f.rgba.width(),
                    height: f.rgba.height(),
                };
                let bytes = super::picture::encode_png(f.rgba)?;
                if protocol == term::Protocol::Kitty {
                    escape += &term::kitty_transmit(&bytes, PLAYBACK_IMAGE_ID);
                    escape += &term::kitty_place(
                        PLAYBACK_IMAGE_ID,
                        PLAYBACK_IMAGE_ID,
                        term::Placement {
                            cols,
                            rows,
                            image_width: size.width,
                            image_height: size.height,
                            ..Default::default()
                        },
                    );
                } else {
                    escape += &term::encode_iterm2(&bytes, cols);
                }
            }
        }
        Some(PlaybackFrame {
            index: f.index,
            delay,
            escape,
        })
    })
}
