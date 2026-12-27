//! What the decision engines D1 and D3 share: the kinds of a question, its prediction and the errors.
use std::{
    ffi::{CString, c_char, c_int},
    path::Path,
};

#[derive(Debug, Clone, Copy)]
pub enum Error {
    Library,
    /// Only D3 loads its projector library apart from `Library`.
    VisionLibrary,
    Model,
    Invalid,
    TooLong(u64),
    Inference,
}

#[derive(Debug, Clone, Copy)]
pub enum Kind {
    Choice,
    Score,
    Noul,
}

impl Kind {
    pub(crate) const fn code(self) -> c_int {
        match self {
            Self::Choice => 0,
            Self::Score => 1,
            Self::Noul => 2,
        }
    }
}

#[derive(Debug)]
pub struct Prediction {
    pub logits: Vec<f32>,
    pub tokens: u64,
    pub temperature: f32,
}

impl Prediction {
    pub(crate) fn new(tokens: c_int, logits: Vec<f32>, temperature: f32) -> Result<Self, Error> {
        if !temperature.is_finite() || temperature <= 0. || !logits.iter().all(|v| v.is_finite()) {
            return Err(Error::Inference);
        }
        Ok(Self {
            tokens: u64::try_from(tokens).map_err(|_| Error::Inference)?,
            logits,
            temperature,
        })
    }
}

/// `d1_media` and `d3_image` in C. The bytes must live as long as the C call.
#[repr(C)]
pub(crate) struct Media {
    data: *const u8,
    len: usize,
}

pub(crate) fn media(files: &[Vec<u8>]) -> Vec<Media> {
    let file = |bytes: &Vec<u8>| Media {
        data: bytes.as_ptr(),
        len: bytes.len(),
    };
    files.iter().map(file).collect()
}

/// The error for the longest question of a call.
pub(crate) fn too_long(tokens: impl Iterator<Item = c_int>) -> Error {
    let longest = tokens.map(|n| u64::try_from(n).unwrap_or_default()).max();
    Error::TooLong(longest.unwrap_or_default())
}

pub(crate) fn path(p: &Path) -> Result<CString, Error> {
    CString::new(p.to_str().ok_or(Error::Invalid)?).map_err(|_| Error::Invalid)
}

pub(crate) fn strings(items: &[String]) -> Result<Vec<CString>, Error> {
    items
        .iter()
        .map(|s| CString::new(s.as_str()).map_err(|_| Error::Invalid))
        .collect()
}

pub(crate) fn pointers(items: &[CString]) -> Vec<*const c_char> {
    items.iter().map(|s| s.as_ptr()).collect()
}
