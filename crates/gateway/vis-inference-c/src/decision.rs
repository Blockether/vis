//! What the decision engines D1 and D3 share: the kinds of a question and its prediction.
//! Each engine has its own errors and its own C structs.
use std::{
    ffi::{CString, c_char, c_int},
    path::Path,
};

/// How a question is answered.
#[derive(Debug, Clone, Copy)]
pub enum Kind {
    Choice,
    Score,
    Noul,
}

impl Kind {
    /// `kind` of a question in d1.h and d3.h.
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
    /// `None` when the engine gave a number that cannot be a prediction.
    pub(crate) fn new(tokens: c_int, logits: Vec<f32>, temperature: f32) -> Option<Self> {
        if !temperature.is_finite() || temperature <= 0. || !logits.iter().all(|v| v.is_finite()) {
            return None;
        }
        Some(Self {
            tokens: u64::try_from(tokens).ok()?,
            logits,
            temperature,
        })
    }
}

/// The tokens of the longest question of a call.
pub(crate) fn longest(tokens: impl Iterator<Item = c_int>) -> u64 {
    let tokens = tokens.map(|n| u64::try_from(n).unwrap_or_default());
    tokens.max().unwrap_or_default()
}

pub(crate) fn path(p: &Path) -> Option<CString> {
    CString::new(p.to_str()?).ok()
}

pub(crate) fn strings(items: &[String]) -> Option<Vec<CString>> {
    items
        .iter()
        .map(|s| CString::new(s.as_str()).ok())
        .collect()
}

pub(crate) fn pointers(items: &[CString]) -> Vec<*const c_char> {
    items.iter().map(|s| s.as_ptr()).collect()
}
