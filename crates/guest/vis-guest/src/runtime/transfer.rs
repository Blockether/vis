//! Sealed checkpoint, source, and evaluation control frames.

use crate::FrameId;
use serde::{Deserialize, Serialize};

pub const FRAME_BYTES: usize = 20 * 1024 * 1024;
pub const SOURCE_BYTES: u32 = 4 * 1024 * 1024;
pub const STATE_BYTES: u32 = 256 * 1024 * 1024;
pub const CHUNK_BYTES: u32 = 768 * 1024;
pub const PARK_BUDGET_MS: u32 = 1_810_000;

pub type ParkBudget = Bounded<1, PARK_BUDGET_MS>;
pub type ChunkOffset = Bounded<0, { STATE_BYTES - 1 }>;
pub type ChunkSize = Bounded<1, CHUNK_BYTES>;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(try_from = "u32")]
pub struct Bounded<const MIN: u32, const MAX: u32>(u32);

impl<const MIN: u32, const MAX: u32> Bounded<MIN, MAX> {
    pub const fn get(self) -> u32 {
        self.0
    }
}

impl<const MIN: u32, const MAX: u32> TryFrom<u32> for Bounded<MIN, MAX> {
    type Error = &'static str;

    fn try_from(value: u32) -> Result<Self, Self::Error> {
        (MIN..=MAX)
            .contains(&value)
            .then_some(Self(value))
            .ok_or("Value is outside the runtime protocol bounds.")
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(try_from = "String")]
pub struct Sha256(String);

impl Sha256 {
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for Sha256 {
    type Error = &'static str;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        (value.len() == 64
            && value
                .bytes()
                .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b)))
        .then_some(Self(value))
        .ok_or("State seal must have a lowercase SHA-256 digest.")
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Seal<const MAX: u32> {
    pub size: Bounded<1, MAX>,
    pub digest: Sha256,
}

pub type StateSeal = Seal<STATE_BYTES>;
pub type SourceTransfer = Seal<SOURCE_BYTES>;

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StateFormat {
    pub runtime_id: String,
    pub format_id: String,
    pub format_version: std::num::NonZeroU64,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(try_from = "String")]
pub struct ChunkData(String);

impl ChunkData {
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for ChunkData {
    type Error = &'static str;

    fn try_from(data: String) -> Result<Self, Self::Error> {
        let plain = data.trim_end_matches('=');
        let valid = data.len() >= 4
            && data.len() <= CHUNK_BYTES as usize / 3 * 4
            && data.len().is_multiple_of(4)
            && data.len() - plain.len() <= 2
            && plain
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'+' | b'/'));
        valid
            .then_some(Self(data))
            .ok_or("Invalid base64 state chunk.")
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(tag = "action", rename_all = "snake_case", deny_unknown_fields)]
pub enum StateChunk {
    Read {
        offset: ChunkOffset,
        size: ChunkSize,
    },
    Write {
        offset: ChunkOffset,
        data: ChunkData,
    },
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StateChunkResult {
    pub offset: ChunkOffset,
    pub data: ChunkData,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ParkAck {
    pub park: FrameId,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum SourceInput {
    Inline { source: String },
    Transfer { source_ref: SourceTransfer },
}
