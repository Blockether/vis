//! Binary frames for the live voice media contract.

/// The sample limit for one frame, in 24 kHz mono PCM.
pub const FRAME_SAMPLES: usize = 480;

/// Read the generation or epoch, message ID, sample offset and PCM samples.
pub fn decode(bytes: &[u8]) -> Option<(u32, u32, u32, Vec<i16>)> {
    let (&[g0, g1, g2, g3, m0, m1, m2, m3, o0, o1, o2, o3], audio) =
        bytes.split_first_chunk::<12>()?;
    if audio.len() < 2 || audio.len() > 2 * FRAME_SAMPLES || !audio.len().is_multiple_of(2) {
        return None;
    }
    Some((
        u32::from_le_bytes([g0, g1, g2, g3]),
        u32::from_le_bytes([m0, m1, m2, m3]),
        u32::from_le_bytes([o0, o1, o2, o3]),
        audio
            .as_chunks::<2>()
            .0
            .iter()
            .copied()
            .map(i16::from_le_bytes)
            .collect(),
    ))
}

/// Write the three unsigned header words followed by signed PCM samples.
pub fn encode(epoch: u32, id: u32, sent: u32, pcm: &[i16]) -> Vec<u8> {
    let mut bytes = Vec::with_capacity(12 + pcm.len() * 2);
    for value in [epoch, id, sent] {
        bytes.extend(value.to_le_bytes());
    }
    bytes.extend(pcm.iter().flat_map(|sample| sample.to_le_bytes()));
    bytes
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn input_is_little_endian_and_bounded() {
        let mut data = [1u32.to_le_bytes(), 2u32.to_le_bytes(), 480u32.to_le_bytes()].concat();
        assert!(decode(&data).is_none());
        data.extend((-42i16).to_le_bytes());
        assert_eq!(decode(&data), Some((1, 2, 480, vec![-42])));
        assert_eq!(encode(1, 2, 480, &[-42]), data);
        assert!(decode(&vec![0; 12 + 2 * FRAME_SAMPLES + 2]).is_none());
    }
}
