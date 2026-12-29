use super::super::bulk::{Chunk, write_chunk};
use std::io::{self, Read};

/// A whole chunk, whose marker is already read.
pub(in super::super) fn read_chunk(input: &mut impl Read) -> io::Result<(u64, Vec<u8>)> {
    let chunk = Chunk::read(input)?;
    let mut bytes = Vec::new();
    chunk.read_into(input, &mut bytes)?;
    Ok((chunk.id, bytes))
}

#[test]
fn pipe_frames_match_contract_and_reject_bad_headers() {
    let mut frame = Vec::new();
    write_chunk(&mut frame, 4, b"a\n\0b").unwrap();
    assert_eq!(frame, b"\0\0\0\0\0\0\0\0\x04\0\0\0\x04a\n\0b");
    assert_eq!(
        read_chunk(&mut &frame[1..]).unwrap(),
        (4, b"a\n\0b".to_vec())
    );
    write_chunk(&mut frame, 4, b"").unwrap();
    assert_eq!(read_chunk(&mut &frame[18..]).unwrap(), (4, Vec::new()));
    for malformed in [
        &frame[1..9],
        &frame[1..15],
        b"\0\0\0\0\0\0\0\x04\0\x01\0\x01",
    ] {
        assert_eq!(
            read_chunk(&mut &*malformed).unwrap_err().kind(),
            io::ErrorKind::InvalidData
        );
    }
}

/// A pipe can take a part of the head or of the bytes only.
#[test]
fn a_chunk_is_whole_when_the_pipe_takes_it_in_parts() {
    struct Slow(Vec<u8>);
    impl io::Write for Slow {
        fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
            let taken = bytes.len().min(5);
            self.0.extend(&bytes[..taken]);
            Ok(taken)
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }
    let mut slow = Slow(Vec::new());
    write_chunk(&mut slow, 7, b"0123456789abc").unwrap();
    write_chunk(&mut slow, 7, b"").unwrap();
    let (first, last) = slow.0.split_at(26);
    assert_eq!(
        read_chunk(&mut &first[1..]).unwrap(),
        (7, b"0123456789abc".to_vec())
    );
    assert_eq!(read_chunk(&mut &last[1..]).unwrap(), (7, Vec::new()));
}
