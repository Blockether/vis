use super::super::bulk::{read_chunk, write_chunk};
use std::io;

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
    for malformed in [&frame[1..9], b"\0\0\0\0\0\0\0\x04\0\x01\0\x01"] {
        assert_eq!(
            read_chunk(&mut &*malformed).unwrap_err().kind(),
            io::ErrorKind::InvalidData
        );
    }
}
