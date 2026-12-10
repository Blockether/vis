use serde_json::{Value, json};
use vis_extension::frame::{CHUNK_BYTES, Frame, Reader, Writer};

#[tokio::test]
async fn interleaves_control_and_bulk() {
    let frames = [
        Frame::Control(json!({"id":1,"value":null})),
        Frame::Chunk {
            stream: 0x0102_0304_0506_0708,
            bytes: vec![0, 10, 255],
        },
        Frame::Control(json!({"id":2,"op":"stop"})),
        Frame::Chunk {
            stream: 0x0102_0304_0506_0708,
            bytes: vec![],
        },
    ];
    let mut bytes = Vec::new();
    let mut output = Writer::new(&mut bytes);
    for frame in &frames {
        output.write(frame).await.expect("valid frame");
    }
    assert!(
        bytes
            .windows(16)
            .any(|window| window == [0, 1, 2, 3, 4, 5, 6, 7, 8, 0, 0, 0, 3, 0, 10, 255])
    );
    let mut reader = Reader::new(bytes.as_slice());
    for frame in frames {
        assert_eq!(reader.read().await.expect("valid frame"), Some(frame));
    }
    assert!(reader.read().await.expect("clean EOF").is_none());
}

#[tokio::test]
async fn rejects_incomplete_and_oversize_frames() {
    let size = u32::try_from(CHUNK_BYTES + 1).expect("chunk size as u32");
    let mut too_big = vec![0; 9];
    too_big.extend(size.to_be_bytes());
    for bytes in [b"{\"id\":1}".as_slice(), b"\x00", &too_big] {
        assert!(Reader::new(bytes).read().await.is_err());
    }
}

#[test]
fn frame_limits_match_contract() {
    let protocol: Value = serde_json::from_str(include_str!(
        "../../../../contract/schema/runtime-protocol.json"
    ))
    .expect("extension contract");
    let transport: Value = serde_json::from_str(include_str!(
        "../../../../contract/schema/runtime-session.json"
    ))
    .expect("pipe contract");
    assert_eq!(
        protocol["$defs"]["worker_frame_bytes"]["maximum"],
        vis_extension::frame::CONTROL_BYTES
    );
    assert_eq!(
        transport["x-vis-pipe-transport"]["bulk_chunk_bytes"],
        CHUNK_BYTES
    );
}

#[test]
fn a_stream_requires_its_marker_after_the_exact_byte_count() {
    use vis_extension::frame::{ChunkStream, chunks};
    let data = vec![19; CHUNK_BYTES + 2];
    let mut stream = ChunkStream::new(8, data.len() as u64);
    let mut copied = Vec::new();
    for frame in chunks(8, &data) {
        assert!(
            stream
                .accept(&Frame::Control(json!({"id":9})))
                .expect("interleaved control")
                .is_none()
        );
        copied.extend_from_slice(
            stream
                .accept(&frame)
                .expect("valid chunk")
                .expect("payload"),
        );
    }
    assert_eq!(copied, data);
    assert!(
        stream
            .accept(&Frame::Chunk {
                stream: 8,
                bytes: vec![]
            })
            .is_err()
    );
    stream.finish().expect("explicit end");
    assert!(ChunkStream::new(8, 0).finish().is_err());
}
