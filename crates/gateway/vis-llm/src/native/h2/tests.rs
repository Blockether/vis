use super::*;
use vis_llm_providers::ports::Header;

async fn expect(io: &mut dyn Stream, kind: u8, flags: u8, stream: u32) -> Vec<u8> {
    let mut data = Vec::new();
    let received = read(io, &mut data).await.unwrap();
    assert_eq!(
        (received.kind, received.flags, received.stream),
        (kind, flags, stream)
    );
    data
}

async fn preface(io: &mut dyn Stream) {
    let mut bytes = [0; 24];
    io.read_exact(&mut bytes).await.unwrap();
    assert_eq!(&bytes, b"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n");
    let data = expect(io, SETTINGS, 0, 0).await;
    assert_eq!(
        data,
        [0, 1, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 6, 0, 0, 64, 0]
    );
}

#[tokio::test]
async fn respects_window_changes_and_reads_fragmented_padded_reply() {
    let (mut client, mut server) = tokio::io::duplex(8192);
    let peer = async {
        preface(&mut server).await;
        write(
            &mut server,
            SETTINGS,
            0,
            0,
            &[0, 2, 0, 0, 0, 0, 0, 4, 0, 0, 0, 3],
        )
        .await
        .unwrap();
        expect(&mut server, SETTINGS, ACK, 0).await;
        let block = expect(&mut server, HEADERS, END_HEADERS, STREAM).await;
        assert_eq!(&block[..2], &[0x83, 0x87]);
        assert_eq!(expect(&mut server, DATA, 0, STREAM).await, b"abc");
        // Reduce the stream's credit below zero. A WINDOW_UPDATE of three
        // only returns it to zero. The peer must not send while it waits.
        write(&mut server, SETTINGS, 0, 0, &[0, 4, 0, 0, 0, 0])
            .await
            .unwrap();
        expect(&mut server, SETTINGS, ACK, 0).await;
        write(&mut server, WINDOW, 0, STREAM as u8, &[0, 0, 0, 3])
            .await
            .unwrap();
        write(&mut server, PING, 0, 0, b"12345678").await.unwrap();
        assert_eq!(expect(&mut server, PING, ACK, 0).await, b"12345678");
        write(&mut server, WINDOW, 0, STREAM as u8, &[0, 0, 0, 2])
            .await
            .unwrap();
        assert_eq!(expect(&mut server, DATA, END_STREAM, STREAM).await, b"de");
        write(&mut server, GOAWAY, 0, 0, &[0, 0, 0, 1, 0, 0, 0, 0])
            .await
            .unwrap();
        let mut interim = vec![];
        hpack::put_field(&mut interim, ":status", "103");
        write(&mut server, HEADERS, END_HEADERS, STREAM as u8, &interim)
            .await
            .unwrap();
        write(
            &mut server,
            HEADERS,
            PADDED | HEAD_PRIORITY,
            STREAM as u8,
            &[1, 0, 0, 0, 0, 7, 0x88, 0],
        )
        .await
        .unwrap();
        let mut rest = vec![];
        hpack::put_field(&mut rest, "content-length", "2");
        write(&mut server, CONTINUATION, END_HEADERS, STREAM as u8, &rest)
            .await
            .unwrap();
        write(&mut server, DATA, PADDED, STREAM as u8, b"\x02ok\x00\x00")
            .await
            .unwrap();
        write(
            &mut server,
            HEADERS,
            END_HEADERS | END_STREAM,
            STREAM as u8,
            &[],
        )
        .await
        .unwrap();
    };
    let body = b"abcde".to_vec();
    let request = HttpRequest {
        method: Method::Post,
        url: String::new(),
        headers: [(Header::Authorization, "redacted".into())].into(),
        body: body.clone(),
    };
    let head = request_head(&request, &Uri::from_static("https://example.test/a?b=c")).unwrap();
    let (reply, ()) = tokio::time::timeout(std::time::Duration::from_secs(2), async {
        tokio::join!(post(&mut client, head, body), peer)
    })
    .await
    .unwrap();
    assert_eq!(reply, Ok((200, b"ok".to_vec())));
}

#[tokio::test]
async fn rejects_reset_goaway_and_interleaved_header_block() {
    for (frame, stream) in [(3, STREAM), (GOAWAY, 0), (PING, 0)] {
        let (mut client, mut server) = tokio::io::duplex(8192);
        let peer = async {
            preface(&mut server).await;
            write(&mut server, SETTINGS, 0, 0, &[]).await.unwrap();
            expect(&mut server, SETTINGS, ACK, 0).await;
            expect(&mut server, HEADERS, END_HEADERS | END_STREAM, STREAM).await;
            if frame == PING {
                write(&mut server, HEADERS, 0, STREAM as u8, &[0x88])
                    .await
                    .unwrap();
            }
            let data = [0; 8];
            write(
                &mut server,
                frame,
                0,
                stream as u8,
                &data[..if frame == 3 { 4 } else { 8 }],
            )
            .await
            .unwrap();
        };
        let (reply, ()) = tokio::time::timeout(std::time::Duration::from_secs(2), async {
            tokio::join!(post(&mut client, vec![0x83], vec![]), peer)
        })
        .await
        .unwrap();
        assert_eq!(reply, Err(PortError::Transport));
    }
}
