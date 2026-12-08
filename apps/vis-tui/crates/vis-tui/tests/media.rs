#[path = "../src/media.rs"]
pub mod media;

#[path = "support/render.rs"]
mod render_check;

use vis_tui::dialogs;

use base64::{Engine as _, engine::general_purpose::STANDARD};
use media::{
    artifact_inspector as inspector, attachments, external_opener as opener, picture,
    terminal_image as graphics, video,
};
use ratatui::{Terminal, backend::TestBackend, layout::Rect};
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::Arc,
};
use vis_tui_theme::Theme;

fn fixture_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../fixtures/media")
}
fn json_file(path: &Path) -> Value {
    serde_json::from_slice(&fs::read(path).unwrap()).unwrap()
}
fn number(v: &Value) -> u16 {
    u16::try_from(v.as_u64().unwrap()).unwrap()
}

#[test]
fn media_surfaces_show_labels_and_actions() {
    let dir = fixture_dir();
    let cases: &[(&str, u16, u16, &[&str])] = &[
        ("inspector-empty-38", 28, 1, &["Artifact index"]),
        ("inspector-empty-96", 86, 3, &["Artifact index"]),
        ("inspector-loading-38", 28, 1, &["Ready to send"]),
        ("inspector-loading-96", 86, 23, &["Ready to send"]),
        ("inspector-scroll-38", 28, 1, &["─"]),
        (
            "inspector-scroll-96",
            86,
            23,
            &["Ready to send", "diagram.png"],
        ),
        ("media-compare-34", 37, 4, &["Before", "After", "Play"]),
        ("media-compare-62", 65, 3, &["Before", "After", "Play"]),
        ("media-url-34", 37, 2, &["Open", "Web link"]),
        ("media-url-62", 65, 2, &["Open", "Web link"]),
        ("picture-compare-34", 37, 5, &["Before", "After", "Open"]),
        ("picture-compare-62", 65, 3, &["Before", "After", "Open"]),
        ("picture-placeholder-34", 37, 11, &["Before", "GIF"]),
        ("picture-placeholder-62", 65, 6, &["Before", "GIF"]),
        ("picture-single-34", 37, 2, &["Open", "PNG"]),
        ("picture-single-62", 65, 2, &["Open", "PNG"]),
        ("viewer-missing-38", 28, 1, &["Screenshot"]),
        ("viewer-missing-96", 86, 23, &["Screenshot", "No preview"]),
        ("viewer-zoom-38", 28, 1, &["Before"]),
        ("viewer-zoom-96", 86, 23, &["Before", "150%"]),
    ];
    for &(name, cols, rows, expected) in cases {
        let model = json_file(&dir.join("inputs").join(format!("{name}.json")));
        let area = Rect::new(0, 0, cols, rows);
        for theme in Theme::all() {
            let mut term = Terminal::new(TestBackend::new(area.width, area.height)).unwrap();
            term.draw(|frame| match model["kind"].as_str().unwrap() {
                "inspector" => {
                    let m = &model["input"];
                    let rows = inspector::inspector_rows(
                        m["staged"].as_array().unwrap(),
                        m["sent"].as_array().unwrap(),
                        m["produced"].as_array().unwrap(),
                    );
                    let mut state = inspector::InspectorState {
                        rows,
                        selected: number(&m["selected"]).into(),
                        error: m["error"].as_str().map(str::to_owned),
                        ..Default::default()
                    };
                    if m["loading"] == true {
                        state.thumbnails.insert(0, inspector::Thumbnail::Loading);
                    }
                    state.reconcile(area.height);
                    inspector::render(area, frame.buffer_mut(), &state, theme);
                }
                "picture" => {
                    let mut node = picture::PicturePanel::from_wire(&model["node"]);
                    let cols = node.pane_columns(number(&model["cols"]));
                    let raster = |p| {
                        picture::raster(
                            p,
                            cols,
                            picture::MAX_PICTURE_ROWS,
                            graphics::Pixels::default(),
                        )
                        .map(Arc::new)
                    };
                    node.before_frame = node.before.as_ref().and_then(raster);
                    node.after_frame = raster(&node.after);
                    picture::render(area, frame.buffer_mut(), &node, theme);
                }
                "media" => {
                    let rows = media::media_rows(&model["node"], number(&model["cols"]));
                    media::render_rows(area, frame.buffer_mut(), &rows, theme);
                }
                "viewer" => {
                    let m = &model["input"];
                    let viewer = inspector::Viewer {
                        index: number(&m["selected"]).into(),
                        zoom: m["zoom"].as_f64().unwrap(),
                        ..Default::default()
                    };
                    inspector::render_viewer(
                        area,
                        frame.buffer_mut(),
                        m["images"].as_array().unwrap(),
                        &viewer,
                        theme,
                    );
                }
                _ => panic!("unknown media input"),
            })
            .unwrap();
            render_check::assert_text(term.backend().buffer(), name, expected);
        }
    }
}

#[test]
fn terminal_image_escapes_use_the_expected_protocol() {
    let reference = json_file(&fixture_dir().join("escapes.json"));
    let placement = graphics::Placement {
        cols: 10,
        rows: 6,
        crop_top: 2,
        crop_bottom: 1,
        image_width: 100,
        image_height: 120,
    };
    let mut matched = 0;
    for payload in reference["payloads"].as_array().unwrap() {
        let input = STANDARD.decode(payload["data"].as_str().unwrap()).unwrap();
        for (key, actual) in [
            ("kitty", graphics::encode_kitty(&input, placement)),
            ("iterm2", graphics::encode_iterm2(&input, 10)),
            ("transmit", graphics::kitty_transmit(&input, 5)),
        ] {
            assert_eq!(
                actual.as_bytes(),
                payload[key].as_str().unwrap().as_bytes(),
                "{}:{key}",
                payload["id"]
            );
            matched += 1;
        }
    }
    for (key, actual) in [
        ("place", graphics::kitty_place(5, 17, placement)),
        ("delete", graphics::kitty_delete_placement(5, 17)),
        ("free", graphics::kitty_free_image(5)),
    ] {
        assert_eq!(
            actual.as_bytes(),
            reference[key].as_str().unwrap().as_bytes()
        );
        matched += 1;
    }
    assert_eq!(matched, 30);
    println!("Media escape payloads: {matched}/30 matched");
}

#[test]
fn capability_detection() {
    use graphics::Protocol::*;
    for (input, expected) in [
        (json!({"TERM_PROGRAM":"kitty"}), Kitty),
        (json!({"TERM_PROGRAM":"ghostty"}), Kitty),
        (json!({"WEZTERM_PANE":"1"}), Kitty),
        (json!({"WARP_SESSION_ID":"x"}), Kitty),
        (json!({"ITERM_SESSION_ID":"w0"}), Iterm2),
        (
            json!({"ITERM_SESSION_ID":"w0","TERM_PROGRAM":"iTerm.app","TERM_PROGRAM_VERSION":"3.7.0beta9"}),
            Kitty,
        ),
        (
            json!({"TERM_PROGRAM":"iTerm.app","TERM_PROGRAM_VERSION":"3.5.14"}),
            Iterm2,
        ),
        (json!({"TMUX":"/tmp/x","TERM_PROGRAM":"ghostty"}), Text),
        (json!({"TERM":"screen-256color"}), Text),
        (json!({"TERM_PROGRAM":"apple_terminal"}), Text),
    ] {
        assert_eq!(
            graphics::detect(|key| input[key].as_str().map(str::to_owned)),
            expected
        );
    }
}

#[test]
fn cell_reports_and_metrics() {
    use graphics::{Crop, Pixels};
    for (text, width, height) in [
        ("\x1b[6;18;9t", 9, 18),
        ("\x1b[4;900;1600t\x1b[8;30;100t", 16, 30),
        ("junk\x1b[8;40;120t\x1b[4;680;960tmore", 8, 17),
    ] {
        assert_eq!(
            graphics::parse_cell_size_report(text),
            Some(Pixels { width, height })
        );
    }
    for text in ["", "\x1b[6;0;0t", "random noise"] {
        assert!(graphics::parse_cell_size_report(text).is_none());
    }
    let square = Pixels {
        width: 500,
        height: 500,
    };
    assert_eq!(
        graphics::cell_size(
            square,
            40,
            Some(40),
            Pixels {
                width: 20,
                height: 20
            }
        ),
        (40, 40)
    );
    assert_eq!(
        graphics::cell_size(square, 40, Some(40), Pixels::default()),
        (40, 20)
    );
    assert_eq!(
        graphics::cell_size(
            Pixels {
                width: 1200,
                height: 800
            },
            60,
            Some(40),
            Pixels::default()
        ),
        (60, 20)
    );
    let cell = Pixels {
        width: 10,
        height: 20,
    };
    assert_eq!(
        graphics::cover_view(
            Pixels {
                width: 400,
                height: 500
            },
            20,
            5,
            cell
        ),
        Crop {
            x: 0,
            y: 150,
            width: 400,
            height: 200
        }
    );
    assert_eq!(
        graphics::cover_view(
            Pixels {
                width: 1000,
                height: 200
            },
            20,
            5,
            cell
        ),
        Crop {
            x: 300,
            y: 0,
            width: 400,
            height: 200
        }
    );
}

#[test]
fn sniff_images_and_clips() {
    use graphics::Pixels;
    let png = b"\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\x04\0\0\0\x03\0\x08\x06\0\0\0";
    assert_eq!(
        picture::image_dimensions(png, "image/png"),
        Some(Pixels {
            width: 1024,
            height: 768
        })
    );
    assert_eq!(
        picture::image_dimensions(b"GIF89a\x20\x03\x58\x02\0\0\0", "image/gif"),
        Some(Pixels {
            width: 800,
            height: 600
        })
    );
    assert_eq!(attachments::detect_image(png), Some("image/png"));
    assert_eq!(
        attachments::detect_video(b"\0\0\0\x18ftypisom"),
        Some("video/mp4")
    );
    assert_eq!(
        attachments::detect_video(b"\0\0\0\x18ftypqt  "),
        Some("video/quicktime")
    );
    assert!(attachments::detect_video(b"\0\0\0\x18ftypheic").is_none());
    assert!(attachments::detect_video(b"\0\0\0\x18ftypM4A ").is_none());
    assert!(video::probe(b"not a movie").is_none());
    let fits = [
        "application/zip",
        "application/x-zip-compressed",
        "application/gzip",
        "application/octet-stream",
    ];
    assert!(
        fits.iter()
            .all(|mt| attachments::file_manager_artifact(mt, "file"))
    );
    assert!(attachments::file_manager_artifact(
        "text/plain",
        "archive.TGZ"
    ));
    assert!(!attachments::file_manager_artifact(
        "application/pdf",
        "notes.pdf"
    ));
}

#[test]
fn inspector_selection_and_versions() {
    use inspector::{InspectorAction as Action, InspectorMsg as Key, Source};
    let input = json_file(&fixture_dir().join("inputs/inspector-scroll-96.json"));
    let m = &input["input"];
    let rows = inspector::inspector_rows(
        m["staged"].as_array().unwrap(),
        m["sent"].as_array().unwrap(),
        m["produced"].as_array().unwrap(),
    );
    assert_eq!(
        rows.iter().map(|r| r.source).collect::<Vec<_>>(),
        [
            Source::Staged,
            Source::Sent,
            Source::Produced,
            Source::Produced,
            Source::Produced
        ]
    );
    assert_eq!(rows[3].filename, "decision.html");
    assert_eq!(rows[3].version_count, Some(2));
    assert_eq!(rows[3].value["iteration_id"], "iteration-new");
    let mut state = inspector::InspectorState {
        rows,
        ..Default::default()
    };
    assert!(matches!(state.update(Key::Read, 16), Some(Action::Open(_))));
    assert!(matches!(
        state.update(Key::Remove, 16),
        Some(Action::Remove(_))
    ));
    assert_eq!(state.update(Key::Down, 16), None);
    assert!(matches!(state.update(Key::Read, 16), Some(Action::View(_))));
    state.update(Key::End, 16);
    assert_eq!(state.update(Key::Remove, 16), Some(Action::Close));
    assert!(state.scroll > 0);
}

#[tokio::test]
async fn opener_fallback_and_reveal() {
    use opener::Host;
    assert_eq!(
        opener::open_commands(Host::Wsl, "https://example.com")[..2],
        [
            vec!["wslview", "https://example.com"],
            vec!["explorer.exe", "https://example.com"]
        ]
    );
    assert_eq!(
        opener::reveal_commands(Host::Mac, "/tmp/a b/bundle.zip", None),
        [vec!["open", "-R", "/tmp/a b/bundle.zip"]]
    );
    let list = opener::reveal_commands(Host::Unix, "/home/u/Pobrane/a,b.zip", None);
    assert_eq!(list[0][6], "org.freedesktop.FileManager1.ShowItems");
    assert_eq!(list[0][7], "array:string:file:///home/u/Pobrane/a%2Cb.zip");
    assert_eq!(list[1], ["xdg-open", "/home/u/Pobrane"]);
    let list = opener::reveal_commands(
        Host::Wsl,
        "/tmp/bundle.zip",
        Some(r"\\wsl.localhost\Ubuntu\tmp\bundle.zip"),
    );
    assert_eq!(
        list[0],
        [
            "explorer.exe",
            r"/select,\\wsl.localhost\Ubuntu\tmp\bundle.zip"
        ]
    );
    assert_eq!(list[1][0], "dbus-send");
    assert_eq!(
        opener::reveal_commands(Host::Wsl, "/tmp/bundle.zip", None)[0][0],
        "dbus-send"
    );
    assert_eq!(
        opener::open_local(Path::new("/vis-missing/bundle.zip"), true).await,
        Err(opener::OpenError::Rejected)
    );
    assert_eq!(
        opener::safe_target(Path::new("/tmp/ws"), "../outside"),
        Err(opener::OpenError::EscapesWorkspace)
    );
    assert_eq!(
        opener::safe_target(Path::new("/tmp/ws"), "file:///tmp/ws/a%20b#L3")
            .unwrap()
            .line,
        Some(3)
    );
    #[cfg(unix)]
    {
        let command = |parts: &[&str]| parts.iter().map(|s| (*s).to_owned()).collect::<Vec<_>>();
        assert_eq!(
            opener::launch(vec![
                command(&["/vis-missing/executable"]),
                command(&["sh", "-c", "exit 3"]),
                command(&["sh", "-c", "read x; test -z \"$x\""])
            ])
            .await
            .unwrap()[0],
            "sh"
        );
    }
}

#[test]
fn video_reads_clip_frames_in_order() {
    let input = fs::read(fixture_dir().join("inputs/moving-bar.mp4")).unwrap();
    let source = video::probe(&input).unwrap();
    assert!(source.decodable());
    assert_eq!(
        source.size,
        graphics::Pixels {
            width: 64,
            height: 48
        }
    );
    assert_eq!(source.frames, 10);
    assert!((source.fps - 8.0).abs() < 0.01);
    assert!((source.duration - 1.25).abs() < 0.01);
    assert!(!source.has_audio);
    let mut observed = Vec::new();
    video::decode_video(&input, video::DecodeOptions::default(), |frame| {
        let bar = (0..64).find(|&x| frame.rgba[(x, 20)].0[0] > 127).unwrap() / 8;
        observed.push((frame.index, bar, frame.at.as_millis()));
        true
    })
    .unwrap();
    assert_eq!(
        observed,
        (0..10)
            .map(|i| (i, (i % 8) as u32, 125 * i as u128))
            .collect::<Vec<_>>()
    );
    let poster = video::poster(&input, 32).unwrap();
    assert_eq!(poster.dimensions(), (32, 24));
    let mut kept = Vec::new();
    video::decode_video(
        &input,
        video::DecodeOptions {
            max_frames: 3,
            stride: 2,
            max_dimension: 32,
        },
        |frame| {
            kept.push((frame.index, frame.rgba.dimensions()));
            true
        },
    )
    .unwrap();
    assert_eq!(kept, [(0, (32, 24)), (2, (32, 24)), (4, (32, 24))]);
    let gif = video::video_to_gif(&input, video::DecodeOptions::default()).unwrap();
    let decoded = video::decode_gif(&gif, 240).unwrap();
    assert_eq!(decoded.size, source.size);
    assert_eq!(decoded.frames.len(), 10);
    assert_eq!(decoded.loop_count, None);
    assert!((decoded.frames[0].delay.as_millis() as i32 - 125).abs() < 11);
}

#[tokio::test]
async fn prepare_posters_and_upload_only_once() {
    let request = graphics::Prepare {
        path: fixture_dir().join("inputs/moving-bar.mp4"),
        mime: "video/mp4".into(),
        cols: 12,
        rows: 4,
        cell: graphics::Pixels::default(),
        protocol: graphics::Protocol::Kitty,
        crop: None,
    };
    let png = graphics::prepare(request).await.unwrap();
    assert_eq!(
        png.size,
        graphics::Pixels {
            width: 64,
            height: 48
        }
    );
    assert!(png.bytes.starts_with(attachments::PNG));
    let r = graphics::Region {
        key: "first",
        col: 2,
        row: 3,
        placement: graphics::Placement {
            cols: 12,
            rows: 4,
            ..Default::default()
        },
        image: &png,
    };
    let mut terminal = graphics::TerminalImages::default();
    let first = terminal.frame(graphics::Protocol::Kitty, std::slice::from_ref(&r));
    assert!(first.contains("a=t,i=1"));
    assert!(first.contains("\x1b[4;3H\x1b_Ga=p,i=1"));
    assert!(
        !terminal
            .frame(graphics::Protocol::Kitty, &[r])
            .contains("a=t")
    );
    assert_eq!(
        terminal.frame(graphics::Protocol::Kitty, &[]),
        graphics::kitty_delete_placement(1, 1)
    );
    assert_eq!(terminal.clear(), graphics::kitty_free_image(1));
    assert_eq!(graphics::visible_slice(-2, 6, 0, 3), Some((0, 2, 3)));
    assert_eq!(
        graphics::slice_source(
            graphics::Crop {
                x: 0,
                y: 0,
                width: 100,
                height: 120
            },
            6,
            2,
            3
        ),
        Some(graphics::Crop {
            x: 0,
            y: 40,
            width: 100,
            height: 60
        })
    );
}

#[test]
fn sixel_device_report_and_single_band() {
    assert!(graphics::sixel_report("\x1b[?64;1;4;6c"));
    assert!(!graphics::sixel_report("\x1b[?64;14;6c"));
    let image = image::RgbaImage::from_pixel(1, 1, image::Rgba([255, 0, 0, 255]));
    assert_eq!(
        graphics::encode_sixel(&image),
        "\x1bP0;1q\"1;1;1;1#224;2;100;0;0@\x1b\\"
    );
}

#[tokio::test]
async fn artifact_download_streams_and_does_not_replace_files() {
    use std::time::Duration;
    use tokio::{
        io::{AsyncReadExt, AsyncWriteExt},
        net::TcpListener,
        time::timeout,
    };
    use vis_tui_wire::{Attachment, Client, Target};

    const ANSWERS: &str = include_str!("../../../../../contract/fixtures/gateway-answers.json");
    let fixture = serde_json::from_str::<Value>(ANSWERS).unwrap()["answers"].clone();
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap().to_string();
    let lease = fixture["POST /v1/clients"]["client_id"]
        .as_str()
        .unwrap()
        .to_owned();
    let server = tokio::spawn(async move {
        use vis_tui_wire::model::{MIN_CLIENT_PROTOCOL, MIN_GATEWAY_PROTOCOL, PROTOCOL};
        let health = json!({"id":"mock", "status":"ok", "protocol":json!({"protocol":PROTOCOL, "min_client":MIN_CLIENT_PROTOCOL, "min_gateway":MIN_GATEWAY_PROTOCOL, "version":null, "build":null})});
        for (request, response) in [
            ("GET /healthz", Some(health)),
            (
                "POST /v1/clients",
                Some(fixture["POST /v1/clients"].clone()),
            ),
            (
                "GET /v1/sessions/s%20id/artifacts",
                Some(fixture["GET /v1/sessions/:sid/artifacts"].clone()),
            ),
            (
                "GET /v1/sessions/s%20id/iterations/i%20id/attachments/2",
                None,
            ),
            (
                "GET /v1/sessions/s%20id/turns/t%20id/attachments/a%2Fb",
                None,
            ),
            (
                "GET /v1/sessions/s%20id/turns/t%20id/attachments/a%2Fb",
                None,
            ),
        ] {
            let (mut socket, _) = listener.accept().await.unwrap();
            let mut input = Vec::new();
            while !input.ends_with(b"\r\n\r\n") {
                input.push(socket.read_u8().await.unwrap());
            }
            let input = String::from_utf8(input).unwrap();
            assert_eq!(input.lines().next().unwrap(), format!("{request} HTTP/1.1"));
            if request.starts_with("GET /v1/sessions/") {
                assert!(
                    input
                        .to_ascii_lowercase()
                        .contains(&format!("x-vis-client-id: {lease}\r\n"))
                );
            }
            let wire = if let Some(body) = response {
                let body = body.to_string();
                format!(
                    "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
                    body.len()
                )
            } else {
                "HTTP/1.1 200 OK\r\nConnection: close\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n3\r\ndef\r\n0\r\n\r\n".to_owned()
            };
            socket.write_all(wire.as_bytes()).await.unwrap();
        }
    });
    timeout(Duration::from_secs(8), async {
        let target = Target::resolve(Some(&address), None, None, PathBuf::new()).unwrap();
        let client = Client::connect(target, "dev").await.unwrap();
        assert!(client.session_artifacts("s id").await.unwrap().is_empty());
        let a = Attachment::Iteration {
            session: "s id".into(),
            iteration: "i id".into(),
            index: 2,
        };
        let b = Attachment::Turn {
            session: "s id".into(),
            turn: "t id".into(),
            id: "a/b".into(),
        };
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("file");
        assert!(
            media::download(&client, &a, path.clone(), Some(5))
                .await
                .is_err()
        );
        assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 0);
        assert_eq!(
            media::download(&client, &b, path.clone(), Some(6))
                .await
                .unwrap(),
            path
        );
        assert_eq!(fs::read(&path).unwrap(), b"abcdef");
        fs::write(&path, b"existing").unwrap();
        assert!(
            media::download(&client, &b, path.clone(), None)
                .await
                .is_err()
        );
        assert_eq!(fs::read(&path).unwrap(), b"existing");
        assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 1);
        server.await.unwrap();
    })
    .await
    .unwrap();
}
