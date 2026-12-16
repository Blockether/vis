use serde_json::{Value, json};
use vis_llm_providers::{
    canonical::{CanonicalRequest, Content, Message, Role},
    codec::{ProviderFacts, accepts_input, chat, cloud_code, gemini, messages, responses},
    presets::ApiStyle,
};

fn document(data: &str) -> Content {
    Content::Document {
        name: "paper.pdf".into(),
        media_type: "application/pdf".into(),
        data: data.into(),
    }
}

fn audio(media_type: &str) -> Content {
    Content::Audio {
        media_type: media_type.into(),
        data: "AAAA".into(),
    }
}

#[test]
fn binary_parts_use_each_providers_wire_shape() {
    let input = CanonicalRequest {
        model: "fixture-chat".into(),
        messages: vec![Message::new(
            Role::User,
            vec![
                Content::Text {
                    text: "Read these parts.".into(),
                }
                .into(),
                document("JVBERg==").into(),
                audio("audio/wav").into(),
            ],
        )],
        ..CanonicalRequest::default()
    };
    let facts = ProviderFacts::default();
    let cases = [
        (
            chat::build_request(&input, &facts),
            "/messages/0/content",
            json!([
                {"type":"text","text":"Read these parts."},
                {"type":"file","file":{"filename":"paper.pdf","file_data":"data:application/pdf;base64,JVBERg=="}},
                {"type":"input_audio","input_audio":{"format":"wav","data":"AAAA"}},
            ]),
        ),
        (
            messages::build_request(&input, &facts),
            "/messages/0/content",
            json!([
                {"type":"text","text":"Read these parts."},
                {"type":"document","title":"paper.pdf","source":{"type":"base64","media_type":"application/pdf","data":"JVBERg=="}},
            ]),
        ),
        (
            responses::build_request(&input, &facts),
            "/input/0/content",
            json!([
                {"type":"input_text","text":"Read these parts."},
                {"type":"input_file","filename":"paper.pdf","file_data":"data:application/pdf;base64,JVBERg=="},
            ]),
        ),
    ];
    for (wire, at, expected) in cases {
        let body: Value = serde_json::from_slice(&wire.body).unwrap();
        assert_eq!(body.pointer(at), Some(&expected), "{}", wire.url);
    }
    let expected = json!([
        {"text":"Read these parts."},
        {"inlineData":{"mimeType":"application/pdf","data":"JVBERg=="}},
        {"inlineData":{"mimeType":"audio/wav","data":"AAAA"}},
    ]);
    let direct: Value =
        serde_json::from_slice(&gemini::build_request(&input, &facts).body).unwrap();
    assert_eq!(direct["contents"][0]["parts"], expected);
    let wrapped: Value = serde_json::from_slice(
        &cloud_code::build_request(&input, &facts, "project", "request-id").body,
    )
    .unwrap();
    assert_eq!(wrapped["request"]["contents"][0]["parts"], expected);
}

#[test]
fn native_recordings_use_only_supported_transports() {
    let video = Content::Video {
        media_type: "video/mp4".into(),
        data: "AQID".into(),
    };
    assert!(!accepts_input(ApiStyle::Gemini, Role::Assistant, &video));
    assert!(!accepts_input(ApiStyle::Responses, Role::User, &video));
    let input = CanonicalRequest {
        model: "gpt-6.3-astra".into(),
        messages: vec![Message::new(
            Role::User,
            vec![audio("audio/wav").into(), video.into()],
        )],
        ..Default::default()
    };
    let facts = ProviderFacts {
        provider: "openai-codex".into(),
        ..Default::default()
    };
    let body: Value =
        serde_json::from_slice(&responses::build_request(&input, &facts).body).unwrap();
    assert_eq!(
        body["input"][0]["content"],
        json!([{"type":"input_audio","audio_url":"data:audio/wav;base64,AAAA"}])
    );
    let body: Value =
        serde_json::from_slice(&gemini::build_request(&input, &ProviderFacts::default()).body)
            .unwrap();
    assert_eq!(
        body["contents"][0]["parts"][1],
        json!({"inlineData":{"mimeType":"video/mp4","data":"AQID"}})
    );
    let router = ProviderFacts {
        provider: "openrouter".into(),
        ..Default::default()
    };
    let body: Value = serde_json::from_slice(&chat::build_request(&input, &router).body).unwrap();
    assert_eq!(
        body["messages"][0]["content"][1],
        json!({"type":"video_url","video_url":{"url":"data:video/mp4;base64,AQID"}})
    );
}

#[test]
fn unsupported_binary_parts_cannot_select_a_route() {
    for style in [
        ApiStyle::Chat,
        ApiStyle::Messages,
        ApiStyle::Responses,
        ApiStyle::Gemini,
        ApiStyle::CloudCode,
    ] {
        assert!(accepts_input(style, Role::User, &document("AAAA")));
        assert!(!accepts_input(style, Role::Assistant, &document("AAAA")));
        for malformed in [
            "",
            "====",
            "A=A=",
            "ZZZ-",
            "AA",
            "https://example.invalid/file",
        ] {
            assert!(!accepts_input(style, Role::User, &document(malformed)));
        }
        assert!(!accepts_input(style, Role::User, &audio("text/plain")));
        assert_eq!(
            accepts_input(style, Role::User, &audio("audio/wav")),
            matches!(
                style,
                ApiStyle::Chat | ApiStyle::Gemini | ApiStyle::CloudCode
            )
        );
    }
}
