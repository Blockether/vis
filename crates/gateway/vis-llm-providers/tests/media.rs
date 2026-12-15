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
