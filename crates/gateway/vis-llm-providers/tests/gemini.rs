use serde_json::{Value, json};
use vis_llm_providers::{
    canonical::*,
    codec::{ProviderFacts, StreamCodec, cloud_code, gemini},
    sse::Reader,
};

fn py3() -> ToolDefinition {
    ToolDefinition {
        name: "py3".into(),
        description: Some("Run code.".into()),
        schema: json!({"type":"object","properties":{"code":{"type":"string"}},"required":["code"]}),
    }
}

#[test]
fn multimodal_request_and_signed_tool_replay() {
    let facts = ProviderFacts {
        base_url: "https://example.invalid/v1beta/".into(),
        ..ProviderFacts::default()
    };
    let mut request = CanonicalRequest {
        model: "gemini-3".into(),
        stream: true,
        tools: vec![py3()].into(),
        messages: vec![Message::new(
            Role::User,
            vec![
                Content::Image {
                    url: "data:image/png;base64,AAA=".into(),
                    detail: None,
                }
                .into(),
            ],
        )],
        ..CanonicalRequest::default()
    };
    let http = gemini::build_request(&request, &facts);
    assert_eq!(
        http.url,
        "https://example.invalid/v1beta/models/gemini-3:streamGenerateContent?alt=sse"
    );
    let body: Value = serde_json::from_slice(&http.body).unwrap();
    assert_eq!(
        body["contents"],
        json!([{"role":"user","parts":[{"inlineData":{"mimeType":"image/png","data":"AAA="}}]}])
    );
    let mut stream = gemini::Stream::new(&request, &facts);
    let mut reader = Reader::default();
    for chunk in include_bytes!("fixtures/gemini.sse").chunks(1) {
        reader.feed(chunk, |e| stream.feed(e).map(drop)).unwrap();
    }
    assert!(matches!(
        stream.eof().as_slice(),
        [
            StreamEvent::ToolCallEnd { .. },
            StreamEvent::Finish {
                reason: FinishReason::ToolCalls
            }
        ]
    ));
    let result = stream.response();
    assert_eq!(
        result.usage.unwrap(),
        Usage {
            input: 20,
            cache_read: 5,
            output: 10,
            reasoning: 3,
            ..Usage::default()
        }
    );
    assert_eq!(
        result.continuation.raw_finish_reason.as_deref(),
        Some("STOP")
    );
    let id = result
        .parts
        .iter()
        .find_map(|part| match &part.content {
            Content::ToolCall(call) => Some(call.id.clone()),
            _ => None,
        })
        .unwrap();
    request
        .messages
        .push(Message::new(Role::Assistant, result.parts));
    request.messages.push(Message::new(
        Role::User,
        vec![
            Content::ToolResult {
                id,
                text: "result".into(),
                is_error: false,
            }
            .into(),
        ],
    ));
    let http = gemini::build_request(&request, &facts);
    let body: Value = serde_json::from_slice(&http.body).unwrap();
    assert_eq!(
        body["contents"][1]["parts"][2]["thoughtSignature"],
        "call-fixture"
    );
    assert_eq!(
        body["contents"][2]["parts"][0]["functionResponse"]["name"],
        "py3"
    );
    assert_eq!(
        body["contents"][2]["parts"][0]["functionResponse"]["response"],
        json!({"output":"result"})
    );
}

#[test]
fn cloud_code_loads_or_onboards_a_project() {
    use cloud_code::Project;
    assert_eq!(
        cloud_code::parse_project(r#"{"cloudaicompanionProject":{"id":"sample"}}"#),
        Ok(Project::Ready("sample".into()))
    );
    assert_eq!(
        cloud_code::parse_project(
            r#"{"allowedTiers":[{"id":"first"},{"id":"preferred","isDefault":true}]}"#
        ),
        Ok(Project::Onboard("preferred".into()))
    );
    assert_eq!(
        cloud_code::parse_onboard(
            r#"{"done":true,"response":{"cloudaicompanionProject":"sample"}}"#
        ),
        Some("sample".into())
    );
    let request = CanonicalRequest {
        model: "test-model".into(),
        ..CanonicalRequest::default()
    };
    let http = cloud_code::build_request(&request, &ProviderFacts::default(), "sample", "test-id");
    let body: Value = serde_json::from_slice(&http.body).unwrap();
    assert_eq!(
        body,
        json!({"project":"sample","model":"test-model","request":{"contents":[]},"requestType":"agent","userAgent":"antigravity","requestId":"agent-test-id"})
    );
}
