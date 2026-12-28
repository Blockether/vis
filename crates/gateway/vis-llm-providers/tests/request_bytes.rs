//! The exact bytes of a request to each API. The prompt cache of a provider reads the bytes, so a
//! new field order costs a whole cache.
#![expect(clippy::unwrap_used, reason = "a test stops at the first surprise")]
use serde_json::json;
use vis_llm_providers::{
    canonical::{CanonicalRequest, Content, Message, Role, ToolDefinition},
    codec::{AnthropicThinking, ProviderFacts, chat, gemini, messages, responses},
    ports::HttpRequest,
};

fn request(model: &str) -> CanonicalRequest {
    let message =
        |role, text: &str| Message::new(role, vec![Content::Text { text: text.into() }.into()]);
    CanonicalRequest {
        model: model.into(),
        messages: vec![
            message(Role::System, "Be short."),
            message(Role::User, "Hi"),
        ],
        tools: vec![ToolDefinition {
            name: "py3".into(),
            description: Some("Run it.".into()),
            schema: json!({"type":"object","properties":{"code":{"type":"string"}}}),
        }]
        .into(),
        max_tokens: Some(100),
        cache_key: Some("key".into()),
        stream: true,
        ..CanonicalRequest::default()
    }
}

fn facts(provider: &str) -> ProviderFacts {
    ProviderFacts {
        provider: provider.into(),
        base_url: "https://api.test".into(),
        ..ProviderFacts::default()
    }
}

fn assert_body(request: HttpRequest, wanted: &str) {
    assert_eq!(String::from_utf8(request.body).unwrap(), wanted);
}

#[test]
fn the_field_order_of_each_api_stays() {
    assert_body(
        chat::build_request(&request("gpt-5.6"), &facts("openai")),
        r#"{"model":"gpt-5.6","messages":[{"role":"system","content":"Be short."},{"role":"user","content":"Hi"}],"max_tokens":100,"prompt_cache_key":"key","stream":true,"stream_options":{"include_usage":true},"tools":[{"type":"function","function":{"name":"py3","description":"Run it.","parameters":{"type":"object","properties":{"code":{"type":"string"}}}}}],"tool_choice":"auto"}"#,
    );
    assert_body(
        responses::build_request(&request("gpt-5.6"), &facts("openai-codex")),
        r#"{"model":"gpt-5.6","input":[{"type":"message","role":"user","content":[{"type":"input_text","text":"Hi"}]}],"instructions":"Be short.","stream":true,"store":false,"include":["reasoning.encrypted_content"],"reasoning":{"summary":"auto"},"text":{"verbosity":"low"},"prompt_cache_key":"key","tools":[{"name":"py3","description":"Run it.","parameters":{"type":"object","properties":{"code":{"type":"string"}}},"type":"function"}],"tool_choice":"auto"}"#,
    );
    let thinking = ProviderFacts {
        anthropic_thinking: Some(AnthropicThinking::Budget(2048)),
        ..facts("anthropic")
    };
    assert_body(
        messages::build_request(&request("claude-opus-5-5"), &thinking),
        r#"{"model":"claude-opus-5-5","messages":[{"role":"user","content":"Hi"}],"max_tokens":3072,"stream":true,"thinking":{"type":"enabled","budget_tokens":2048},"tools":[{"name":"py3","description":"Run it.","input_schema":{"type":"object","properties":{"code":{"type":"string"}}}}],"tool_choice":{"type":"auto"},"system":"Be short."}"#,
    );
    assert_body(
        gemini::build_request(&request("gemini-3-pro"), &facts("gemini")),
        r#"{"contents":[{"role":"user","parts":[{"text":"Hi"}]}],"systemInstruction":{"parts":[{"text":"Be short."}]},"generationConfig":{"maxOutputTokens":100},"tools":[{"functionDeclarations":[{"name":"py3","parameters":{"type":"object","properties":{"code":{"type":"string"}}},"description":"Run it."}]}],"toolConfig":{"functionCallingConfig":{"mode":"AUTO"}}}"#,
    );
}
