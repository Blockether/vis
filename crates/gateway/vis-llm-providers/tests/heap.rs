//! A turn sends its whole history again at each step. The encoders write it straight from the
//! messages, so a longer history must not need more heap requests.
use serde_json::json;
use vis_contract::config::DefaultModels;
use vis_llm_providers::{
    canonical::*,
    catalog::Model,
    codec::{ProviderFacts, chat, gemini, messages, responses},
    router::{Provider, RoutePolicy, candidates},
};
use vis_testkit::heap::{Counting, used};

#[global_allocator]
static HEAP: Counting = Counting;

fn talk(model: &str, steps: usize) -> CanonicalRequest {
    let text =
        |role, text: &str| Message::new(role, vec![Content::Text { text: text.into() }.into()]);
    let mut messages = vec![text(Role::System, "Rules"), text(Role::User, "Work")];
    for step in 0..steps {
        let id = format!("vis_t1_i{step}_0");
        let input = json!({"code": "print(\"ż\")\n", "timeout": 30});
        let call = ToolCall {
            id: id.clone(),
            name: "py3".into(),
            input,
        };
        messages.push(Message::new(
            Role::Assistant,
            vec![Content::ToolCall(call).into()],
        ));
        let result = Content::ToolResult {
            id,
            text: "one line\n".into(),
            is_error: false,
        };
        messages.push(Message::new(Role::User, vec![result.into()]));
    }
    CanonicalRequest {
        model: model.into(),
        messages,
        tools: vec![ToolDefinition {
            name: "py3".into(),
            description: None,
            schema: json!({"type":"object","properties":{"code":{"type":"string"}}}),
        }]
        .into(),
        cache_key: Some("key".into()),
        stream: true,
        ..CanonicalRequest::default()
    }
}

#[test]
fn a_long_history_takes_no_more_heap_requests_than_a_short_one() {
    let facts = |provider: &str| ProviderFacts {
        provider: provider.into(),
        base_url: "https://api.test/v1".into(),
        ..ProviderFacts::default()
    };
    type Build = fn(&CanonicalRequest, &ProviderFacts) -> vis_llm_providers::ports::HttpRequest;
    let builds: [(&str, &str, Build); 4] = [
        ("anthropic", "claude-opus-5-6", messages::build_request),
        ("openai", "gpt-5.6", responses::build_request),
        ("mistral", "mistral-large", chat::build_request),
        ("google", "gemini-3-pro", gemini::build_request),
    ];
    for (provider, model, build) in builds {
        let facts = facts(provider);
        let (request, long) = (talk(model, 5), talk(model, 500));
        let (_, short) = used(|| build(&request, &facts));
        let (_, long) = used(|| build(&long, &facts));
        // The body and two lists of ids double their room a few times.
        assert!(
            long.requests <= short.requests + 24 && long.requests <= 64,
            "{provider}: {short:?} {long:?}"
        );
    }
}

/// Each request sends the files of the session again and puts a cache mark on some messages.
#[test]
fn a_cache_mark_copies_no_file() {
    let file: std::sync::Arc<str> = "A".repeat(1 << 20).into();
    let media_type = || "application/octet-stream".to_owned();
    let files = [
        Content::Image {
            url: file.clone(),
            detail: None,
        },
        Content::Audio {
            media_type: media_type(),
            data: file.clone(),
        },
        Content::Video {
            media_type: media_type(),
            data: file.clone(),
        },
        Content::Document {
            name: "a.pdf".into(),
            media_type: media_type(),
            data: file,
        },
    ];
    let message = Message::new(Role::User, files.map(Part::from).to_vec());
    let (marked, heap) = used(|| {
        let mut copy = message.clone();
        if let Some((_, mark)) = copy.parts.cache_marks().last() {
            *mark = Some(CacheTtl::FiveMinutes);
        }
        copy
    });
    assert_ne!(marked, message);
    assert!(heap.bytes < 4096, "{heap:?}");
}

/// Each step of a turn orders all routes, and a fleet can have hundreds of models.
#[test]
fn an_order_of_all_routes_copies_no_name() {
    let models: Vec<_> = (0..60)
        .map(|m| Model::from_name(format!("model-{m}")))
        .collect();
    let fleet: Vec<_> = (0..8)
        .map(|p| Provider {
            id: format!("provider-{p}"),
            models: models.clone().into(),
            reachable: true,
            available: true,
            accounts: vec!["second".into()],
            ..Provider::default()
        })
        .collect();
    let defaults = DefaultModels::default();
    let (order, heap) = used(|| candidates(&fleet, &defaults, &RoutePolicy::default()));
    assert_eq!(order.len(), 8 * 60 * 2);
    assert!(heap.requests <= 16, "{heap:?}");
}
