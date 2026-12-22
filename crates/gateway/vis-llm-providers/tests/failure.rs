use serde_json::{Value, json};
use vis_llm_providers::{
    error::{Category::*, *},
    ports::Headers,
};

#[test]
fn vis_provider_error_vectors() {
    for (status, body, expected, retryable) in [
        (
            None,
            "HTTP/1.1 header parser received no bytes",
            TransportDrop,
            true,
        ),
        (None, "closed", Unknown, false),
        (
            Some(404),
            r#"{"error":{"type":"not_found_error","message":"model: claude-opus-5-6"}}"#,
            ModelUnavailable,
            false,
        ),
        (
            Some(404),
            r#"{"error":{"type":"not_found_error","message":"file: file_123"}}"#,
            InvalidRequest,
            false,
        ),
        (
            Some(400),
            r#"{"error":{"message":"bad"}}"#,
            InvalidRequest,
            false,
        ),
        (
            None,
            "Remote host terminated the handshake",
            TransportDrop,
            true,
        ),
        (
            None,
            "PKIX path building failed: unable to find valid certification path",
            Unknown,
            false,
        ),
        (
            Some(400),
            "context_length_exceeded",
            ContextLengthExceeded,
            false,
        ),
        (
            Some(400),
            "Extra inputs are not permitted",
            InvalidRequest,
            false,
        ),
        (
            Some(402),
            "Exceptional status code: 402",
            QuotaExhausted,
            false,
        ),
        (
            Some(400),
            "The requested item was created under a different Azure OpenAI resource",
            ResourceMismatch,
            false,
        ),
        (
            Some(502),
            "litellm.APIConnectionError: HTTP/1.1 header parser received no bytes",
            TransportDrop,
            true,
        ),
        (Some(502), "Bad gateway", GatewayUnavailable, true),
        (
            Some(408),
            "litellm.Timeout: BedrockException: Timeout Error - litellm.Timeout: Connection timed out.",
            ConnectTimeout,
            true,
        ),
        (
            Some(503),
            "<html>Service Unavailable</html>",
            GatewayUnavailable,
            true,
        ),
        (Some(429), "", RateLimited, true),
        (Some(529), "Overloaded", GatewayUnavailable, true),
        (Some(526), "", Unknown, false),
        (Some(429), "usage_limit_reached", QuotaExhausted, false),
        (
            Some(429),
            r#"{"error":{"message":"Quota exceeded","details":[{"reason":"RATE_LIMIT_EXCEEDED"}]}}"#,
            RateLimited,
            true,
        ),
        (Some(429), "token_expired", Auth, false),
    ] {
        let error = Evidence {
            status,
            body,
            ..Evidence::default()
        };
        let result = classify(&error, 0);
        assert_eq!(
            (result.category, result.retryable, result.status),
            (expected, retryable, status),
            "{body}"
        );
    }
}

#[test]
fn typed_and_attempt_evidence_does_not_invent_retries() {
    let truncated = Evidence {
        kind: Some(FailureKind::Truncated),
        reached_output: true,
        ..Evidence::default()
    };
    let classified = classify(&truncated, 0);
    assert_eq!(classified.category, StreamInterrupted);
    assert_eq!(classified.reached_model, Some(true));
    assert!(!classified.retryable);
    let refusal = Evidence {
        kind: Some(FailureKind::Refusal),
        ..Evidence::default()
    };
    assert_eq!(classify(&refusal, 0).category, ContentFiltered);
    assert!(!classify(&refusal, 0).retryable);
    let auth = classify(
        &Evidence {
            status: Some(401),
            ..Evidence::default()
        },
        0,
    );
    let timeout = classify(
        &Evidence {
            status: Some(408),
            ..Evidence::default()
        },
        0,
    );
    assert_eq!(
        classify(
            &Evidence {
                attempts: &[auth.clone(), auth.clone()],
                ..Evidence::default()
            },
            0
        )
        .category,
        Auth
    );
    assert_eq!(
        classify(
            &Evidence {
                attempts: &[auth, timeout],
                ..Evidence::default()
            },
            0
        )
        .category,
        Unknown
    );
    let repair = Evidence {
        status: Some(400),
        body: "prompt_cache_breakpoint is not supported on this model",
        ..Evidence::default()
    };
    assert_eq!(request_repair(&repair), Some(Repair::DisableExplicitCache));
    assert_eq!(
        request_repair(&Evidence {
            reached_output: true,
            ..repair
        }),
        None
    );
}

#[test]
fn cooldowns_use_the_supplied_wall_clock() {
    let now = 784111770000;
    assert_eq!(
        parse_retry_after("Sun, 06 Nov 1994 08:49:37 GMT", now),
        Some(7000)
    );
    assert_eq!(
        parse_retry_after("Sun, 30 Feb 1994 08:49:37 GMT", now),
        None
    );
    assert_eq!(parse_retry_after("-1", now), None);
    let headers = [("retry-after".into(), "Sun, 06 Nov 1994 08:49:37 GMT".into())].into();
    assert_eq!(
        retry_after_ms(
            &Evidence {
                headers: Some(&headers),
                ..Evidence::default()
            },
            now,
        ),
        None
    );
    let body = r#"{"error":{"details":[{"@type":"type.googleapis.com/google.rpc.ErrorInfo","metadata":{"quotaResetDelay":"2h5m30s"}}]}}"#;
    assert_eq!(
        retry_after_ms(
            &Evidence {
                body,
                ..Evidence::default()
            },
            now
        ),
        Some(7530000)
    );
    let body = r#"{"error":{"type":"usage_limit_reached","resets_in_seconds":2.5}}"#;
    assert_eq!(
        retry_after_ms(
            &Evidence {
                body,
                ..Evidence::default()
            },
            now
        ),
        Some(2500)
    );
    let headers = Headers::from([
        (
            "anthropic-ratelimit-unified-status".into(),
            "rejected".into(),
        ),
        (
            "anthropic-ratelimit-unified-reset".into(),
            "1994-11-06T08:49:37Z".into(),
        ),
    ]);
    assert_eq!(
        retry_after_ms(
            &Evidence {
                headers: Some(&headers),
                status: Some(429),
                ..Evidence::default()
            },
            now
        ),
        Some(7000)
    );
    assert_eq!(
        retry_after_ms(
            &Evidence {
                headers: Some(&headers),
                status: Some(200),
                ..Evidence::default()
            },
            now
        ),
        None
    );
}

#[test]
fn retry_delay_fits_gateway_payload_schema() {
    let schema: Value =
        serde_json::from_str(include_str!("../../../../contract/schema/gateway.json")).unwrap();
    let schema = &schema["$defs"]["provider_retry_payload"];
    let headers = Headers::from([
        ("Retry-After".into(), "2".into()),
        ("x-request-id".into(), "req_test".into()),
    ]);
    let failure = classify(
        &Evidence {
            status: Some(429),
            headers: Some(&headers),
            ..Evidence::default()
        },
        1000,
    );
    let payload =
        json!({"turn_id":"turn-test","delay_ms":failure.retry_after_ms.unwrap(),"error":failure});
    assert_eq!(failure.request_id.as_deref(), Some("req_test"));
    assert_eq!(failure.resets_at, Some(3000));
    let keys = payload.as_object().unwrap();
    assert!(
        schema["required"]
            .as_array()
            .unwrap()
            .iter()
            .all(|k| keys.contains_key(k.as_str().unwrap()))
    );
    assert!(keys.keys().all(|k| !schema["properties"][k].is_null()));
    let rule = &schema["properties"]["delay_ms"];
    assert_eq!(rule["type"], "integer");
    assert!(payload["delay_ms"].as_u64().unwrap() >= rule["minimum"].as_u64().unwrap());
}

#[test]
fn filter_keeps_provider_categories_and_refusal_details() {
    let body = r#"{"error":{"code":"content_filter","message":"The response was filtered","inner_error":{"code":"ResponsibleAIPolicyViolation","content_filter_result":{"violence":{"filtered":true,"severity":"medium"}}}}}"#;
    let error = classify(
        &Evidence {
            status: Some(400),
            body,
            ..Evidence::default()
        },
        0,
    );
    assert_eq!(error.category, ContentFiltered);
    assert_eq!(error.reached_model, Some(false));
    assert_eq!(error.filter.unwrap().categories, vec!["violence (medium)"]);
    let stop = json!({"type":"refusal","category":"cyber","explanation":"Declined: could enable cyber harm."});
    let error = classify(
        &Evidence {
            kind: Some(FailureKind::Refusal),
            stop_details: Some(&stop),
            ..Evidence::default()
        },
        0,
    );
    assert!(!error.retryable);
    assert_eq!(
        error.filter.unwrap().explanation.as_deref(),
        Some("Declined: could enable cyber harm.")
    );
}
