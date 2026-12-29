#![cfg(target_os = "macos")]

use http_body_util::{BodyExt, Full};
use hyper::{
    Request, Response,
    body::{Bytes, Incoming},
    server::conn::http1,
    service::service_fn,
};
use hyper_util::rt::TokioIo;
use serde_json::{Value, json};
use std::{convert::Infallible, sync::Arc, time::Duration};
use tokio::net::TcpListener;
use vis_contract::{config::McpServer, mcp::McpMethod};
use vis_gateway_core::{mcp::Definition, testing::ManualClock};
use vis_llm::native::NativeHttp;
use vis_llm_providers::ports::Header;
use vis_mcp::HttpMcp;

async fn peer(req: Request<Incoming>) -> Result<Response<Full<Bytes>>, Infallible> {
    assert_eq!(req.method(), "POST");
    let mut response = Response::builder();
    let output = if req.uri().path() == "/auth" {
        response = response
            .status(401)
            .header("www-authenticate", "Bearer realm=fixture");
        String::new()
    } else {
        assert_eq!(req.uri().path(), "/mcp");
        let session = req.headers().get(Header::McpSessionId.name()).cloned();
        let call: Value =
            serde_json::from_slice(&req.into_body().collect().await.unwrap().to_bytes()).unwrap();
        let method = call["method"].as_str().unwrap();
        let result = match method {
            "server/discover" => {
                assert!(session.is_none());
                let error = json!({"jsonrpc":"2.0","id":call["id"],"error":{"code":-32601,"message":"Method not found"}});
                return Ok(response
                    .header("content-type", "application/json")
                    .body(Full::new(Bytes::from(error.to_string())))
                    .unwrap());
            }
            "initialize" => {
                response = response.header("mcp-session-id", "loopback");
                json!({"protocolVersion":"2025-06-18","capabilities":{"tools":{}}})
            }
            "notifications/initialized" => {
                assert_eq!(session.unwrap(), "loopback");
                return Ok(response.status(202).body(Full::default()).unwrap());
            }
            "tools/list" => {
                assert_eq!(session.unwrap(), "loopback");
                json!({"tools":[{"name":"echo"}]})
            }
            "tools/call" => {
                assert_eq!(session.unwrap(), "loopback");
                assert_eq!(call["params"]["name"], "echo");
                json!({"content":[{"type":"text","text":call["params"]["arguments"]["text"]}]})
            }
            _ => panic!("Unexpected MCP method"),
        };
        response = response.header("content-type", "application/json");
        json!({"jsonrpc":"2.0","id":call["id"],"result":result}).to_string()
    };
    Ok(response.body(Full::new(Bytes::from(output))).unwrap())
}

#[tokio::test]
async fn native_http_lists_and_calls_tools_and_reports_bearer_refusal() {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = listener.local_addr().unwrap();
    let server = tokio::spawn(async move {
        while let Ok((io, _)) = listener.accept().await {
            tokio::spawn(async move {
                let _ = http1::Builder::new()
                    .serve_connection(TokioIo::new(io), service_fn(peer))
                    .await;
            });
        }
    });
    let host = HttpMcp::new(
        Arc::new(NativeHttp::default()),
        Arc::new(ManualClock::default()),
    );
    let definition = |path| Definition {
        name: "fixture".into(),
        managed: true,
        spec: McpServer::read(
            &json!({"url":format!("http://{addr}/{path}"),"transport":"streamable_http"}),
        )
        .unwrap(),
    };
    let check = tokio::time::timeout(Duration::from_secs(5), async {
        let connection = host.connect(&definition("mcp")).await.unwrap();
        assert_eq!(connection.catalog().tools, [json!({"name":"echo"})]);
        let result = connection
            .call(
                McpMethod::CallTool,
                json!({"name":"echo","arguments":{"text":"loopback"}}),
            )
            .await
            .unwrap();
        assert_eq!(result["content"][0]["text"], "loopback");
        let auth = host.connect(&definition("auth")).await.unwrap();
        assert!(auth.catalog().needs_auth);
        assert!(auth.catalog().tools.is_empty());
    })
    .await;
    server.abort();
    let _ = server.await;
    check.expect("The loopback MCP server did not respond");
}
