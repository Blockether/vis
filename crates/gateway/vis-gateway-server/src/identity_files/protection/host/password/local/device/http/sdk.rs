//! Trusted test host for the real SDK. Only public pins, challenges and
//! settings cross the pipes. Rust owns the synthetic device and HTTP tickets.
use super::*;
use crate::client_proof::enrollment::Target;
use std::{net::SocketAddr, process::Stdio};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};

const SCRIPT: &str = r#"
import base64, json, sys
from blockether.vis import Client, errors
from blockether.vis._backend._native_auth import Binding, Session

pin = Binding(sys.argv[1], *(bytes.fromhex(x) for x in sys.argv[2:]), (0,0,0), 'interactive')

class Host:
    binding = pin
    def issue(self, binding, refresh):
        assert binding == pin
        print('renew' if refresh else 'login', flush=True)
        return bytes.fromhex(input())
    def finish(self, document):
        print(document.hex(), flush=True)
        assert input() == 'accepted'
    def dispatch(self, operation, payload):
        assert operation == 'request'
        request = json.loads(payload)
        assert request['method'] == 'GET' and request['target'] == '/v1/settings'
        assert not request['content']
        print('settings', flush=True)
        data = bytes.fromhex(input())
        return json.dumps({'status': 200, 'headers': {'content-type': 'application/json'},
                           'content': base64.b64encode(data).decode()}).encode()
    def logout(self):
        print('logout', flush=True)
        assert input() == 'closed'

def retired(client):
    try:
        client.routes.get_settings()
    except errors.PermissionDenied:
        return
    raise AssertionError('retired client still usable')

old = Client.native(Session(Host(), pin))
settings = old.routes.get_settings()
assert settings is not None
current = old.renew()
retired(old)
assert current.routes.get_settings() == settings
current.logout()
retired(current)
"#;

async fn settings(
    address: &crate::endpoint::RemoteEndpoint,
    ticket: &str,
    expected: StatusCode,
) -> Vec<u8> {
    let request = hyper::Request::get("/v1/settings")
        .header(Header::Authorization.name(), ticket)
        .header(Header::Protocol.name(), "26")
        .body(http_body_util::Full::new(hyper::body::Bytes::new()))
        .unwrap();
    let (status, _, body) = contract::exchange_at(address, request).await;
    assert_eq!(status, expected);
    body
}

pub(super) async fn exercise(address: SocketAddr, device: &Client, target: &Target) {
    exercise_at(&format!("http://{address}"), device, target).await;
}

pub(super) async fn exercise_at(origin: &str, device: &Client, target: &Target) {
    let address: crate::endpoint::RemoteEndpoint = origin
        .strip_prefix("http://")
        .unwrap_or(origin)
        .parse()
        .unwrap();
    let (binary, runtime) = crate::host::runtime::sdk_fixture();
    let mut child = tokio::process::Command::new(binary)
        .env_clear()
        .current_dir(runtime)
        .args(["-I", "-B", "-c", SCRIPT])
        .arg(origin)
        .args([target.gateway, target.human, target.client].map(|id| hex(id.as_bytes())))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .kill_on_drop(true)
        .spawn()
        .unwrap();
    let mut input = child.stdin.take().unwrap();
    let mut output = BufReader::new(child.stdout.take().unwrap()).lines();
    let http = Http::Gateway(address.clone());
    let phone = Device {
        id: device.id,
        sign: &|doc| device.proof(doc),
    };
    let mut ticket: Option<Zeroizing<String>> = None;
    for action in ["login", "renew"] {
        assert_eq!(output.next_line().await.unwrap().unwrap(), action);
        let challenge = match ticket.as_ref() {
            None => contract::challenge(&http, device.id).await,
            Some(previous) => contract::renewal(&http, previous).await,
        };
        let document = hex(challenge.document.as_bytes());
        input
            .write_all(format!("{document}\n").as_bytes())
            .await
            .unwrap();
        assert_eq!(output.next_line().await.unwrap().unwrap(), document);
        let next = Zeroizing::new(contract::finish_once(&http, &challenge, &phone).await);
        if let Some(old) = ticket.replace(next) {
            settings(&address, &old, StatusCode::UNAUTHORIZED).await;
        }
        input.write_all(b"accepted\n").await.unwrap();
        assert_eq!(output.next_line().await.unwrap().unwrap(), "settings");
        let data = settings(&address, ticket.as_ref().unwrap(), StatusCode::OK).await;
        input
            .write_all(format!("{}\n", hex(&data)).as_bytes())
            .await
            .unwrap();
    }
    assert_eq!(output.next_line().await.unwrap().unwrap(), "logout");
    let ticket = ticket.unwrap();
    post(
        &http,
        "/v1/identity/logout",
        &[(Header::Authorization, &ticket)],
        b"{}",
        StatusCode::OK,
    )
    .await;
    settings(&address, &ticket, StatusCode::UNAUTHORIZED).await;
    input.write_all(b"closed\n").await.unwrap();
    drop(input);
    assert!(child.wait().await.unwrap().success());
}
