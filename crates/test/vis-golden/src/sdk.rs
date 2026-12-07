//! Replay the SDK boundary recordings without changing the source fixture.
use super::{Normalizer, Options, Reply, Request, Result, Target, first_diff};
use serde::Deserialize;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, fs, io::Write, path::Path};

const FIXTURE: &str = concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../../../contract/fixtures/sdk-exchanges.json"
);
const SHARD_LIMIT: u64 = 1_000_000;

mod order;

#[derive(Deserialize)]
struct Manifest {
    size: usize,
    sha256: String,
    parts: Vec<String>,
}

fn assemble(folder: &Path) -> Result<Vec<u8>> {
    let manifest: Manifest = serde_json::from_slice(&fs::read(folder.join("manifest.json"))?)?;
    if manifest.parts.len() < 2 || fs::read_dir(folder)?.count() != manifest.parts.len() + 1 {
        return Err("invalid SDK fixture shard inventory".into());
    }
    let mut bytes = Vec::new();
    for (index, name) in manifest.parts.iter().enumerate() {
        if *name != format!("{index:04}.part") {
            return Err("invalid SDK fixture shard order".into());
        }
        let path = folder.join(name);
        let meta = fs::symlink_metadata(&path)?;
        if !meta.is_file() || meta.len() == 0 || meta.len() > SHARD_LIMIT {
            return Err("invalid SDK fixture shard size or type".into());
        }
        bytes.extend(fs::read(path)?);
    }
    if bytes.len() != manifest.size || format!("{:x}", Sha256::digest(&bytes)) != manifest.sha256 {
        return Err("SDK fixture digest or size does not match".into());
    }
    Ok(bytes)
}

fn read_recordings(path: Option<&Path>) -> Result<Suite> {
    let bytes = if let Some(path) = path {
        if path.is_dir() {
            assemble(path)?
        } else {
            fs::read(path)?
        }
    } else {
        match fs::read(FIXTURE) {
            Ok(bytes) => bytes,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                assemble(Path::new(concat!(
                    env!("CARGO_MANIFEST_DIR"),
                    "/../../../contract/fixtures/sdk-exchanges.json.parts"
                )))?
            }
            Err(error) => return Err(error.into()),
        }
    };
    Ok(serde_json::from_slice(&bytes)?)
}

#[derive(Deserialize)]
struct Suite {
    version: u8,
    exchanges: BTreeMap<String, Vec<Exchange>>,
}

impl Suite {
    fn replay_order(mut self) -> impl Iterator<Item = (String, Vec<Exchange>)> {
        // These requests make the disposable gateway unavailable for later cases.
        let last = ["POST /v1/admin/drain", "POST /v1/admin/stop"]
            .map(|route| self.exchanges.remove_entry(route));
        self.exchanges.into_iter().chain(last.into_iter().flatten())
    }
}

#[derive(Deserialize)]
struct Exchange {
    request: RecordedRequest,
    response: Value,
}

#[derive(Deserialize)]
struct RecordedRequest {
    path: String,
    query: Option<String>,
    headers: BTreeMap<String, Option<String>>,
    #[serde(default)]
    body: Value,
}

fn request(method: &str, case: &Exchange, workspace: &Path) -> Result<Request> {
    let input = &case.request;
    let mut body = input.body.get("json").cloned();
    if matches!(
        input.path.as_str(),
        "/v1/sessions" | "/v1/projects" | "/v1/projects/actions/ensure"
    ) && let Some(root) = body.as_mut().and_then(|b| b.get_mut("root"))
    {
        *root = json!(workspace);
    }
    let mut headers: BTreeMap<_, _> = input
        .headers
        .iter()
        .filter_map(|(name, value)| Some((name.clone(), value.clone()?)))
        .collect();
    headers.insert("accept-encoding".into(), "identity".into());
    let sse_until = case.response["body"]["events"]
        .as_array()
        .and_then(|events| events.last())
        .map(|event| event["event"].as_str().ok_or("recorded event has no name"))
        .transpose()?
        .into_iter()
        .map(str::to_owned)
        .collect();
    Ok(Request {
        method: method.into(),
        path: input.path.clone(),
        query: input.query.clone(),
        headers,
        body,
        body_base64: input.body["base64"].as_str().map(str::to_owned),
        sse_until,
        ..Request::default()
    })
}

fn project_reply(reply: Reply, expected: &Value) -> Value {
    let keys = expected["headers"].as_object().into_iter().flatten();
    let headers: BTreeMap<_, _> = keys
        .filter_map(|(name, _)| Some((name, reply.headers.get(name)?.first()?)))
        .collect();
    let mut result = json!({"status":reply.status,"headers":headers});
    if let Some(frames) = reply.body["sse"].as_array() {
        let events: Vec<_> = frames
            .iter()
            .filter_map(|frame| {
                let lines = frame["fields"].as_array()?;
                let field = |key| {
                    lines
                        .iter()
                        .find_map(|line| Some(line.as_str()?.strip_prefix(key)?.trim_start()))
                };
                let data = frame["data"].get("json")?;
                let mut event = json!({"event":field("event:")?,"data":data});
                if let Some(id) = field("id:") {
                    event["id"] = json!(id);
                }
                Some(event)
            })
            .collect();
        result["body"] = json!({"events": events});
    } else if reply.body["empty"] != true {
        result["body"] = reply.body;
    }
    result
}

/// Compare the pinned recording on a fresh native Micro gateway.
pub fn report(options: &Options<'_>, pid: u32, out: impl Write) -> Result<()> {
    report_files(options, pid, None, None, out)
}

/// Replay one order plan on a fresh gateway, or report each capture in isolation.
/// The order plan supplies setup that the source recording does not contain.
pub fn report_files(
    options: &Options<'_>,
    pid: u32,
    recordings: Option<&Path>,
    order: Option<&Path>,
    mut out: impl Write,
) -> Result<()> {
    if !options.base_url.starts_with("http://127.0.0.1:") {
        return Err("SDK replay requires a fresh IPv4 loopback gateway".into());
    }
    let target = Target::parse(options.base_url, true)?;
    let token = fs::read_to_string(options.token_file.ok_or("shadow token file required")?)?;
    let token = token.trim();
    if token.is_empty() {
        return Err("empty shadow token".into());
    }
    let health = target.send(&Request {
        method: "GET".into(),
        path: "/readyz".into(),
        headers: BTreeMap::from([
            ("x-vis-gateway-secret".into(), token.into()),
            ("x-vis-suppress-registry-recovery".into(), "true".into()),
        ]),
        ..Request::default()
    })?;
    let health_body = &health.body["json"];
    if health.status != 200
        || health_body["pid"] != pid
        || health_body["secret_match"] != true
        || health_body["require_token"] == true
    {
        return Err("listener did not confirm the disposable SDK gateway".into());
    }
    let suite = read_recordings(recordings)?;
    if suite.version != 1 || suite.exchanges.is_empty() {
        return Err("unsupported SDK recording".into());
    }
    if let Some(path) = order {
        return order::run(&suite, &fs::read(path)?, options, &target, token, out);
    }
    let (mut matched, mut diff) = (0, 0);
    for (route, cases) in suite.replay_order() {
        let (method, _) = route.split_once(' ').ok_or("invalid SDK route")?;
        for (index, case) in cases.into_iter().enumerate() {
            let id = index + 1;
            let req = request(method, &case, options.workspace)?;
            let expected_status = &case.response["status"];
            match target.send(&req) {
                Ok(reply) => {
                    let status = reply.status;
                    let mut actual = project_reply(reply, &case.response);
                    let mut expected = case.response;
                    for value in [&mut actual, &mut expected] {
                        Normalizer::new(options.shadow_home, target.port, token).reply(value);
                    }
                    if let Some(change) = first_diff(String::new(), Some(&expected), Some(&actual))
                    {
                        diff += 1;
                        writeln!(
                            out,
                            "diff {route} #{id}: HTTP {} -> {status} at {}",
                            expected["status"], change.path
                        )?;
                    } else {
                        matched += 1;
                        writeln!(out, "match {route} #{id}: HTTP {status}")?;
                    }
                }
                Err(error) => {
                    diff += 1;
                    writeln!(
                        out,
                        "diff {route} #{id}: HTTP {expected_status} -> transport ({error})"
                    )?;
                }
            }
        }
    }
    writeln!(out, "SDK recordings: {matched} match, {diff} diff")?;
    Ok(())
}

#[cfg(test)]
#[test]
fn reject_changed_or_reordered_shards() {
    let folder = std::env::temp_dir().join(crate::fresh_id().unwrap());
    fs::create_dir(&folder).unwrap();
    let manifest = |parts| {
        fs::write(
            folder.join("manifest.json"),
            serde_json::to_vec(&json!({
                "size": 2,
                "sha256": format!("{:x}", Sha256::digest(b"ab")),
                "parts": parts,
            }))
            .unwrap(),
        )
        .unwrap()
    };
    fs::write(folder.join("0000.part"), b"a").unwrap();
    fs::write(folder.join("0001.part"), b"b").unwrap();
    manifest(["0000.part", "0001.part"]);
    assert_eq!(assemble(&folder).unwrap(), b"ab");
    manifest(["0001.part", "0000.part"]);
    assert!(assemble(&folder).unwrap_err().to_string().contains("order"));
    manifest(["0000.part", "0001.part"]);
    fs::write(folder.join("0001.part"), b"c").unwrap();
    assert!(
        assemble(&folder)
            .unwrap_err()
            .to_string()
            .contains("digest")
    );
    fs::remove_dir_all(folder).unwrap();
}

#[cfg(test)]
#[test]
fn exact_source_covers_326_http_exchanges() {
    let suite = read_recordings(None).unwrap();
    assert_eq!(suite.version, 1);
    assert_eq!(suite.exchanges.len(), 281);
    assert_eq!(suite.exchanges.values().map(Vec::len).sum::<usize>(), 326);
    assert_eq!(suite.exchanges["GET /v1/attach"].len(), 1);
    assert_eq!(suite.exchanges["POST /v1/attach/:stream_id"].len(), 1);
    let workspace = Path::new("/tmp/vis-sdk-shadow/workspace");
    let ordered: Vec<_> = suite.replay_order().collect();
    assert_eq!(ordered.len(), 281);
    assert_eq!(ordered[279].0, "POST /v1/admin/drain");
    assert_eq!(ordered[280].0, "POST /v1/admin/stop");
    for (route, exchanges) in ordered {
        let (method, _) = route.split_once(' ').unwrap();
        for case in exchanges {
            let req = request(method, &case, workspace).unwrap();
            assert!(
                req.path.starts_with("/v1/")
                    || req.path.starts_with("/docs/")
                    || matches!(req.path.as_str(), "/healthz" | "/metrics" | "/openapi.json")
            );
            assert_eq!(
                req.body_base64.is_some(),
                case.request.body["base64"].is_string()
            );
        }
    }
}
