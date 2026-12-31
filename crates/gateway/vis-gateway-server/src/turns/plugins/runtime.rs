//! One Deno process per installed server or session worker. Only JSON crosses the pipes.
use super::{ApiError, PluginInvocation, STATE_LIMIT, Value, error, rejected};
use serde::{Deserialize, Serialize};
use std::{env, path::PathBuf, process::Stdio, sync::Arc, time::Duration};
use tokio::{
    io::{AsyncReadExt, AsyncWriteExt},
    process::{Child, ChildStdin, ChildStdout, Command},
    sync::{Mutex, mpsc, oneshot},
    task::JoinHandle,
    time::{Instant, timeout, timeout_at},
};
use vis_codec::wire::json_len;
use vis_contract::{base64::base64_encode, env::Var};
use vis_tools::worker::codec::{self, Framing};

const CAPACITY: usize = 4;
const MAX_INPUT: usize = 2 * STATE_LIMIT;
const MAX_SOURCE: usize = 512 * 1024;

// Only this fixed module is present when Deno builds the initial module graph.
// Load the package later, with runtime permissions in force. It never appears
// in the command line or in an executable file on the gateway.
const BOOTSTRAP: &str = r#"
for (const name of ['read', 'write', 'net', 'env', 'sys', 'run', 'ffi', 'import']) {
  if (Deno.permissions.querySync({ name }).state !== 'denied') throw new Error();
}
const exit = Deno.exit.bind(Deno);
const read = Deno.stdin.read.bind(Deno.stdin);
const write = Deno.stdout.write.bind(Deno.stdout);
const decode = TextDecoder.prototype.decode.bind(new TextDecoder('utf-8', { fatal: true }));
const encode = TextEncoder.prototype.encode.bind(new TextEncoder());
const { parse, stringify } = JSON;
const { getPrototypeOf, prototype } = Object;
const { isArray } = Array;
const Bytes = Uint8Array, View = DataView;

async function receive(size) {
  const bytes = new Bytes(size);
  for (let at = 0; at < size;) {
    const n = await read(bytes.subarray(at));
    if (n === null) exit(0);
    at += n;
  }
  return bytes;
}
async function frame() {
  const head = await receive(4);
  return decode(await receive(new View(head.buffer).getUint32(0)));
}
async function send(bytes) {
  for (let at = 0; at < bytes.length;) at += await write(bytes.subarray(at));
}
function jsonValue(key, value) {
  if (value !== null && typeof value === 'object' && !isArray(value)) {
    const parent = getPrototypeOf(value);
    if (parent !== prototype && parent !== null) throw new TypeError();
  }
  return value;
}

// Remove direct access to control pipes and avoid mixing logs with replies.
// The CLI permission boundary applies independently, including to imports.
for (const name of ['Deno', 'process', 'require', 'fetch', 'WebSocket', 'EventSource',
    'Worker', 'BroadcastChannel', 'localStorage', 'sessionStorage', 'caches']) {
  Object.defineProperty(globalThis, name, { value: undefined });
}
globalThis.console = Object.freeze({ log(){}, info(){}, debug(){}, warn(){}, error(){} });
await import('data:text/javascript;charset=utf-8,' + encodeURIComponent(await frame()));
const invoke = globalThis.invoke;
for (;;) {
  const { nonce, input } = parse(await frame());
  const value = await invoke(input);
  const bytes = encode(stringify({ nonce, value }, jsonValue));
  const prefix = new Bytes(4);
  new View(prefix.buffer).setUint32(0, bytes.length);
  await send(prefix);
  await send(bytes);
}
"#;

// Deno's permission flags do not provide the OS boundary required by VIS-FED.
fn require_host_worker() -> Result<(), ApiError> {
    vis_gateway_core::host_helpers::require()
        .map_err(|_| error(403, "Host plugin workers are disabled on this gateway."))
}

fn deno() -> Result<PathBuf, ApiError> {
    let path = Var::Path.os().unwrap_or_default();
    let binary = if cfg!(windows) { "deno.exe" } else { "deno" };
    crate::shell_profile::home()
        .map(|home| home.join(".deno/bin"))
        .into_iter()
        .chain(env::split_paths(&path))
        .filter(|dir| dir.is_absolute())
        .map(|dir| dir.join(binary))
        .find(|file| file.is_file())
        .ok_or_else(|| error(503, "Install Deno on the gateway to run plugins."))
}

fn expired() -> ApiError {
    error(504, "The plugin exceeded its execution deadline.")
}

fn busy() -> ApiError {
    error(429, "Plugin workers are busy. Try again.")
}

#[derive(Serialize)]
struct Request<'a> {
    nonce: &'a str,
    input: &'a PluginInvocation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Reply {
    nonce: String,
    // The installed plugin defines this value. The registry validates its shape.
    value: Value,
}

struct Job {
    nonce: String,
    frame: Vec<u8>,
    deadline: Instant,
    reply: oneshot::Sender<Result<Value, ApiError>>,
    // The pool can only evict a worker with no queued or running calls.
    lease: Arc<()>,
}

struct Process {
    child: Child,
    input: ChildStdin,
    output: ChildStdout,
}

impl Process {
    async fn start(source: &str) -> Result<Self, ApiError> {
        require_host_worker()?;
        let path = deno()?;
        let root = path.ancestors().last().ok_or_else(|| rejected(()))?;
        let mut child = Command::new(&path)
            .current_dir(root)
            .env_clear()
            .args([
                "run", "--quiet", "--no-prompt", "--no-config", "--no-lock",
                "--no-code-cache", "--no-npm", "--no-remote", "--deny-import",
                "--deny-read", "--deny-write", "--deny-ffi", "--deny-net",
                "--deny-env", "--deny-run", "--deny-sys",
                "--v8-flags=--max-old-space-size=40,--max-semi-space-size=2,--stack-size=512,--disallow-code-generation-from-strings",
            ])
            .arg(format!("data:application/javascript;base64,{}", base64_encode(BOOTSTRAP.as_bytes())))
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .kill_on_drop(true)
            .spawn()
            .map_err(|_| error(503, "Could not start the Deno plugin worker."))?;
        let mut input = child.stdin.take().ok_or_else(|| rejected(()))?;
        let output = child.stdout.take().ok_or_else(|| rejected(()))?;
        input
            .write_u32(u32::try_from(source.len()).map_err(rejected)?)
            .await
            .map_err(rejected)?;
        input.write_all(source.as_bytes()).await.map_err(rejected)?;
        Ok(Self {
            child,
            input,
            output,
        })
    }

    async fn call(&mut self, nonce: &str, frame: &[u8]) -> Result<Value, ApiError> {
        require_host_worker()?;
        self.input.write_all(frame).await.map_err(rejected)?;
        let size = self.output.read_u32().await.map_err(rejected)? as usize;
        // Bound before allocating. Allow only the JSON envelope above the state budget.
        if size > STATE_LIMIT + 128 {
            return Err(error(413, "Plugin state exceeds 1 MiB."));
        }
        let mut bytes = vec![0; size];
        self.output.read_exact(&mut bytes).await.map_err(rejected)?;
        let reply: Reply = serde_json::from_slice(&bytes).map_err(rejected)?;
        if reply.nonce != nonce {
            return Err(rejected(()));
        }
        if json_len(&reply.value) > STATE_LIMIT {
            return Err(error(413, "Plugin state exceeds 1 MiB."));
        }
        Ok(reply.value)
    }
}

// One task owns both pipes. Cancellation discards the entire process, so
// neither an incomplete frame nor a late reply can satisfy the next request.
async fn serve(mut jobs: mpsc::Receiver<Job>, source: String, idle: Duration) {
    let mut process: Option<Process> = None;
    loop {
        let next = if process.is_some() {
            let Ok(job) = timeout(idle, jobs.recv()).await else {
                process = None;
                continue;
            };
            job
        } else {
            jobs.recv().await
        };
        let Some(mut job) = next else {
            break;
        };
        if job.reply.is_closed() {
            continue;
        }
        let mut current = process.take();
        let execute = async {
            if let Some(child) = current.as_mut()
                && child.child.try_wait().map_err(rejected)?.is_none()
            {
                return child.call(&job.nonce, &job.frame).await;
            }
            current
                .insert(Process::start(&source).await?)
                .call(&job.nonce, &job.frame)
                .await
        };
        let result = tokio::select! {
            biased;
            () = job.reply.closed() => continue,
            outcome = timeout_at(job.deadline, execute) => outcome.unwrap_or_else(|_| Err(expired())),
        };
        if result.is_ok() {
            process = current;
        }
        drop(job.lease);
        let _ = job.reply.send(result);
    }
}

struct Worker {
    id: String,
    digest: String,
    session: Option<String>,
    lease: Arc<()>,
    sender: mpsc::Sender<Job>,
    task: JoinHandle<()>,
}

impl Worker {
    fn start(id: &str, digest: &str, session: Option<&str>, source: &str, idle: Duration) -> Self {
        let (sender, jobs) = mpsc::channel(2);
        Self {
            id: id.into(),
            digest: digest.into(),
            session: session.map(str::to_owned),
            lease: Arc::new(()),
            sender,
            task: tokio::spawn(serve(jobs, source.into(), idle)),
        }
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        self.task.abort();
    }
}

pub(super) struct Runtime {
    workers: Mutex<Vec<Worker>>,
    deadline: Duration,
    idle: Duration,
}

// Admission happens under the registry's change lock. Waiting must happen
// outside that lock so disable and uninstall can interrupt running code.
pub(super) struct Pending {
    result: oneshot::Receiver<Result<Value, ApiError>>,
    deadline: Instant,
}

impl Pending {
    pub(super) async fn wait(self) -> Result<Value, ApiError> {
        timeout_at(self.deadline, self.result)
            .await
            .map_err(|_| expired())?
            .map_err(|_| error(409, "The plugin worker stopped."))?
    }
}

impl Default for Runtime {
    fn default() -> Self {
        Self {
            workers: Mutex::default(),
            deadline: Duration::from_secs(30),
            idle: Duration::from_secs(60),
        }
    }
}

impl Runtime {
    pub(super) async fn invoke(
        &self,
        id: &str,
        digest: &str,
        session: Option<&str>,
        source: &str,
        input: &PluginInvocation,
    ) -> Result<Value, ApiError> {
        self.enqueue(id, digest, session, source, input)
            .await?
            .wait()
            .await
    }

    pub(super) async fn enqueue(
        &self,
        id: &str,
        digest: &str,
        session: Option<&str>,
        source: &str,
        input: &PluginInvocation,
    ) -> Result<Pending, ApiError> {
        require_host_worker()?;
        let deadline = Instant::now() + self.deadline;
        if source.len() > MAX_SOURCE || json_len(input) > MAX_INPUT {
            return Err(error(413, "Plugin input exceeds its size limit."));
        }
        let mut random = [0; 16];
        getrandom::fill(&mut random).map_err(rejected)?;
        let nonce = base64_encode(&random);
        let frame = codec::encode(
            &Request {
                nonce: &nonce,
                input,
            },
            Framing::Length,
        )
        .map_err(rejected)?;
        let (reply, result) = oneshot::channel();
        {
            let mut workers = self.workers.lock().await;
            workers.retain(|w| !w.task.is_finished() && (w.id != id || w.digest == digest));
            // Most recently used last. Never interrupt another session to admit a new one.
            let worker = if let Some(index) = workers
                .iter()
                .position(|w| w.id == id && w.session.as_deref() == session)
            {
                workers.remove(index)
            } else {
                if workers.len() == CAPACITY {
                    let free = workers
                        .iter()
                        .position(|w| Arc::strong_count(&w.lease) == 1)
                        .ok_or_else(busy)?;
                    workers.remove(free);
                }
                Worker::start(id, digest, session, source, self.idle)
            };
            let job = Job {
                nonce,
                frame,
                deadline,
                reply,
                lease: worker.lease.clone(),
            };
            let sent = worker.sender.try_send(job);
            workers.push(worker);
            sent.map_err(|_| busy())?;
        }
        Ok(Pending { result, deadline })
    }

    pub(super) async fn stop(&self, id: &str) {
        let mut removed: Vec<_> = self
            .workers
            .lock()
            .await
            .extract_if(.., |w| w.id == id)
            .collect();
        for worker in &removed {
            worker.task.abort();
        }
        for worker in &mut removed {
            let _ = (&mut worker.task).await;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;

    const COUNTER: &str = "let n = 0; globalThis.invoke = async () => ++n;";
    const SLOW: &str =
        "globalThis.invoke = () => new Promise(resolve => setTimeout(resolve, 60000));";

    fn input() -> PluginInvocation {
        PluginInvocation::new("counter".into(), None, Default::default())
    }

    async fn call(
        runtime: &Runtime,
        digest: &str,
        sid: Option<&str>,
        source: &str,
    ) -> Result<Value, ApiError> {
        let mut data = input();
        data.sid = sid.map(str::to_owned);
        runtime.invoke("counter", digest, sid, source, &data).await
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn identity_blocks_new_and_retained_plugin_processes() {
        // The helper restriction is irreversible and must not affect other tests.
        const CHILD: &str = "VIS_TEST_PLUGIN_PROCESS";
        if env::var_os(CHILD).is_none() {
            let result = Command::new(env::current_exe().unwrap())
                .args(["--exact", std::thread::current().name().unwrap()])
                .env(CHILD, "1")
                .status()
                .await
                .unwrap();
            assert!(result.success());
            return;
        }
        let runtime = Runtime::default();
        for session in [None, Some("session")] {
            assert_eq!(call(&runtime, "one", session, COUNTER).await.unwrap(), 1);
        }
        vis_gateway_core::host_helpers::disable();
        for session in [None, Some("session"), Some("fresh")] {
            let denied = call(&runtime, "one", session, COUNTER).await.unwrap_err();
            assert_eq!(denied.status, 403);
        }
        assert_eq!(Process::start(COUNTER).await.err().unwrap().status, 403);
        runtime.stop("counter").await;
    }

    #[tokio::test]
    async fn awaits_promises_and_preserves_state_only_in_its_own_process() {
        let runtime = Runtime::default();
        let slow = "globalThis.invoke = async input => {
            await new Promise(resolve => setTimeout(resolve, 350));
            return input.id;
        };";
        assert_eq!(call(&runtime, "slow", None, slow).await.unwrap(), "counter");
        for (sid, count) in [
            (None, 1),
            (Some("first"), 1),
            (Some("second"), 1),
            (Some("first"), 2),
            (None, 2),
        ] {
            assert_eq!(call(&runtime, "one", sid, COUNTER).await.unwrap(), count);
        }
        assert_eq!(call(&runtime, "two", None, COUNTER).await.unwrap(), 1);
        runtime.stop("counter").await;
        assert_eq!(call(&runtime, "two", None, COUNTER).await.unwrap(), 1);
    }

    #[tokio::test]
    async fn workers_have_no_host_bindings_and_enforce_budgets() {
        let runtime = Runtime::default();
        let check = "globalThis.invoke = () => [typeof process, typeof Deno, typeof Worker, typeof require, typeof fetch]";
        let value = call(&runtime, "host", None, check).await.unwrap();
        assert_eq!(value, Value::Array(vec![Value::from("undefined"); 5]));
        for (index, source) in [
            "globalThis.invoke=()=>process.env",
            "globalThis.invoke=()=>require('fs')",
            "globalThis.invoke=()=>fetch('http://localhost')",
            "globalThis.invoke=()=>new ArrayBuffer(64000000)",
            "globalThis.invoke=()=>invoke()",
            "globalThis.invoke=()=>'x'.repeat(1048576)",
            "globalThis.invoke=()=>Promise.reject('sensitive plugin text')",
        ]
        .into_iter()
        .enumerate()
        {
            assert!(
                call(&runtime, &index.to_string(), None, source)
                    .await
                    .is_err(),
                "{source}"
            );
        }
        let mut oversized = input();
        oversized.state = Some(Value::String("x".repeat(2 * STATE_LIMIT)));
        let failure = runtime
            .invoke("counter", "large", None, COUNTER, &oversized)
            .await
            .unwrap_err();
        assert_eq!(failure.status, 413);
    }

    #[tokio::test]
    async fn stops_a_busy_script_and_recovers_after_a_timeout() {
        let runtime = Runtime {
            deadline: Duration::from_secs(2),
            ..Runtime::default()
        };
        let failure = call(&runtime, "loop", None, "while(true){}")
            .await
            .unwrap_err();
        assert_eq!(failure.status, 504);
        assert_eq!(call(&runtime, "healthy", None, COUNTER).await.unwrap(), 1);
    }

    #[tokio::test]
    async fn dropping_a_call_discards_the_process_and_its_unfinished_work() {
        let runtime = Runtime::default();
        let source = "let n=0; globalThis.invoke=({state}) => state ? new Promise(resolve => setTimeout(resolve, 60000)) : ++n;";
        assert_eq!(call(&runtime, "cancel", None, source).await.unwrap(), 1);
        let mut blocked = input();
        blocked.state = Some(Value::Bool(true));
        let running = runtime.invoke("counter", "cancel", None, source, &blocked);
        assert!(timeout(Duration::from_millis(250), running).await.is_err());
        assert_eq!(call(&runtime, "cancel", None, source).await.unwrap(), 1);
    }

    #[tokio::test]
    async fn expires_idle_processes_and_evicts_the_oldest_unused_worker() {
        let runtime = Runtime {
            idle: Duration::from_millis(150),
            ..Runtime::default()
        };
        assert_eq!(call(&runtime, "idle", None, COUNTER).await.unwrap(), 1);
        tokio::time::sleep(Duration::from_millis(250)).await;
        assert_eq!(call(&runtime, "idle", None, COUNTER).await.unwrap(), 1);
        let runtime = Runtime::default();
        for index in 0..=CAPACITY {
            assert_eq!(
                call(&runtime, "full", Some(&index.to_string()), COUNTER)
                    .await
                    .unwrap(),
                1
            );
        }
        assert_eq!(runtime.workers.lock().await.len(), CAPACITY);
        assert_eq!(call(&runtime, "full", Some("0"), COUNTER).await.unwrap(), 1);
    }

    #[tokio::test]
    async fn stop_discards_queued_calls_even_if_the_caller_has_not_started_waiting() {
        let runtime = Runtime::default();
        let first = runtime
            .enqueue("counter", "old", None, SLOW, &input())
            .await
            .unwrap();
        let queued = runtime
            .enqueue("counter", "old", None, SLOW, &input())
            .await
            .unwrap();
        runtime.stop("counter").await;
        assert_eq!(first.wait().await.unwrap_err().status, 409);
        assert_eq!(queued.wait().await.unwrap_err().status, 409);
        assert_eq!(call(&runtime, "new", None, COUNTER).await.unwrap(), 1);
    }

    #[tokio::test]
    async fn stopping_a_plugin_cancels_the_in_flight_call() {
        let runtime = Arc::new(Runtime::default());
        let client = runtime.clone();
        let job = tokio::spawn(async move { call(&client, "never", None, SLOW).await });
        timeout(Duration::from_secs(2), async {
            loop {
                if runtime.workers.lock().await.iter().any(|worker| {
                    Arc::strong_count(&worker.lease) > 1
                        && worker.sender.capacity() == worker.sender.max_capacity()
                }) {
                    return;
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .unwrap();
        runtime.stop("counter").await;
        let failure = timeout(Duration::from_secs(2), job)
            .await
            .unwrap()
            .unwrap()
            .unwrap_err();
        assert_eq!(failure.status, 409);
    }
}
