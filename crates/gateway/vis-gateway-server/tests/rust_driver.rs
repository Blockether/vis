use std::{
    fs,
    io::{Read, Write},
    net::{TcpListener, TcpStream},
    path::Path,
    process::{Child, Command, Stdio},
    time::{Duration, Instant},
};
use vis_lang_rust::wire::{Reply, Request};
struct Driver {
    child: Child,
    stream: TcpStream,
    seq: u64,
}
impl Driver {
    fn start(project: &Path, name: &str) -> Self {
        Self::launch(project, name, None)
    }
    fn launch(project: &Path, name: &str, marker: Option<&Path>) -> Self {
        let scratch = project.join(name);
        fs::create_dir_all(&scratch).unwrap();
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let mut child = Command::new(env!("CARGO_BIN_EXE_vis"))
            .arg("--rust-driver")
            .current_dir(project)
            .env(
                "VIS_RS_PORT",
                listener.local_addr().unwrap().port().to_string(),
            )
            .env("VIS_RS_SCRATCH", scratch)
            .env("VIS_RS_WARMED", marker.unwrap_or(Path::new("")))
            .env(
                "VIS_RS_DEADLINE",
                (std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_secs()
                    + 85)
                    .to_string(),
            )
            .env("CARGO_BUILD_JOBS", "2")
            .env("CARGO_INCREMENTAL", "0")
            .envs(std::env::var("VIS_BENCH_OPT_LEVEL").map(|v| ("CARGO_PROFILE_DEV_OPT_LEVEL", v)))
            .stdin(Stdio::piped())
            .spawn()
            .unwrap();
        let mut random = [0; 16];
        getrandom::fill(&mut random).unwrap();
        let token = u128::from_le_bytes(random);
        let secret = format!("{token:032x}");
        child
            .stdin
            .take()
            .unwrap()
            .write_all(secret.as_bytes())
            .unwrap();
        let (mut stream, _) = listener.accept().unwrap();
        stream
            .set_read_timeout(Some(Duration::from_secs(120)))
            .unwrap();
        let mut reply = [0; 32];
        stream.read_exact(&mut reply).unwrap();
        assert_eq!(reply, secret.as_bytes());
        Self {
            child,
            stream,
            seq: 0,
        }
    }
    fn call(&mut self, req: Request) -> Reply {
        self.seq += 1;
        req.send(&self.stream, self.seq).unwrap();
        let (id, reply) = Reply::read(&self.stream).unwrap();
        assert_eq!(id, self.seq);
        reply
    }
    fn eval(&mut self, code: &str) -> Reply {
        let start = Instant::now();
        let reply = self.call(Request::Eval(code.into()));
        eprintln!("{code}: {:?}", start.elapsed());
        reply
    }
}
impl Drop for Driver {
    fn drop(&mut self) {
        let _ = self.stream.shutdown(std::net::Shutdown::Both);
        let _ = self.child.wait();
    }
}
#[test]
fn preheat_reports_completion_without_a_request() {
    let project = std::env::temp_dir().join(format!("vis-rs-warm-{}", std::process::id()));
    fs::create_dir(&project).unwrap();
    let marker = project.join("warmed");
    let mut driver = Driver::launch(&project, "warm", Some(&marker));
    let start = Instant::now();
    while !marker.is_file() {
        assert!(start.elapsed() < Duration::from_secs(90));
        assert!(driver.child.try_wait().unwrap().is_none());
        std::thread::sleep(Duration::from_millis(50));
    }
    assert_eq!(driver.call(Request::Ping), Reply::default());
    drop(driver);
    fs::remove_dir_all(project).unwrap();
}

#[test]
fn same_project_different_agents() {
    let project = std::env::temp_dir().join(format!("vis-rs-test-{}", std::process::id()));
    fs::create_dir(&project).unwrap();
    let mut a = Driver::start(&project, "a");
    let mut b = Driver::start(&project, "b");
    let result = a.eval("let token = 41; let only_a = true;");
    assert!(result.error.is_empty(), "{result:?}");
    let result = b.eval("let token = 7;");
    assert!(result.error.is_empty(), "{result:?}");
    let answer = a.eval("token + 1");
    assert_eq!(answer.value, "42", "{answer:?}");
    assert!(!b.eval("only_a").error.is_empty());
    let output = a.eval(r#"println!("hello"); eprintln!("warning");"#);
    assert_eq!(output.out, "hello\n");
    assert_eq!(output.err, "warning\n");
    drop(a);
    assert_eq!(b.eval("token").value, "7");
    let start = Instant::now();
    for _ in 0..100 {
        assert_eq!(b.call(Request::Ping), Reply::default());
    }
    eprintln!("IPC ping mean: {:?}", start.elapsed() / 100);
    drop(b);
    fs::remove_dir_all(project).unwrap();
}

#[test]
#[ignore = "manual latency benchmark"]
fn latency() {
    let project = std::env::temp_dir().join(format!("vis-rs-bench-{}", std::process::id()));
    let start = Instant::now();
    let mut driver = Driver::start(&project, "bench");
    assert_eq!(driver.call(Request::Ping), Reply::default());
    eprintln!("startup: {:?}", start.elapsed());
    assert!(driver.eval("let x = 40;").error.is_empty());
    let mut elapsed = Vec::new();
    for i in 0..10 {
        let t = Instant::now();
        assert_eq!(driver.eval(&format!("x + {i}")).value, (40 + i).to_string());
        elapsed.push(t.elapsed());
    }
    elapsed.sort();
    eprintln!("warm median: {:?}", (elapsed[4] + elapsed[5]) / 2);
    drop(driver);
    fs::remove_dir_all(project).unwrap();
}

#[test]
#[ignore = "uses the local Cargo registry to measure reuse across two fresh drivers"]
fn cached_dependency() {
    let project = std::env::temp_dir().join(format!("vis-rs-dep-{}", std::process::id()));
    let mut hits = Vec::new();
    for name in ["first", "second"] {
        let mut driver = Driver::start(&project, name);
        assert_eq!(driver.call(Request::Ping), Reply::default());
        let answer = driver.eval(":dep memchr = \"2\"\nmemchr::memchr(97,b\"cat\")");
        assert_eq!(answer.value, "Some(1)", "{answer:?}");
        let stats = driver.eval(":cache");
        eprintln!("{name}: {}", stats.value);
        hits.push(
            stats
                .value
                .lines()
                .find_map(|s| s.strip_prefix("Hits: "))
                .unwrap()
                .parse::<u64>()
                .unwrap(),
        );
    }
    assert!(
        hits[1] > hits[0],
        "the second driver did not reuse the compiled dependency"
    );
    fs::remove_dir_all(project).unwrap();
}
