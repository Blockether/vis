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
        Self::launch(project, name, false)
    }
    fn launch(project: &Path, name: &str, preheat: bool) -> Self {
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
            .env("VIS_RS_PREHEAT", if preheat { "1" } else { "0" })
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
fn preheat_builds_the_worker_before_answering_ping() {
    let project = std::env::temp_dir().join(format!("vis-rs-warm-{}", std::process::id()));
    fs::create_dir(&project).unwrap();
    let mut driver = Driver::launch(&project, "warm", true);
    assert_eq!(driver.call(Request::Ping), Reply::default());
    let worker = project
        .join("warm")
        .join(format!("live-{}", driver.child.id()))
        .join(format!("worker{}", std::env::consts::EXE_SUFFIX));
    assert!(worker.is_file());
    assert_eq!(driver.eval("40 + 2").value, "42");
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
#[ignore = "manual benchmark of dependency builds within and across drivers"]
fn cached_dependency() {
    let project = std::env::temp_dir().join(format!("vis-rs-dep-{}", std::process::id()));
    let dep = project.join("probe");
    fs::create_dir_all(dep.join("src")).unwrap();
    fs::write(
        dep.join("Cargo.toml"),
        "[package]\nname='probe'\nversion='0.1.0'\nedition='2024'\n",
    )
    .unwrap();
    fs::write(dep.join("src/lib.rs"), "pub const ANSWER: u32 = 42;").unwrap();
    fs::write(
        dep.join("build.rs"),
        r#"use std::{fs::OpenOptions, io::Write};
fn main() {
    println!("cargo:rerun-if-changed=src/lib.rs");
    let mut builds = OpenOptions::new().append(true).create(true).open("../builds").unwrap();
    builds.write_all(b"x").unwrap();
}"#,
    )
    .unwrap();

    let count = || fs::metadata(project.join("builds")).unwrap().len();
    for name in ["first", "second"] {
        let mut driver = Driver::start(&project, name);
        assert_eq!(driver.call(Request::Ping), Reply::default());
        let load = |driver: &mut Driver| {
            let loaded = driver.eval(":dep probe = { path = 'probe' }");
            assert!(loaded.error.is_empty(), "{loaded:?}");
            let answer = driver.eval("probe::ANSWER");
            assert_eq!(answer.value, "42", "{answer:?}");
        };
        load(&mut driver);
        let builds = count();
        eprintln!("{name}: {builds} cumulative dependency builds");
        load(&mut driver);
        assert_eq!(count(), builds, "a repeated import rebuilt the dependency");
    }
    fs::remove_dir_all(project).unwrap();
}
