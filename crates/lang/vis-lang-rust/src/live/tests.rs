//! Compile real cells. Each test owns its compiler directory and process.
use super::{Engine, Reply};
use std::sync::atomic::AtomicU64;

fn engine() -> Engine {
    let mut random = [0; 16];
    getrandom::fill(&mut random).unwrap();
    let dir = std::env::temp_dir().join(format!("vis-live-{}", u128::from_le_bytes(random)));
    std::fs::create_dir(&dir).unwrap();
    let mut engine = Engine::default();
    engine.dir = dir;
    engine
}

fn run(engine: &mut Engine, code: &str) -> Reply {
    engine.eval(code, &AtomicU64::new(0), 1).unwrap()
}

fn expect(engine: &mut Engine, code: &str, value: &str) {
    let reply = run(engine, code);
    assert!(reply.error.is_empty(), "{code}: {}", reply.error);
    assert_eq!(reply.value, value, "{code}");
}

#[test]
fn separate_processes_keep_independent_state_and_drop_handles() {
    let mut a = engine();
    let mut b = engine();
    let pid = run(&mut a, "std::process::id()").value;
    assert!(!pid.is_empty());
    assert_ne!(pid, run(&mut b, "std::process::id()").value);
    expect(&mut a, "let data=String::from(\"one\");", "");
    expect(&mut b, "let data=String::from(\"seven\");", "");
    expect(&mut a, "let moved=data; moved.len()", "3");
    assert!(run(&mut a, "data.len()").error.contains("E0425"));
    expect(&mut a, "std::process::id()", &pid);
    drop(a);
    expect(&mut b, "data.len()", "5");
    expect(&mut b, ":clear", "");
    assert!(run(&mut b, "data.len()").error.contains("E0425"));
}

#[test]
fn iterator_generic_and_dynamic_dispatch_across_cells() {
    let mut e = engine();
    expect(
        &mut e,
        "fn sum<const N: usize>(a:[i32;N])->i32{a.into_iter().sum()}",
        "",
    );
    expect(&mut e, "let (base, mut nums)=(36, vec![1,2]);", "");
    expect(
        &mut e,
        "nums.push(3); let total=sum([base,nums.iter().sum()]);total",
        "42",
    );
    expect(
        &mut e,
        "let f: Box<dyn Fn(i32)->i32> = Box::new(move |x| total+x);",
        "",
    );
    expect(
        &mut e,
        "(0..3).map(|x| f(x)).collect::<Vec<_>>()",
        "[42, 43, 44]",
    );
    assert!(run(&mut e, "let bad: u8 = false;").error.contains("E0308"));
    expect(&mut e, "f(0)", "42");
}

#[test]
fn handles_survive_unlink_and_are_not_reopened() {
    let mut e = engine();
    let path = e.dir.join("payload");
    std::fs::write(&path, "abcdef").unwrap();
    expect(
        &mut e,
        &format!("let mut file=std::fs::File::open({path:?})?;"),
        "",
    );
    expect(
        &mut e,
        "let mut buf=[0;2];std::io::Read::read_exact(&mut file,&mut buf)?;buf",
        "[97, 98]",
    );
    std::fs::remove_file(&path).unwrap();
    std::fs::write(path, "123456").unwrap();
    expect(
        &mut e,
        "std::io::Read::read_exact(&mut file,&mut buf)?;buf",
        "[99, 100]",
    );
}

#[test]
fn cargo_path_dependency_and_shared_mutation() {
    let mut e = engine();
    let dir = e.dir.join("fixture");
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(
        dir.join("Cargo.toml"),
        "[package]\nname='fixture'\nversion='0.1.0'\nedition='2024'",
    )
    .unwrap();
    std::fs::write(dir.join("src/lib.rs"), "pub struct Counter(pub i32);").unwrap();
    expect(
        &mut e,
        &format!(":dep fixture = {{ path = {dir:?} }}\n()"),
        "",
    );
    expect(
        &mut e,
        "let a=std::sync::Arc::new(std::sync::Mutex::new(fixture::Counter(40)));",
        "",
    );
    expect(
        &mut e,
        "let b=a.clone(); std::thread::spawn(move || b.lock().unwrap().0+=2).join().unwrap();",
        "",
    );
    expect(&mut e, "a.lock().unwrap().0", "42");
}

#[test]
fn errors_do_not_poison_later_cells_or_repeat_side_effects() {
    let mut e = engine();
    expect(&mut e, "struct Secret(u32);", "");
    expect(&mut e, "let secret=Secret(42);", "");
    expect(&mut e, "let mut calls=0; calls+=1;", "");
    assert!(
        run(&mut e, "let add=|n:i32| n+1;")
            .error
            .contains("closure")
    );
    assert!(
        run(&mut e, "panic!(\"simulated\");")
            .error
            .contains("panic")
    );
    expect(&mut e, "(secret.0,calls)", "(42, 1)");
    expect(&mut e, "let calls=calls.to_string(); calls.len()", "1");
    expect(&mut e, "calls.as_str()", "\"1\"");
}
