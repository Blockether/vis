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
    expect(&mut e, "let add=|n:i32| n+1;", "");
    assert!(
        run(&mut e, "panic!(\"simulated\");")
            .error
            .contains("panic")
    );
    expect(&mut e, "add(41)", "42");
    expect(&mut e, "(secret.0,calls)", "(42, 1)");
    expect(&mut e, "let calls=calls.to_string(); calls.len()", "1");
    expect(&mut e, "calls.as_str()", "\"1\"");
}

#[test]
fn anonymous_closures_keep_captured_state_and_call_traits() {
    let mut e = engine();
    expect(&mut e, "let add = |x:i32| x+1;", "");
    expect(&mut e, "add(41)", "42");
    expect(&mut e, "let mut n=40; let mut inc=move || {n+=1; n};", "");
    expect(&mut e, "inc()", "41");
    expect(&mut e, "inc()", "42");
    expect(
        &mut e,
        "let s=String::from(\"owned\");let take=move ||s;",
        "",
    );
    expect(&mut e, "take()", "\"owned\"");
    assert!(run(&mut e, "take()").error.contains("E0425"));
    expect(&mut e, "let sum=|(a,b):(i32,i32), c:i32| a+b+c;", "");
    expect(&mut e, "sum((10,20),12)", "42");
}

#[test]
fn consuming_a_closure_in_its_first_cell_does_not_save_it() {
    let mut e = engine();
    expect(
        &mut e,
        "let text=String::from(\"abc\");let once=move || text;once()",
        "\"abc\"",
    );
    assert!(run(&mut e, "once()").error.contains("E0425"));
    expect(&mut e, "let offset=40;let add=move |n:i32|offset+n;", "");
    expect(&mut e, "add(2)", "42");
}

#[test]
fn closures_capture_once_and_survive_failed_cells() {
    let mut e = engine();
    expect(
        &mut e,
        "let mut values=vec![42,41];let mut pop=move ||values.pop();",
        "",
    );
    expect(&mut e, "pop()", "Some(41)");
    assert!(run(&mut e, "pop(123)").error.contains("E0057"));
    expect(&mut e, "pop()", "Some(42)");
    expect(&mut e, "pop()", "None");
    expect(&mut e, "let inc=|n|n+1;inc(1)", "2");
    expect(&mut e, "6*7", "42");
    expect(&mut e, "inc(41)", "42");
}

#[test]
fn diagnostics_point_into_the_submitted_cell() {
    let mut e = engine();
    expect(&mut e, "let saved=42;", "");
    let err = run(&mut e, "let a=1;\nlet b: i32 = \"no\";\na+b").error;
    assert!(
        err.contains("E0308")
            && err.contains("line 2, column 14")
            && err.contains("let b: i32")
            && !err.contains("cell.rs"),
        "{err}"
    );
    let err = run(&mut e, "let z = 3;\n  z + missing").error;
    assert!(
        err.contains("line 2, column 7") && err.contains("missing"),
        "{err}"
    );
    let err = run(&mut e, "let z=1;\n panic!(\"bad input\");").error;
    assert!(
        err.contains("line 2, column 2") && err.contains("bad input"),
        "{err}"
    );
    expect(&mut e, "saved", "42");
}

#[test]
fn repeating_a_cell_runs_it_again_without_growing_the_session() {
    let mut e = engine();
    expect(&mut e, "let mut x=0;", "");
    for n in 1..=4 {
        expect(&mut e, "x+=1;x", &n.to_string());
    }
    assert_eq!(e.history.matches("x+=").count(), 0);
    assert!(!e.dir.join("reply-1").exists());
}

#[test]
fn data_exploration_and_shadowing() {
    let mut e = engine();
    expect(
        &mut e,
        r#"
        use std::{rc::Rc, cell::RefCell};
        let records = Rc::new(RefCell::new(vec![("a",2),("b",3),("a",4)]));
        let alias = records.clone();
        let mut totals = std::collections::BTreeMap::new();
        for &(name, n) in alias.borrow().iter() { *totals.entry(name).or_insert(0) += n; };
        let [first, _, third] = [2,3,4];
        let (head, ..) = (first, third);
        let label = format!("{}:{}", head, third);
        (records.borrow().len(), totals["a"], label.as_str())
    "#,
        r#"(3, 6, "2:4")"#,
    );
    expect(
        &mut e,
        r#"
        alias.borrow_mut().push(("c", 1));
        let label = label.len();
        let parsed = "21".parse::<i32>()?;
        let data = [Some(parsed), None, Some(parsed)];
        let r#type = data.into_iter().flatten().sum::<i32>();
        (records.borrow().len(),label,r#type)
    "#,
        "(4, 3, 42)",
    );
    expect(&mut e, "(label,r#type)", "(3, 42)");
    assert!(
        run(&mut e, "use no_such_crate::Thing;")
            .error
            .contains("E0432")
    );
    expect(&mut e, "totals.len()", "2");
}

#[test]
fn a_panic_in_an_earlier_function_keeps_its_own_location() {
    let mut e = engine();
    expect(&mut e, "fn fail() {\n    panic!(\"in helper\");\n}", "");
    let err = run(&mut e, "fail();").error;
    assert!(
        err.contains("line 2, column 5") && err.contains("in helper"),
        "{err}"
    );
}

#[test]
fn reset_reclaims_modules_and_introspection_never_executes_code() {
    let mut e = engine();
    expect(&mut e, "let mut total=40;", "");
    expect(&mut e, ":vars", "total: i32");
    expect(&mut e, "total+=1;total", "41");
    expect(&mut e, ":clear", "");
    assert!(e.dir.read_dir().unwrap().all(|entry| {
        !entry
            .unwrap()
            .file_name()
            .to_string_lossy()
            .contains("cell_")
    }));
    expect(&mut e, ":vars", "");
}

#[test]
fn many_type_errors_in_one_compiler_pass() {
    let mut e = engine();
    let code = (0..24)
        .map(|i| format!("let bad_{i}: u32 = false;\n"))
        .collect::<String>();
    let error = run(&mut e, &code).error;
    for line in 1..=24 {
        assert!(error.contains(&format!("line {line}, column ")), "{error}");
    }
}

#[test]
fn varying_operands_share_code_and_keep_integer_checks() {
    let mut e = engine();
    expect(&mut e, "let mut n=0i64;", "");
    for i in 1..=4 {
        expect(&mut e, &format!("n+=1; n + {i}"), &(i * 2).to_string());
    }
    assert_eq!(e.compiled.len(), 1);
    expect(&mut e, "let small=2u8;", "");
    assert!(run(&mut e, "small + 300").error.contains("out of range"));
    expect(&mut e, "small + 3", "5");
}

#[test]
fn renamed_fields_and_partial_moves_survive() {
    let mut e = engine();
    expect(&mut e, "struct Pair { left: String, right: String }", "");
    expect(
        &mut e,
        r#"let pair=Pair{left:"left".into(), right:"right".into()};"#,
        "",
    );
    expect(&mut e, "let Pair { left: mut label, right } = pair;", "");
    expect(
        &mut e,
        "label.push('!'); (label, right)",
        r#"("left!", "right")"#,
    );
    assert!(run(&mut e, "right").error.contains("E0425"));
}
