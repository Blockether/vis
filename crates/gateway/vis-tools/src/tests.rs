use super::*;
use base64::{Engine as _, engine::general_purpose::STANDARD};
use serde_json::Map;
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use vis_codec::lock::Lock;
use vis_testkit::{heap, load_fixture};

pub(crate) struct Ids(AtomicU64);
impl Default for Ids {
    fn default() -> Self {
        Self(AtomicU64::new(0))
    }
}
impl Random for Ids {
    fn fill(&self, bytes: &mut [u8]) -> bool {
        let n = self.0.load(Ordering::SeqCst) + 1;
        self.0.store(n, Ordering::SeqCst);
        bytes.fill(0);
        bytes[..8].copy_from_slice(&n.to_le_bytes());
        true
    }
}

pub(crate) struct TestPolicy;
impl Policy for TestPolicy {
    fn tool(&self, _: &Caller, _: &str) -> Result<(), Error> {
        Ok(())
    }
    fn path(&self, _: &Caller, _: Access, requested: &str) -> Result<PathGrant, Error> {
        let name = requested.strip_prefix("<root>/").unwrap_or(requested);
        Ok(PathGrant {
            path: format!("<root>/{name}"),
            display: requested.into(),
        })
    }
}

pub(crate) struct TestFile(pub Lock<Vec<u8>>, pub Option<Error>);
struct Edit<'a>(&'a TestFile, Vec<u8>);
impl Files for TestFile {
    fn read(&self, _: &Caller, _: &PathGrant, _: usize) -> Result<Vec<u8>, Error> {
        self.1
            .clone()
            .map_or_else(|| Ok(self.0.lock().clone()), Err)
    }
    fn open_edit(
        &self,
        caller: &Caller,
        file: &PathGrant,
        max: usize,
    ) -> Result<Box<dyn EditFile + '_>, Error> {
        Ok(Box::new(Edit(self, self.read(caller, file, max)?)))
    }
}
impl EditFile for Edit<'_> {
    fn bytes(&self) -> &[u8] {
        &self.1
    }
    fn commit(
        self: Box<Self>,
        _: &dyn Policy,
        _: &Caller,
        _: &PathGrant,
        replacement: &[u8],
    ) -> Result<(), Error> {
        self.0.0.replace(replacement.to_vec());
        Ok(())
    }
}

fn file(spec: &Value, error: Option<Error>) -> TestFile {
    let data = match spec["state"].as_str() {
        Some("large") => vec![b'a'; MAX_TEXT_BYTES + 1],
        _ => spec
            .get("text")
            .and_then(Value::as_str)
            .map(|s| s.as_bytes().to_vec())
            .or_else(|| spec["base64"].as_str().map(|s| STANDARD.decode(s).unwrap()))
            .unwrap_or_default(),
    };
    TestFile(Lock::new(data), error)
}

pub(crate) fn caller(id: &str) -> Caller {
    Caller {
        session: id.into(),
        namespace: Namespace(id.into()),
        call: Some(CallId("block".into())),
    }
}

pub(crate) fn args(args: Value, opts: Value) -> HostArguments {
    HostArguments {
        session: Some(Namespace("not-the-caller".into())),
        args: args.as_array().unwrap().clone(),
        kwargs: opts.as_object().cloned(),
        tool_args: None,
        call_display: None,
    }
}

pub(crate) fn call(
    tools: &mut Tools<'_>,
    caller: &Caller,
    name: &str,
    a: Value,
    opts: Value,
) -> Value {
    match tools.call(caller, name, args(a, opts)).expect("Known tool") {
        HostResult::Value { value } => value,
        other => panic!("{other:?}"),
    }
}

#[test]
fn edit_reports_only_this_write_and_sends_the_patch_even_when_quiet() {
    struct Log(Lock<Value>);
    impl Activity for Log {
        fn call(&self, _: &Caller, row: vis_contract::activity::Row) {
            self.0.replace(json!(row));
        }
    }
    let log = Log(Lock::default());
    let file = file(&json!({"text":"a\nb\nc\nd\nold\ne\nf\ng\nh\n"}), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_activity(&log);
    let caller = caller("session");
    let mut replace = |old: &str, new: &str, opts| {
        call(&mut tools, &caller, "edit", json!(["./x", old, new]), opts)
    };
    let summary = "./x | 2 +-\n@@ -2,7 +2,7 @@";
    assert_eq!(replace("old", "first", Value::Null)["value"], summary);
    let row = log.0.take();
    let patch = &row["evidence"][0];
    assert_eq!(patch["text"], row["resources"][0]["id"]);
    assert_eq!(patch["lines"][1], json!({"kind":"deletion","text":"old"}));
    assert_eq!(patch["lines"][2], json!({"kind":"addition","text":"first"}));
    let verbose = json!({"verbose":true});
    assert_eq!(
        replace("first", "second", verbose.clone())["value"],
        "--- a/x\n+++ b/x\n@@ -2,7 +2,7 @@\n b\n c\n d\n-first\n+second\n e\n f\n g\n"
    );
    log.0.take();
    assert_eq!(replace("second", "second", verbose)["value"], "No changes.");
    assert!(log.0.take().is_null());
    let many = "new\n".repeat(80);
    let result = replace("second\n", &many, json!({"verbose":true}));
    assert_eq!(
        result["value"].as_str().unwrap().matches("+new\n").count(),
        80
    );
    let row = log.0.take();
    let patch = &row["evidence"][0];
    assert_eq!(patch["additions"], 80);
    assert_eq!(patch["is_truncated"], true);
    assert_eq!(patch["lines"].as_array().unwrap().len(), 7);
}

#[test]
fn verbose_edit_preserves_wide_utf8_lines_and_crlf() {
    let file = file(&json!({"text":"lead\r\nx\n"}), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids);
    let wide = "é".repeat(401);
    let result = call(
        &mut tools,
        &caller("session"),
        "edit",
        json!(["x", "x", wide, true]),
        Value::Null,
    );
    assert_eq!(*file.0.lock(), format!("lead\r\n{wide}\n").as_bytes());
    assert_eq!(
        result["value"],
        format!("--- a/x\n+++ b/x\n@@ -1,2 +1,2 @@\n lead\r\n-x\n+{wide}\n")
    );
}

#[test]
fn show_ranks_the_granted_path_without_resolving_it_again() {
    struct Count(AtomicUsize);
    impl Policy for Count {
        fn tool(&self, _: &Caller, _: &str) -> Result<(), Error> {
            Ok(())
        }
        fn path(
            &self,
            caller: &Caller,
            access: Access,
            requested: &str,
        ) -> Result<PathGrant, Error> {
            self.0.fetch_add(1, Ordering::SeqCst);
            TestPolicy.path(caller, access, requested)
        }
    }
    let file = TestFile(Lock::new(b"ok".to_vec()), None);
    let ids = Ids::default();
    let policy = Count(AtomicUsize::new(0));
    let mut tools = Tools::new(&file, &policy, &ids).with_search(&Index, &TestClock);
    let result = call(
        &mut tools,
        &caller("reader"),
        "show",
        json!(["source"]),
        Value::Null,
    );
    assert_eq!(result["__vis_page__"]["text"], "source  1-1 of 1\n1│ ok");
    assert_eq!(policy.0.load(Ordering::SeqCst), 1);
}

#[test]
fn show_counts_the_unseen_tail_with_mixed_line_endings() {
    let ids = Ids::default();
    for source in [
        "",
        "\n",
        "a",
        "a\n",
        "a\n\nb",
        "ą\nb\nć\n",
        "a\r\nb\rc",
        "a\n\rb\r\n",
        "a\r\r",
    ] {
        let file = TestFile(Lock::new(source.as_bytes().to_vec()), None);
        let mut tools = Tools::new(&file, &TestPolicy, &ids);
        let rows: Vec<_> = crate::file::lines(source).map(|(_, row)| row).collect();
        for start in [1, 2, 4] {
            let result = call(
                &mut tools,
                &caller("reader"),
                "show",
                json!(["a", start]),
                json!({"limit":1}),
            );
            let region = if start <= rows.len() {
                format!("{start}-{start}")
            } else {
                "0 lines".into()
            };
            let body = rows
                .get(start - 1)
                .map(|row| format!("\n{start}│ {row}"))
                .unwrap_or_default();
            let page = &result["__vis_page__"];
            assert_eq!(
                page["text"],
                format!("a  {region} of {}{body}", rows.len()),
                "{source:?}"
            );
            assert_eq!(
                page["next_offset"],
                json!((start < rows.len()).then_some(start + 1))
            );
        }
    }
}

#[test]
fn file_verb_fixture() {
    let fixture = load_fixture("file-verbs");
    for case in fixture["cases"].as_array().unwrap() {
        let name = case["name"].as_str().unwrap();
        // These cases exercise Python object conversion before the wire call.
        if ["custom-", "path-conversion-before", "bad-path"]
            .iter()
            .any(|part| name.contains(part))
        {
            continue;
        }
        let expect = &case["expect"];
        // The file gives these errors. The verb makes the others itself.
        let given = expect["error_type"]
            .as_str()
            .and_then(FileErrorKind::from_wire);
        let error = given
            .filter(|kind| {
                matches!(
                    kind,
                    FileErrorKind::FileNotFoundError
                        | FileErrorKind::IsADirectoryError
                        | FileErrorKind::PermissionError
                )
            })
            .map(|kind| Error::file(kind, expect["message"].as_str().unwrap()));
        let file = file(&case["file"], error);
        let ids = Ids::default();
        let mut tools = Tools::new(&file, &TestPolicy, &ids);
        let caller = caller("session");
        let path = case.get("input_path").unwrap_or(&fixture["path"]);
        let request = &case["call"];
        let tool = request["tool"].as_str().unwrap();
        let (values, opts) = if tool == "show" {
            let opts: Map<_, _> = ["start", "end", "limit"]
                .into_iter()
                .filter_map(|k| request.get(k).map(|v| (k.into(), v.clone())))
                .collect();
            (json!([path]), json!(opts))
        } else {
            (json!([path, request["old"], request["new"]]), Value::Null)
        };
        let result = call(&mut tools, &caller, tool, values, opts);
        if !expect["error_type"].is_null() {
            assert_eq!(
                result["__vis_file_error__"],
                json!({"kind":expect["error_type"],"message":expect["message"]}),
                "{name}"
            );
        } else if tool == "show" {
            let p = &result["__vis_page__"];
            assert_eq!(p["text"], expect["text"], "{name}");
            assert_eq!(p["next_offset"], expect["next_offset"], "{name}");
            assert_eq!(p["data"]["footer"], expect["footer"], "{name}");
            if let Some(window) = expect.get("window") {
                assert_eq!(
                    &call(
                        &mut tools,
                        &caller,
                        "__vis_page_call__",
                        json!([p["all"]]),
                        Value::Null
                    ),
                    window,
                    "{name}"
                );
            }
        } else {
            assert_eq!(
                result,
                json!({"__vis_print__":null, "value":expect["preview"]}),
                "{name}"
            );
        }
        if let Some(expected_file) = expect.get("file") {
            assert_eq!(
                *file.0.lock(),
                super::tests::file(expected_file, None).0.into_inner(),
                "{name}"
            );
        }
    }
}

#[test]
fn replay_refreshes_state_and_checks_namespace_and_token() {
    let file = TestFile(Lock::new(b"a\nb\nc\n".to_vec()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids);
    let owner = caller("one");
    let first = call(
        &mut tools,
        &owner,
        "show",
        json!(["rows"]),
        json!({"limit":1}),
    );
    let next = &first["__vis_page__"]["next"];
    let other = Caller {
        namespace: Namespace("other".into()),
        ..owner.clone()
    };
    assert_eq!(
        call(
            &mut tools,
            &other,
            "__vis_page_call__",
            json!([next]),
            Value::Null
        )["__vis_file_error__"]["kind"],
        "ValueError"
    );
    let mut forged = next.clone();
    forged["replay"] = json!({});
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "__vis_page_call__",
            json!([forged]),
            Value::Null
        )["__vis_file_error__"]["kind"],
        "ValueError"
    );
    file.0.replace(b"a\nchanged\nc\n".to_vec());
    assert_eq!(
        call(
            &mut tools,
            &owner,
            "__vis_page_call__",
            json!([next]),
            Value::Null
        )["__vis_page__"]["text"],
        "rows  2-2 of 3\n2│ changed"
    );
}

pub(crate) struct TestClock;
impl Clock for TestClock {
    fn wall_ms(&self) -> u64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        0
    }
    fn sleep(&self, _: u64) -> vis_gateway_core::ports::BoxFuture<'_, ()> {
        Box::pin(async {})
    }
}
struct Index;
impl Search for Index {
    fn list(&self, _: &Caller, _: &PathGrant, _: &WalkOptions) -> Result<Listing, Error> {
        let entry = |name: &str| Entry {
            name: name.into(),
            path: format!("<root>/{name}"),
            size: 0,
            directory: false,
            children: None,
        };
        Ok(Listing {
            path: ".".into(),
            entries: vec![
                entry("row.txt"),
                Entry {
                    name: "src".into(),
                    path: "<root>/src".into(),
                    size: 0,
                    directory: true,
                    children: Some(vec![entry("lib.rs")]),
                },
            ],
        })
    }
    fn candidates(&self, _: &Caller, _: &[PathGrant], _: &GrepSpec) -> Result<Candidates, Error> {
        Ok(Candidates {
            content: vec![Candidate {
                path: "a.txt".into(),
                display: "a.txt".into(),
            }],
            names: (0..8)
                .map(|i| Candidate {
                    path: format!("n{i}.txt"),
                    display: format!("n{i}.txt"),
                })
                .collect(),
            ..Candidates::default()
        })
    }
}

#[test]
fn grep_pages_do_not_repeat_or_lose_matches() {
    let bytes = (0..60)
        .map(|i| format!("needle {i}\n"))
        .collect::<String>()
        .into_bytes();
    let file = TestFile(Lock::new(bytes), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let caller = caller("session");
    let page = call(
        &mut tools,
        &caller,
        "grep",
        json!([{"query": "needle", "context":0}]),
        Value::Null,
    );
    let first = &page["__vis_page__"];
    assert_eq!(first["next_offset"], 50);
    assert!(first["text"].as_str().unwrap().ends_with("50│ needle 49"));
    let second = call(
        &mut tools,
        &caller,
        "__vis_page_call__",
        json!([first["next"]]),
        Value::Null,
    );
    let page = &second["__vis_page__"];
    assert!(page["next_offset"].is_null());
    assert!(page["text"].as_str().unwrap().contains("51│ needle 50"));
    assert!(!page["text"].as_str().unwrap().contains("50│ needle 49"));
    assert!(page["text"].as_str().unwrap().ends_with("60│ needle 59"));
}

/// Ten files with three matches each. Each read of a file takes `ms`.
#[derive(Default)]
struct Slow {
    ms: u64,
    lists: AtomicU64,
    reads: AtomicU64,
}
impl Files for Slow {
    fn read(&self, _: &Caller, _: &PathGrant, _: usize) -> Result<Vec<u8>, Error> {
        self.reads.fetch_add(1, Ordering::SeqCst);
        Ok(b"needle\n".repeat(3))
    }
    fn open_edit(
        &self,
        _: &Caller,
        _: &PathGrant,
        _: usize,
    ) -> Result<Box<dyn EditFile + '_>, Error> {
        Err(Error::tool("No edit."))
    }
}
impl Clock for Slow {
    fn wall_ms(&self) -> u64 {
        0
    }
    fn monotonic_ms(&self) -> u64 {
        self.reads.load(Ordering::SeqCst) * self.ms
    }
    fn sleep(&self, _: u64) -> vis_gateway_core::ports::BoxFuture<'_, ()> {
        Box::pin(async {})
    }
}
impl Search for Slow {
    fn list(&self, _: &Caller, _: &PathGrant, _: &WalkOptions) -> Result<Listing, Error> {
        Err(Error::tool("No list."))
    }
    fn candidates(&self, _: &Caller, _: &[PathGrant], _: &GrepSpec) -> Result<Candidates, Error> {
        self.lists.fetch_add(1, Ordering::SeqCst);
        let name = |i| format!("{i}.txt");
        let file = |i| Candidate {
            path: name(i),
            display: name(i),
        };
        Ok(Candidates {
            content: (0..10).map(file).collect(),
            ..Candidates::default()
        })
    }
}

/// The answer of one call, and the heap that the call needed.
fn measured(tools: &mut Tools<'_>, name: &str, a: Value, opts: Value) -> (Value, heap::Used) {
    let request = args(a, opts);
    let (answer, used) = heap::used(|| tools.call(&caller("session"), name, request));
    match answer.expect("Known tool") {
        HostResult::Value { value } => (value, used),
        other => panic!("{other:?}"),
    }
}

#[test]
fn grep_without_case_does_not_copy_each_line() {
    let ids = Ids::default();
    let requests = |count: usize| {
        let mut text = "a plain row\n".repeat(count);
        text.push_str("the NEEDLE\n");
        let file = TestFile(Lock::new(text.into_bytes()), None);
        let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
        let spec = json!([{"query": "needle", "is_literal": true}]);
        let (page, used) = measured(&mut tools, "grep", spec, Value::Null);
        let text = page["__vis_page__"]["text"].as_str().unwrap();
        assert!(text.ends_with(&format!("\n{}│ the NEEDLE", count + 1)));
        used.requests
    };
    let (few, many) = (requests(10), requests(10_000));
    assert!(many <= few + 30, "{few} -> {many}");
}

#[test]
fn grep_with_many_pages_searches_once() {
    let host = Slow::default();
    let ids = Ids::default();
    let mut tools = Tools::new(&host, &TestPolicy, &ids).with_search(&host, &host);
    let caller = caller("session");
    let work = || {
        (
            host.lists.swap(0, Ordering::SeqCst),
            host.reads.swap(0, Ordering::SeqCst),
        )
    };
    let mut grep = |options: Value| {
        let spec = json!([{"query": "needle", "limit": 2}]);
        call(&mut tools, &caller, "grep", spec, options)
    };
    let text = grep(json!({"max_pages": null}));
    let text = text.as_str().unwrap();
    assert_eq!(text.matches("needle\n").count() + 1, 30, "{text}");
    assert_eq!(text.matches("grep 'needle'").count(), 15, "{text}");
    assert_eq!(work(), (1, 10));
    let few = grep(json!({"max_pages": 2}));
    assert!(few.as_str().unwrap().contains("stopped after 2 pages"));
    assert_eq!(work(), (1, 10));
    let mut request = grep(Value::Null)["__vis_page__"]["next"].clone();
    assert_eq!(work(), (1, 10));
    request["door"] = json!("page_pages");
    request["max_pages"] = json!(15);
    let pages = call(
        &mut tools,
        &caller,
        "__vis_page_call__",
        json!([request]),
        Value::Null,
    );
    assert_eq!(pages.as_array().unwrap().len(), 14);
    assert_eq!(work(), (1, 10));
    let pages = pages.as_array().unwrap().iter();
    let mut texts = pages.map(|page| page["__vis_page__"]["text"].as_str().unwrap());
    assert!(texts.all(|page| text.contains(page)));
}

#[test]
fn each_grep_page_has_its_own_time() {
    // The time of a page is over with the fourth file.
    let host = Slow {
        ms: 5_000,
        ..Slow::default()
    };
    let ids = Ids::default();
    let mut tools = Tools::new(&host, &TestPolicy, &ids).with_search(&host, &host);
    let mut grep = |limit: u64| {
        let spec = json!([{"query": "needle", "limit": limit}]);
        let options = json!({"max_pages": null});
        let text = call(&mut tools, &caller("session"), "grep", spec, options);
        text.as_str().unwrap().to_owned()
    };
    let text = grep(3);
    assert!(text.starts_with("grep 'needle'  3 hits · 1 of ~4 files  capped by limit"));
    assert!(text.ends_with("\n9.txt  (3)\n1│ needle\n2│ needle\n3│ needle"));
    let text = grep(100);
    assert!(
        text.starts_with("grep 'needle'  9 hits · 3 files  stopped at the scan budget"),
        "{text}"
    );
}

#[test]
fn a_later_grep_page_reads_the_file_again() {
    let file = TestFile(Lock::new(b"needle 1\nneedle 2\nneedle 3\n".to_vec()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let caller = caller("session");
    let spec = json!([{"query": "needle", "limit": 2}]);
    let first = call(&mut tools, &caller, "grep", spec, Value::Null);
    let next = json!([first["__vis_page__"]["next"]]);
    // The offset counts matches, so a new match before it shows a line again.
    file.0
        .replace(b"needle 0\nneedle 1\nneedle 2\nneedle 3\n".to_vec());
    let page = call(&mut tools, &caller, "__vis_page_call__", next, Value::Null);
    assert_eq!(
        page["__vis_page__"]["text"],
        "grep 'needle'  2 hits · 1 file  from offset 2\na.txt  (2)\n3│ needle 2\n4│ needle 3"
    );
}

#[test]
fn grep_defaults_to_hits_and_accepts_explicit_context() {
    let file = TestFile(Lock::new(b"before\nneedle\nafter\n".to_vec()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    for (spec, shown) in [
        (json!({"query":"needle"}), false),
        (json!({"query":"needle","context":1}), true),
    ] {
        let page = call(
            &mut tools,
            &caller("session"),
            "grep",
            json!([spec]),
            Value::Null,
        );
        let text = page["__vis_page__"]["text"].as_str().unwrap();
        assert!(text.contains("needle"));
        assert_eq!(text.contains("before"), shown);
        assert_eq!(text.contains("after"), shown);
    }
}

#[test]
fn grep_keeps_literal_smart_case_and_unicode_regex_classes() {
    let file = TestFile(
        Lock::new(
            "Key\nKEY\nkeymap\nſum\nsum\na+b\nαβ\nΣ\nς\nσ\n"
                .as_bytes()
                .to_vec(),
        ),
        None,
    );
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let caller = caller("session");
    for (query, literal, expected) in [
        ("key", true, vec!["Key", "KEY", "keymap"]),
        ("Key", true, vec!["Key"]),
        ("a+b", true, vec!["a+b"]),
        ("a+b", false, Vec::new()),
        (r"^\p{L}{2}$", false, vec!["αβ"]),
        (r"^\p{Age=1.1}{2}$", false, vec!["αβ"]),
        (r"^\p{Script_Extensions=Greek}{2}$", false, vec!["αβ"]),
        (r"^\p{Word_Break=ALetter}{2}$", false, vec!["αβ"]),
        (r"^\p{Alphabetic}{2}$", false, vec!["αβ"]),
        (r"(?i)^σ$", false, vec!["Σ", "ς", "σ"]),
    ] {
        let page = call(
            &mut tools,
            &caller,
            "grep",
            json!([{"query": query, "is_literal": literal, "context": 0}]),
            Value::Null,
        );
        let text = page["__vis_page__"]["text"].as_str().unwrap();
        let rows: Vec<_> = text
            .lines()
            .filter_map(|row| row.split_once("│ ").map(|(_, hit)| hit))
            .collect();
        assert_eq!(rows, expected, "{query}: {text}");
    }
}

#[test]
fn grep_shows_few_file_names_only_without_line_hits() {
    let file = TestFile(Lock::new(b"needle\n".to_vec()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let caller = caller("session");
    let mut text = |query: &str| {
        let page = call(
            &mut tools,
            &caller,
            "grep",
            json!([{"query": query}]),
            Value::Null,
        );
        page["__vis_page__"]["text"].as_str().unwrap().to_owned()
    };
    let names = |text: &str| text.lines().filter(|row| row.starts_with("~ ")).count();
    let missing = text("haystack");
    assert!(missing.contains("No line matches"), "{missing}");
    assert_eq!(names(&missing), 5, "{missing}");
    assert_eq!(names(&text("needle")), 0);
    assert_eq!(names(&text(r"hay\w+")), 0);
}

#[test]
fn grep_cuts_a_long_line_around_its_match() {
    // The lowercase of `İ` is one byte longer, so the match is at another byte there.
    let long = format!("{}Needle{}", "İ".repeat(3_000), "ż".repeat(3_000));
    let short = "ż".repeat(1_000);
    let bytes = format!("{short}\n{long}\n{long}").into_bytes();
    let file = TestFile(Lock::new(bytes), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    for (query, literal) in [("needle", true), ("Needle", true), ("n[e]{2}dle", false)] {
        let page = call(
            &mut tools,
            &caller("session"),
            "grep",
            json!([{"query": query, "is_literal": literal, "limit": 1, "before": 1, "after": 1}]),
            Value::Null,
        );
        let text = page["__vis_page__"]["text"].as_str().unwrap();
        let rows: Vec<_> = text
            .lines()
            .filter_map(|row| row.split_once("│ "))
            .collect();
        assert_eq!(rows[0], ("1", short.as_str()));
        for (_, row) in &rows[1..] {
            assert!(row.contains("İNeedleż"), "{query}: {row}");
            assert!(row.ends_with(" … [line cut: bytes 5500-7500 of 12006]"));
            assert_eq!(
                row.len(),
                2_000 + " … [line cut: bytes 5500-7500 of 12006]".len()
            );
        }
        assert_eq!(rows.len(), 3);
    }
}

#[test]
fn grep_names_a_file_that_it_cannot_read() {
    let file = TestFile(Lock::new(Vec::new()), Some(Error::tool("No access.")));
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let spec = json!([{"query": "needle"}]);
    let page = call(&mut tools, &caller("session"), "grep", spec, Value::Null);
    let text = page["__vis_page__"]["text"].as_str().unwrap();
    assert!(
        text.ends_with("\nnot searched: a.txt (not readable)"),
        "{text}"
    );
}

#[test]
fn grep_refuses_is_regex_and_names_is_literal() {
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let result = tools.call(
        &caller("session"),
        "grep",
        args(json!([{"query": "x", "is_regex": true}]), Value::Null),
    );
    assert!(format!("{result:?}").contains("is_literal"), "{result:?}");
}

#[test]
fn grep_doc_names_every_key_that_the_search_reads() {
    let source = include_str!("search.rs");
    let doc = vis_guest::runtime::services::GREP_DOC;
    let named = |key: &str| {
        doc.split(|c: char| !c.is_alphanumeric() && c != '_')
            .any(|word| word == key)
    };
    for key in [
        "query",
        "paths",
        "include",
        "exclude",
        "is_literal",
        "is_files_only",
        "context",
        "before",
        "after",
        "limit",
        "offset",
        "is_hidden",
        "is_ignored",
        "max_pages",
    ] {
        assert!(
            source.contains(&format!(" {key}: Option<Value>,")),
            "{key} is no longer read"
        );
        assert!(named(key), "doc(\"grep\") does not name {key}");
    }
}

#[test]
fn grep_reads_the_first_spelling_that_is_there() {
    let file = TestFile(Lock::new(b"needle\n".to_vec()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let mut grep = |spec: Value| {
        let page = call(
            &mut tools,
            &caller("session"),
            "grep",
            json!([spec]),
            Value::Null,
        );
        page["__vis_page__"]["text"].as_str().unwrap().to_owned()
    };
    assert!(grep(json!({"pattern":"needle"})).starts_with("grep 'needle'  1 hit"));
    assert!(grep(json!({"pattern":"x","any":"needle"})).starts_with("grep 'needle'  1 hit"));
    // A null is there too, so the search has no query. A count in the spec asks for no pages.
    let listed = grep(json!({"query":null,"any":"needle","max_pages":2}));
    assert!(
        listed.starts_with("grep '' — file listing  8 files"),
        "{listed}"
    );
}

#[test]
fn show_keeps_its_options_on_the_next_page() {
    let file = TestFile(Lock::new(b"a\nb\nc\n".to_vec()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids);
    let mut run = |name: &str, args, options| {
        let reply = call(&mut tools, &caller("reader"), name, args, options);
        (
            reply["__vis_page__"]["next"].clone(),
            reply["__vis_page__"]["text"].clone(),
        )
    };
    // An option wins over the same argument by its place.
    let options = json!({"start":1,"limit":1,"display":"shown"});
    let (next, text) = run("show", json!(["rows", 3]), options);
    assert_eq!(text, "shown  1-1 of 3\n1│ a");
    let (_, text) = run("__vis_page_call__", json!([next]), Value::Null);
    assert_eq!(text, "shown  2-2 of 3\n2│ b");
}

/// A folder with the names, given once.
struct Folder(Lock<Vec<Entry>>);
impl Folder {
    fn new(names: impl Iterator<Item = String>) -> Self {
        let entry = |name: String| Entry {
            path: format!("<root>/{name}"),
            name,
            size: 0,
            directory: false,
            children: None,
        };
        Self(Lock::new(names.map(entry).collect()))
    }
}
impl Search for Folder {
    fn list(&self, _: &Caller, _: &PathGrant, _: &WalkOptions) -> Result<Listing, Error> {
        Ok(Listing {
            path: "<root>".into(),
            entries: self.0.take(),
        })
    }
    fn candidates(&self, _: &Caller, _: &[PathGrant], _: &GrepSpec) -> Result<Candidates, Error> {
        Ok(Candidates::default())
    }
}

#[test]
fn ls_needs_heap_only_for_the_policy_and_the_rows_that_it_shows() {
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let folder = Folder::new((0..10_000).map(|i| format!("file{i:05}.txt")));
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&folder, &TestClock);
    let who = caller("session");
    let check = || TestPolicy.path(&who, Access::Read, "<root>/file00000.txt");
    let (_, check) = heap::used(check);
    let (page, used) = measured(&mut tools, "ls", json!(["."]), Value::Null);
    let text = page["__vis_page__"]["text"].as_str().unwrap();
    assert!(text.contains("  0d 10000f  1-250 of 10000\nfile00000.txt  file00001.txt  "));
    assert!(text.ends_with("  file00249.txt  +9750 more (9750 .txt)"));
    let limit = 10_000 * check.requests + 200;
    assert!(used.requests <= limit, "{used:?}, limit {limit}");
}

#[test]
fn ls_leaves_out_an_entry_that_leads_to_another_place() {
    /// The entry `moved` became a link after the listing.
    struct Moved;
    impl Policy for Moved {
        fn tool(&self, _: &Caller, _: &str) -> Result<(), Error> {
            Ok(())
        }
        fn path(&self, who: &Caller, access: Access, path: &str) -> Result<PathGrant, Error> {
            let is_moved = path == "<root>/moved";
            TestPolicy.path(who, access, if is_moved { "other" } else { path })
        }
    }
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let folder = Folder::new(["here", "moved"].into_iter().map(str::to_owned));
    let mut tools = Tools::new(&file, &Moved, &ids).with_search(&folder, &TestClock);
    let paths = json!({"as_paths": true});
    let names = call(&mut tools, &caller("session"), "ls", json!(["src"]), paths);
    assert_eq!(names, json!(["src/here"]));
}

#[test]
fn ls_tells_a_null_from_an_absent_option() {
    struct Asked(Lock<Vec<(usize, bool)>>);
    impl Search for Asked {
        fn list(&self, _: &Caller, _: &PathGrant, walk: &WalkOptions) -> Result<Listing, Error> {
            self.0.lock().push((walk.depth, walk.hidden));
            Ok(Listing {
                path: ".".into(),
                entries: Vec::new(),
            })
        }
        fn candidates(
            &self,
            _: &Caller,
            _: &[PathGrant],
            _: &GrepSpec,
        ) -> Result<Candidates, Error> {
            Ok(Candidates::default())
        }
    }
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let asked = Asked(Lock::new(Vec::new()));
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&asked, &TestClock);
    let mut ls = |paths: Value, options: Value| {
        let reply = tools.call(&caller("session"), "ls", args(json!([paths]), options));
        match reply.unwrap() {
            HostResult::Error { error, .. } => error,
            HostResult::Value { .. } => String::new(),
        }
    };
    // `hidden` wins, but not with a null. A path has its own options over those of the call.
    let paths = json!([".", {"path":"a","hidden":true}, {"path":"b","depth":3}]);
    assert_eq!(ls(paths, json!({"is_hidden":true,"hidden":false})), "");
    assert_eq!(ls(json!("."), json!({"is_hidden":true,"hidden":null})), "");
    assert_eq!(
        asked.0.take(),
        [(1, false), (1, true), (3, false), (1, true)]
    );
    for (options, message) in [
        (json!({"is_hidden":null}), "ls: is_hidden must be a boolean"),
        (
            json!({"depth":null}),
            "ls: depth must be a non-negative integer",
        ),
        (
            json!({"offset":null}),
            "ls: offset must be an int >= 0, got None",
        ),
        (json!({"limit":null}), ""),
    ] {
        assert_eq!(ls(json!("."), options.clone()), message, "{options}");
    }
}

#[test]
fn ls_reopens_parent_on_next_page_and_preserves_input_root_for_paths() {
    let file = TestFile(Lock::new(Vec::new()), None);
    let ids = Ids::default();
    let mut tools = Tools::new(&file, &TestPolicy, &ids).with_search(&Index, &TestClock);
    let caller = caller("session");
    let page = call(
        &mut tools,
        &caller,
        "ls",
        json!(["."]),
        json!({"limit":2,"depth":2}),
    );
    let first = &page["__vis_page__"];
    assert_eq!(first["next_offset"], 2);
    assert_eq!(first["text"], ".  1d 1f  1-2 of 3\nsrc/ 1  row.txt");
    let second = call(
        &mut tools,
        &caller,
        "__vis_page_call__",
        json!([first["next"]]),
        Value::Null,
    );
    assert_eq!(
        second["__vis_page__"]["text"],
        ".  1d 1f  3-3 of 3\nsrc/\n  lib.rs"
    );
    let paths = call(
        &mut tools,
        &caller,
        "ls",
        json!(["/cwd"]),
        json!({"as_paths":true,"pattern":"*.rs"}),
    );
    assert_eq!(paths, json!(["/cwd/src/", "/cwd/src/lib.rs"]));
}
