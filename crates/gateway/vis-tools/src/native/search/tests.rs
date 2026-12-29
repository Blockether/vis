use super::NativeSearch;
use crate::{
    Access, Caller, Error, PathGrant, Policy, Tools,
    native::NativeFiles,
    tests::{Ids, TestClock, call, caller},
};
use serde_json::{Value, json};
use std::{
    fs,
    path::{Path, PathBuf},
};

const MB: usize = 1024 * 1024;

/// A project folder that a test may read. It goes away with the value.
struct Project(PathBuf);

impl Project {
    fn new(name: &str) -> Self {
        let folder = format!("vis-grep-{name}-{}", std::process::id());
        let root = std::env::temp_dir().canonicalize().unwrap().join(folder);
        fs::create_dir(&root).unwrap();
        Self(root)
    }

    fn write(&self, name: &str, bytes: impl AsRef<[u8]>) {
        fs::write(self.0.join(name), bytes).unwrap();
    }

    /// The text of a `grep` answer.
    fn grep(&self, spec: Value) -> String {
        let ids = Ids::default();
        let files = NativeFiles::new(self, &ids);
        let search =
            NativeSearch::new(self.0.clone(), self, &files, &TestClock).with_global_excludes(None);
        let mut tools = Tools::new(&files, self, &ids).with_search(&search, &TestClock);
        let page = call(
            &mut tools,
            &caller("search"),
            "grep",
            json!([spec]),
            Value::Null,
        );
        page["__vis_page__"]["text"].as_str().unwrap().to_owned()
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

impl Policy for Project {
    fn tool(&self, _: &Caller, _: &str) -> Result<(), Error> {
        Ok(())
    }
    fn path(&self, _: &Caller, _: Access, requested: &str) -> Result<PathGrant, Error> {
        let full = if requested == "." {
            self.0.clone()
        } else {
            self.0.join(Path::new(requested))
        };
        Ok(PathGrant {
            path: full.to_str().unwrap().into(),
            display: requested.into(),
        })
    }
}

// Bug: a minified file of 5 MB with the text gave "0 hits · 0 files".
#[test]
fn a_match_in_a_line_of_megabytes_is_shown_and_the_line_is_cut() {
    let project = Project::new("line");
    let half = "function a(b){return b+1};".repeat(100_000);
    project.write("lib.min.js", format!("{half}Needle=1;{half}\n"));
    for spec in [
        json!({"query": "needle=1"}),
        json!({"query": "needle=1", "paths": ["lib.min.js"]}),
        json!({"query": "NEEDLE=1|Needle=\\d"}),
        json!({"query": ["Needle=1", "other"], "is_literal": true}),
    ] {
        let text = project.grep(spec.clone());
        assert!(
            text.contains("1 hit · 1 file\n"),
            "{spec}: {}",
            &text[..200.min(text.len())]
        );
        assert!(text.len() < 3_000, "{spec}: {} bytes", text.len());
        assert!(text.contains("Needle=1;function"), "{spec}: {text}");
        assert!(
            text.ends_with(" … [line cut: bytes 2599500-2601500 of 5200009]"),
            "{spec}: {text}"
        );
    }
}

// Bug: a file with two matches after a full page was not counted, a file with one match was.
#[test]
fn a_full_page_counts_each_later_file_with_a_match() {
    let project = Project::new("later");
    project.write("a.txt", "needle\n");
    project.write("b.txt", "needle\nneedle\n");
    project.write("c.txt", "needle\n");
    let text = project.grep(json!({"query": "needle", "limit": 1}));
    assert_eq!(
        text.lines().next().unwrap(),
        "grep 'needle'  1 hit · 1 of 3 files  capped by limit, next \"offset\": 1; 2 more files match — add \"is_files_only\": True for every file with its hit count"
    );
}

#[test]
fn a_file_that_is_not_searched_is_named() {
    let project = Project::new("skipped");
    project.write("code.rs", "let word = 1;\n");
    project.write("app.log", "needle word\0\n");
    project.write("dump.sql", "needle ".repeat(11 * MB / 7));
    project.write("icon.png", "needle");
    let note = |spec: Value| -> (String, String) {
        let text = project.grep(spec);
        let line = text.lines().find(|line| line.starts_with("not searched"));
        let head = text.lines().next().unwrap_or_default().to_owned();
        (head, line.unwrap_or_default().to_owned())
    };
    let large = "dump.sql (over 10 MB)";
    let advice = "Name a large file in \"paths\" to search it.";
    let (head, line) = note(json!({"query": "needle"}));
    assert_eq!(head, "grep 'needle'  0 hits · 0 files");
    let named = format!("not searched: app.log (binary), {large}, icon.png (binary). {advice}");
    assert_eq!(line, named);
    // A file that the call names is never silent.
    let (head, line) = note(json!({"query": "word", "paths": ["code.rs", "app.log"]}));
    assert_eq!(head, "grep 'word'  1 hit · 1 file");
    assert_eq!(line, "not searched: app.log (binary)");
    // A filter that leaves these files out also leaves them out of the note.
    let (_, line) = note(json!({"query": "needle", "include": "*.rs"}));
    assert_eq!(line, "");
    // The next page does not repeat the note.
    let (_, line) = note(json!({"query": "needle", "offset": 1}));
    assert_eq!(line, "");
    // The advice of the note works.
    let (head, line) = note(json!({"query": "needle", "paths": ["dump.sql"]}));
    assert_eq!(head, "grep 'needle'  1 hit · 1 file");
    assert_eq!(line, "");
}

#[test]
fn many_binary_files_are_counted_and_only_without_a_match() {
    let project = Project::new("binary");
    project.write("code.rs", "let word = 1;\n");
    for i in 0..7 {
        project.write(&format!("icon{i}.png"), "needle ü");
    }
    // The index searches the first pattern. The second one needs a scan of all text files.
    for query in ["needle", "needle ü"] {
        let text = project.grep(json!({"query": query, "is_literal": true}));
        assert!(text.contains("0 hits"), "{text}");
        assert!(text.ends_with("\nnot searched: 7 binary files"), "{text}");
    }
    let text = project.grep(json!({"query": "word"}));
    assert!(
        text.contains("1 hit") && !text.contains("not searched"),
        "{text}"
    );
}
