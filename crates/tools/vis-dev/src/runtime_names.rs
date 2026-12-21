//! Keep runtime names out of neutral code and limit existing names elsewhere.
//! Host code may not name an external runtime at all. The pins say which ones exist.

use serde_json::{Value, json};
use std::{collections::BTreeMap, fs, io, path::Path, process::Command};
use vis_codec::etag::sha256_hex;

const BASELINE: &str = "tools/runtime-names.json";
const DISTRIBUTION: &str = "contract/engine/resources/META-INF/vis/distribution.json";
const PINS: &str = "contract/engine/runtimes.lock";
// The runtime in this repository. Its old names stay under the baseline.
const BUILT_IN: &[&str] = &["python", "pyproject"];
// File extensions and secret patterns. A short match here is not a runtime.
const SHORT_NAMES_ALLOWED: &[&str] = &[
    "contract/schema/media.json",
    "crates/gateway/vis-secrets-masking/src/rules.rs",
    "crates/wire/vis-contract/src/media_gen.rs",
];
const CRATES: &[&str] = &[
    "vis-gateway-core",
    "vis-engine",
    "vis-events",
    "vis-tools",
    "vis-guest",
    "vis-contract",
];

#[derive(Default)]
struct Scan {
    named: Vec<String>,
    // Exact old lines in neutral files. A line cannot move to a new file.
    neutral: BTreeMap<String, BTreeMap<String, usize>>,
    other: BTreeMap<String, usize>,
    // External runtimes named by host code. The baseline cannot allow these.
    host: Vec<String>,
}

struct External {
    id: String,
    // The executable name may differ from the package ID.
    short: Option<String>,
}

fn main() -> io::Result<()> {
    vis_dev::run(|root, args| match args {
        [] => check(root, false),
        ["--lower"] => check(root, true),
        _ => Err(io::Error::other("usage: vis-runtime-names [--lower]")),
    })
}

fn check(root: &Path, lower: bool) -> io::Result<()> {
    let mut value: Value = serde_json::from_slice(&fs::read(root.join(BASELINE))?)?;
    let allowed = Scan {
        named: serde_json::from_value(value["named"].take())?,
        neutral: serde_json::from_value(value["neutral"].take())?,
        other: serde_json::from_value(value["other"].take())?,
        host: Vec::new(),
    };
    let present = scan(root)?;
    let bad = violations(&allowed, &present);
    if !bad.is_empty() {
        return Err(io::Error::other(bad.join("\n")));
    }
    if lower {
        let mut bytes = serde_json::to_vec_pretty(
            &json!({"named": present.named, "neutral": present.neutral, "other": present.other}),
        )?;
        bytes.push(b'\n');
        fs::write(root.join(BASELINE), bytes)?;
    }
    println!(
        "Runtime names: {} fixed neutral lines, {} other words, {} existing named paths",
        present
            .neutral
            .values()
            .flat_map(|file| file.values())
            .sum::<usize>(),
        present.other.values().sum::<usize>(),
        present.named.len()
    );
    Ok(())
}

fn scan(root: &Path) -> io::Result<Scan> {
    let external = externals(&fs::read_to_string(root.join(PINS))?)?;
    let out = Command::new("git")
        .args([
            "ls-files",
            "-z",
            "--cached",
            "--others",
            "--exclude-standard",
        ])
        .current_dir(root)
        .output()?;
    if !out.status.success() {
        return Err(io::Error::other("Cannot list the repository files."));
    }
    let paths = std::str::from_utf8(&out.stdout).map_err(io::Error::other)?;
    let mut paths: Vec<_> = paths.split('\0').filter(|path| !path.is_empty()).collect();
    paths.sort_unstable();
    paths.dedup();
    let mut scan = Scan::default();
    for path in paths {
        // Release history names the runtimes whose pins changed.
        if [
            BASELINE,
            "CHANGELOG.md",
            "apps/vis-companion/CHANGELOG.md",
            PINS,
            "crates/tools/vis-dev/src/runtime_names.rs",
        ]
        .contains(&path)
            // The language implementation and its SDK are not neutral host code.
            || path.starts_with("crates/gateway/vis-python-runtime/")
            || sdk_recording(path)
        {
            continue;
        }
        let full = root.join(path);
        let metadata = match fs::symlink_metadata(&full) {
            Err(error) if error.kind() == io::ErrorKind::NotFound => continue,
            result => result?,
        };
        if count(path, &external) != 0 {
            scan.named.push(path.into());
        }
        let text = if metadata.is_symlink() {
            fs::read_link(&full)?.to_string_lossy().into_owned()
        } else if metadata.is_file() {
            let Ok(text) = String::from_utf8(fs::read(&full)?) else {
                continue;
            };
            if text.contains('\0') {
                continue;
            }
            text
        } else {
            continue;
        };
        let text = if path == DISTRIBUTION {
            let mut value: Value = serde_json::from_str(&text)?;
            if value["runtime"].is_string() {
                value["runtime"] = Value::Null;
            }
            serde_json::to_string_pretty(&value)?
        } else {
            text
        };
        if host(path) {
            scan.host.extend(leaks(path, &text, &external));
        }
        if neutral(path) {
            for line in text
                .lines()
                .filter(|line| source_count(path, line, &external) != 0)
            {
                *scan
                    .neutral
                    .entry(path.into())
                    .or_default()
                    .entry(sha256_hex(line.as_bytes()))
                    .or_default() += 1;
            }
        } else {
            let n = other_count(path, &text, &external);
            if n != 0 {
                scan.other.insert(path.into(), n);
            }
        }
    }
    Ok(scan)
}

// This file contains recorded SDK exchanges, not contract or gateway code.
fn sdk_recording(path: &str) -> bool {
    path == "contract/fixtures/sdk-exchanges.json"
}

fn neutral(path: &str) -> bool {
    path.starts_with("contract/")
        || path
            .strip_prefix("crates/")
            .and_then(|path| path.split_once('/'))
            .and_then(|(_, path)| path.split_once('/'))
            .is_some_and(|(name, _)| CRATES.contains(&name))
}

/// Read the runtime IDs from the pins. A fork of the built-in language stays under the baseline.
fn externals(pins: &str) -> io::Result<Vec<External>> {
    let mut found = Vec::new();
    let mut token = None;
    for line in pins.lines().map(str::trim) {
        if let Some(name) = line.strip_prefix("# interpreter ") {
            if name != "-"
                && !(name.len() <= 40
                    && name.starts_with(|c: char| c.is_ascii_lowercase())
                    && name
                        .bytes()
                        .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-'))
            {
                return Err(io::Error::other("Expected an interpreter token or -."));
            }
            if token.replace(name.to_owned()).is_some() {
                return Err(io::Error::other(
                    "Expected one interpreter per runtime pin.",
                ));
            }
            continue;
        }
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let repository = line
            .split_once(char::is_whitespace)
            .and_then(|(url, _)| url.trim_end_matches('/').rsplit_once('/'))
            .map(|(_, name)| name.trim_end_matches(".git").to_ascii_lowercase())
            .ok_or_else(|| io::Error::other(format!("Cannot read the runtime pin: {line}")))?;
        let id = repository
            .strip_prefix("vis-runtime-")
            .unwrap_or(&repository);
        if id.is_empty() {
            return Err(io::Error::other(format!(
                "Cannot read the runtime pin: {line}"
            )));
        }
        let short = token.take();
        if id == "micropython" {
            continue;
        }
        found.push(External {
            id: id.into(),
            short: Some(short.ok_or_else(|| {
                io::Error::other(format!(
                    "Declare # interpreter <token> or # interpreter - before {repository}"
                ))
            })?)
            .filter(|name| name != "-"),
        });
    }
    if token.is_some() {
        return Err(io::Error::other("Interpreter without a runtime pin."));
    }
    if found.is_empty() {
        return Err(io::Error::other(format!(
            "{PINS} pins no external runtime."
        )));
    }
    Ok(found)
}

/// Contract files and gateway sources, without tests, C sources and the built-in runtime.
fn host(path: &str) -> bool {
    let source = path
        .strip_prefix("crates/gateway/")
        .and_then(|path| path.split_once('/'))
        .is_some_and(|(name, path)| {
            !matches!(name, "vis-python-runtime" | "vis-inference-c") && path.starts_with("src/")
        });
    let contract = path.starts_with("contract/") && !path.starts_with("contract/fixtures/");
    let test = path
        .split('/')
        .any(|part| part == "tests" || part == "tests.rs" || part.ends_with("_tests.rs"));
    (source || contract || path.starts_with("crates/wire/vis-contract/src/")) && !test
}

// These rows describe file types, independent of which runtimes are installed.
fn media_row(path: &str, line: &str) -> bool {
    let line = line.trim();
    match path {
        "contract/schema/media.json" => {
            line.starts_with("\"media\":")
                || line.starts_with("\"language\":")
                || line.ends_with("\": {")
        }
        "crates/wire/vis-contract/src/media_gen.rs" => {
            line.starts_with("(\"") && line.contains("\", \"") && line.ends_with("\"),")
        }
        _ => false,
    }
}

fn leaks(path: &str, text: &str, external: &[External]) -> Vec<String> {
    let short = !SHORT_NAMES_ALLOWED.contains(&path);
    let find = |text: &str| {
        external.iter().find(|runtime| {
            count_id(text, &runtime.id) != 0
                || short
                    && runtime
                        .short
                        .as_deref()
                        .is_some_and(|name| count_id(text, name) != 0)
        })
    };
    let mut found = Vec::new();
    if let Some(runtime) = find(path) {
        found.push(format!("Host path names runtime {}: {path}", runtime.id));
    }
    for (number, line) in production(path, text) {
        if !media_row(path, line)
            && let Some(runtime) = find(line)
        {
            found.push(format!(
                "Host code names runtime {}: {path}:{number}: {}",
                runtime.id,
                line.trim()
            ));
        }
    }
    found
}

/// Number the lines and leave out inline test modules.
fn production<'a>(path: &str, text: &'a str) -> Vec<(usize, &'a str)> {
    let mut kept = Vec::new();
    let mut lines = (1..).zip(text.lines()).peekable();
    while let Some((number, line)) = lines.next() {
        kept.push((number, line));
        if !path.ends_with(".rs") || line.trim() != "#[cfg(test)]" {
            continue;
        }
        while let Some(next) = lines.next_if(|(_, line)| line.trim().starts_with("#[")) {
            kept.push(next);
        }
        let module = lines.next_if(|(_, line)| {
            line.ends_with('{') && line.split_whitespace().any(|word| word == "mod")
        });
        if module.is_some() {
            // rustfmt puts the closing brace at the indent of the attribute.
            let indent = &line[..line.len() - line.trim_start().len()];
            for (_, line) in lines.by_ref() {
                if line.strip_prefix(indent) == Some("}") {
                    break;
                }
            }
        }
    }
    kept
}

/// Byte ranges of the words in snake, kebab, upper or camel case.
fn words(text: &str) -> Vec<(usize, usize)> {
    let bytes = text.as_bytes();
    let mut found = Vec::new();
    let mut start = 0;
    for at in 0..=bytes.len() {
        let inside = bytes.get(at).is_some_and(u8::is_ascii_alphanumeric);
        let camel = inside
            && at > start
            && bytes[at].is_ascii_uppercase()
            && (!bytes[at - 1].is_ascii_uppercase()
                || bytes.get(at + 1).is_some_and(u8::is_ascii_lowercase));
        let version = inside
            && at > start
            && bytes[at].is_ascii_digit()
            && bytes[at - 1].is_ascii_alphabetic()
            // Avoid splitting a revision or digest that starts with a short token.
            && !(bytes[start..at].iter().all(u8::is_ascii_hexdigit)
                && bytes.get(at..at + 7).is_some_and(|s| s.iter().all(u8::is_ascii_hexdigit)));
        let escape = start > 0
            && at == start + 1
            && bytes[start - 1] == b'\\'
            && matches!(bytes[start], b'n' | b'r' | b't');
        if inside && !camel && !version && !escape {
            continue;
        }
        if at > start {
            found.push((start, at));
        }
        start = if inside { at } else { at + 1 };
    }
    found
}

/// Count an ID on word boundaries. Camel case may split it, as in `GraalVM`.
fn count_id(text: &str, id: &str) -> usize {
    let key: String = id.chars().filter(char::is_ascii_alphanumeric).collect();
    let separated = key.len() != id.len();
    if !separated && !text.to_ascii_lowercase().contains(&key) {
        return 0;
    }
    let words = words(text);
    let mut n = 0;
    let mut first = 0;
    while first < words.len() {
        if let Some(used) = id_words(text, &words[first..], key.as_bytes(), separated) {
            n += 1;
            first += used;
        } else {
            first += 1;
        }
    }
    n
}

/// Return how many leading words spell the whole key.
fn id_words(text: &str, words: &[(usize, usize)], key: &[u8], separated: bool) -> Option<usize> {
    let mut rest = key;
    let mut last = None;
    for (index, &(start, end)) in words.iter().enumerate() {
        if let Some(last) = last {
            let gap = &text[last..start];
            if !gap.is_empty() && !(separated && matches!(gap, "-" | "_" | ".")) {
                return None;
            }
        }
        let word = &text.as_bytes()[start..end];
        if rest.len() < word.len() || !rest[..word.len()].eq_ignore_ascii_case(word) {
            return None;
        }
        rest = &rest[word.len()..];
        if rest.is_empty() {
            return Some(index + 1);
        }
        last = Some(end);
    }
    None
}

fn violations(allowed: &Scan, present: &Scan) -> Vec<String> {
    let mut bad = present.host.clone();
    for path in &present.named {
        if !allowed.named.contains(path) {
            bad.push(format!("New runtime name in path: {path}"));
        }
    }
    for (path, lines) in &present.neutral {
        let old = allowed.neutral.get(path);
        if lines
            .iter()
            .any(|(hash, n)| *n > old.and_then(|m| m.get(hash)).copied().unwrap_or(0))
        {
            bad.push(format!("New runtime name in neutral file: {path}"));
        }
    }
    for (path, n) in &present.other {
        let old = allowed.other.get(path).copied().unwrap_or(0);
        if *n > old {
            bad.push(format!("Runtime name count increased: {path}: {n} > {old}"));
        }
    }
    bad
}

// A file in a sample diff or a syntax highlighter can use any language.
fn source_count(path: &str, text: &str, external: &[External]) -> usize {
    let data = path.starts_with("contract/fixtures/")
        || (path.starts_with("crates/lang/") && path.contains("/test/fixtures/"))
        || text
            .trim_start()
            .starts_with("import 'prismjs/components/prism-")
            && path == "apps/vis-companion/src/lib/syntax.ts"
        || media_row(path, text);
    count(text, if data { &[] } else { external })
}

/// Count names outside neutral code. SDK sources have no old names, so their test modules may use one.
fn other_count(path: &str, text: &str, external: &[External]) -> usize {
    if (path.starts_with("crates/sdk/") && path.contains("/src/"))
        || path == "apps/vis-companion/src/lib/syntax.ts"
    {
        production(path, text)
            .iter()
            .map(|(_, line)| source_count(path, line, external))
            .sum()
    } else {
        source_count(path, text, external)
    }
}

fn count(text: &str, external: &[External]) -> usize {
    let lower = text.to_ascii_lowercase();
    let built_in: usize = BUILT_IN
        .iter()
        .map(|word| lower.matches(word).count())
        .sum();
    let external: usize = external
        .iter()
        .map(|runtime| count_id(text, &runtime.id))
        .sum();
    built_in + external
}

#[cfg(test)]
mod tests {
    use super::*;

    // No such runtime. The guard must learn every name from the pins.
    const TOY: &str = "# Pins\n# interpreter zz\nhttps://example.org/a/vis-runtime-zazuli 12ab\nhttps://example.org/a/micropython 34cd\n";

    fn toy() -> Vec<External> {
        externals(TOY).unwrap()
    }

    #[test]
    fn pins_name_the_external_runtimes() {
        let found = toy();
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].id, "zazuli");
        assert_eq!(found[0].short.as_deref(), Some("zz"));
        assert!(externals("# Pins\n").is_err());
        assert!(externals("zazuli\n").is_err());
        assert!(externals("# interpreter ab").is_err());
        let ordinary = externals("# interpreter -\nhttps://example.org/a/lua 1234").unwrap();
        assert_eq!(ordinary[0].short, None);
    }

    #[test]
    fn host_code_cannot_name_an_external_runtime() {
        let path = "crates/gateway/vis-gateway-server/src/host/runtime.rs";
        for line in [
            r#"let special = runtime == "zz";"#,
            "Kind::Zz => probe(),",
            "enum Kind { Zz }",
            r#"const ZZ_TOKEN: &str = TOKEN;"#,
            "let zz = guide();",
            "fn zz_version() {}",
            "fn probe_zz() {}",
            "struct ZzProbe;",
            "struct ZZProbe;",
            "struct ProbeZz;",
            r#"names_in(&["zz.exe"])"#,
            "// Install Zazuli.",
            "struct ZazuliProbe;",
        ] {
            assert_eq!(leaks(path, line, &toy()).len(), 1, "{line}");
        }
        for line in [
            "let fizz = buzz;",
            "zzz",
            "0x3zz4",
            r#"token == "python""#,
            r#"runtime.descriptor().id"#,
        ] {
            assert!(leaks(path, line, &toy()).is_empty(), "{line}");
        }
        assert_eq!(leaks("contract/schema/zz.json", "", &toy()).len(), 1);
    }

    #[test]
    fn file_extensions_may_match_a_short_name() {
        let path = "contract/schema/media.json";
        assert!(leaks(path, r#""zz": {}"#, &toy()).is_empty());
        assert!(leaks(path, r#""media": "text/x-zazuli","#, &toy()).is_empty());
        assert!(
            leaks(
                "crates/wire/vis-contract/src/media_gen.rs",
                r#"("zazuli", "text/x-zazuli"),"#,
                &toy()
            )
            .is_empty()
        );
        assert_eq!(leaks(path, r#""zazuli": {}"#, &toy()).len(), 1);
    }

    #[test]
    fn only_inline_test_modules_are_left_out() {
        let text = "#[cfg(test)]\n#[expect(unused)]\nmod tests {\n    fn zz() {\n    }\n}\nfn zz() {}\n#[cfg(test)]\nfn zz() {}\n";
        let found = leaks("crates/gateway/vis-tools/src/lib.rs", text, &toy());
        assert_eq!(found.len(), 2, "{found:?}");
        assert!(found[0].contains("lib.rs:7:"));
        assert!(found[1].contains("lib.rs:9:"));
    }

    #[test]
    fn host_paths() {
        for path in [
            "contract/schema/config.json",
            "crates/gateway/vis-gateway-server/src/host/runtime/interpreter.rs",
            "crates/gateway/vis-guest/src/runtime/package.rs",
            "crates/wire/vis-contract/src/lib.rs",
        ] {
            assert!(host(path), "{path}");
        }
        for path in [
            "contract/fixtures/sdk.json",
            "crates/gateway/vis-gateway-server/src/host/runtime/session_peer/tests.rs",
            "crates/gateway/vis-guest/tests/installed.rs",
            "crates/gateway/vis-python-runtime/src/lib.rs",
            "crates/lang/vis-lang-clojure/src/tools.rs",
        ] {
            assert!(!host(path), "{path}");
        }
    }

    #[test]
    fn count_built_in_and_external_names() {
        assert_eq!(count("λ PyProJeCT.toml pythonic ZAZULI.fs", &toy()), 3);
        assert_eq!(count("pythONPython zazuli/python", &toy()), 4);
    }

    #[test]
    fn external_ids_match_on_word_boundaries() {
        let path = "crates/gateway/vis-tools/src/lib.rs";
        let lua = externals("# interpreter -\nhttps://example.org/a/lua 12ab\n").unwrap();
        for line in ["evaluate(x)", "Evaluated", "EVALUATE", "valuable"] {
            assert!(leaks(path, line, &lua).is_empty(), "{line}");
            assert_eq!(count(line, &lua), 0, "{line}");
        }
        for line in [
            "lua",
            "LuaProbe",
            "probeLua",
            "LUA_PATH",
            "run-lua",
            "HTTPLua",
            "lua54",
            "Lua54Runtime",
            "Lua54VM",
            "lua54vm",
            "Lua54Cafe",
            "Lua54CafeBabe",
            "LUA54VM",
            "lua54Probe",
            "lua5.4",
            "LUA54_PATH",
            r#""\nlua""#,
        ] {
            assert_eq!(leaks(path, line, &lua).len(), 1, "{line}");
            assert_eq!(count(line, &lua), 1, "{line}");
        }
        let hex =
            externals("# interpreter ab\nhttps://example.org/a/vis-runtime-example 1234").unwrap();
        for digest in ["ab1e436ea78eb96a3", "AB1E436EA78EB96A3"] {
            assert!(leaks(path, digest, &hex).is_empty());
        }
        let camel = externals("# interpreter -\nhttps://example.org/a/GraalVM 12ab\n").unwrap();
        for line in ["GraalVM", "graalvm", "GraalVmProbe", "GRAALVM_HOME"] {
            assert_eq!(count(line, &camel), 1, "{line}");
        }
        assert_eq!(count("graal.vm", &camel), 0);
        let parts = externals("# interpreter -\nhttps://example.org/a/foo-bar 12ab\n").unwrap();
        for line in ["foo-bar", "foo_bar", "FooBarProbe", "FOO_BAR"] {
            assert_eq!(count(line, &parts), 1, "{line}");
        }
        assert_eq!(count("foo, bar food-bar", &parts), 0);
    }

    #[test]
    fn misspelled_interpreter_markers_fail() {
        let pin = "https://example.org/a/zazuli 12ab\n";
        assert!(externals(pin).is_err());
        for comment in [
            "# interpretor zz",
            "# interpeter zz",
            "# interperter zz",
            "# Interpreter zz",
            "#interpreter zz",
            "# interpreter: zz",
            "# interpreter=zz",
            "# interpreter\tzz",
            "# interpreter  zz",
            "# interpreter zz extra",
            "# interpreter",
        ] {
            assert!(
                externals(&format!("{comment}\n{pin}")).is_err(),
                "{comment}"
            );
        }
        for comment in [
            "# Git URL and full commit for each external runtime.",
            "# Interpreter names come from each package.",
            "# Each interpreter has one pin.",
            "# Internal pins",
            "#",
        ] {
            let found = externals(&format!("{comment}\n# interpreter -\n{pin}")).unwrap();
            assert_eq!(found[0].short, None, "{comment}");
        }
    }

    #[test]
    fn sample_files_and_syntax_imports_are_not_runtime_bindings() {
        let lua = externals("# interpreter -\nhttps://example.org/a/lua 1234").unwrap();
        for path in [
            "contract/fixtures/diff.json",
            "crates/lang/example/test/fixtures/input.json",
        ] {
            assert_eq!(source_count(path, "a.lua", &lua), 0);
            assert_eq!(source_count(path, "python", &lua), 1);
        }
        let path = "apps/vis-companion/src/lib/syntax.ts";
        assert_eq!(
            source_count(path, "import 'prismjs/components/prism-lua';", &lua),
            0
        );
        assert_eq!(source_count(path, "run('lua')", &lua), 1);
    }

    #[test]
    fn sdk_counts_leave_out_inline_test_modules() {
        let text = "#[cfg(test)]\nmod tests {\n    const A: &str = \"python\";\n}\n";
        let path = "crates/sdk/vis-lang/src/present.rs";
        assert_eq!(other_count(path, text, &toy()), 0);
        let leaked = format!("{text}const B: &str = \"python\";\n");
        assert_eq!(other_count(path, &leaked, &toy()), 1);
        for path in [
            "crates/sdk/vis-lang/tests/present.rs",
            "crates/lang/vis-lang-python/src/lib.rs",
        ] {
            assert_eq!(other_count(path, text, &toy()), 1, "{path}");
        }
    }

    #[test]
    fn skip_only_the_recorded_sdk_answer() {
        assert!(sdk_recording("contract/fixtures/sdk-exchanges.json"));
        assert!(!sdk_recording("contract/fixtures/gateway-stream.json"));
    }

    #[test]
    fn names_cannot_move_or_grow() {
        let mut old = Scan {
            named: vec!["old".into()],
            ..Default::default()
        };
        old.neutral
            .insert("one".into(), BTreeMap::from([("hash".into(), 1)]));
        old.other.insert("two".into(), 1);
        assert!(violations(&old, &Scan::default()).is_empty());
        let mut present = Scan {
            named: vec!["new".into()],
            ..Default::default()
        };
        present
            .neutral
            .insert("one".into(), BTreeMap::from([("hash".into(), 2)]));
        present.other.insert("three".into(), 1);
        assert_eq!(violations(&old, &present).len(), 3);
        present.host.push("leak".into());
        old.host.push("leak".into());
        assert_eq!(violations(&old, &present).len(), 4);
    }
}
