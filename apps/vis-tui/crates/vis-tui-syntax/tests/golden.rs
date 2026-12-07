use serde::Deserialize;
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::hint::black_box;
use std::path::{Path, PathBuf};
use std::time::Instant;
use vis_tui_syntax::{highlight, highlight_utf16, paint_spans, python_tokens};

#[derive(Deserialize)]
struct Golden {
    format: String,
    id: String,
    source: PathBuf,
    language: String,
    palette: BTreeMap<String, String>,
    sgr_roles: BTreeMap<u8, String>,
    utf16: usize,
    ansi: Option<String>,
    ansi_utf16: Option<Vec<u16>>,
    spans: Vec<(usize, usize, u8)>,
    paint: Vec<(usize, usize, String, String)>,
    tokens: Option<Vec<(usize, usize, u8, u8)>>,
}

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../golden/syntax")
}

fn cases() -> Vec<(Golden, String)> {
    let root = root();
    let mut files = Vec::new();
    for entry in fs::read_dir(&root).unwrap() {
        let entry = entry.unwrap();
        if !entry.path().is_dir() || entry.file_name() == "inputs" {
            continue;
        }
        files.extend(
            fs::read_dir(entry.path())
                .unwrap()
                .map(|file| file.unwrap().path())
                .filter(|path| path.extension().is_some_and(|ext| ext == "json")),
        );
    }
    files.sort_unstable();
    let cases: Vec<_> = files
        .into_iter()
        .map(|path| {
            let g: Golden = serde_json::from_slice(&fs::read(&path).unwrap())
                .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
            let source = fs::read_to_string(root.join(&g.source)).unwrap();
            (g, source)
        })
        .collect();
    let mut inputs = BTreeSet::new();
    for lang in fs::read_dir(root.join("inputs")).unwrap() {
        let lang = lang.unwrap();
        for input in fs::read_dir(lang.path()).unwrap() {
            let input = input.unwrap().path();
            if input.is_file() {
                inputs.insert(input.strip_prefix(&root).unwrap().to_path_buf());
            }
        }
    }
    assert_eq!(
        cases
            .iter()
            .map(|(g, _)| g.source.clone())
            .collect::<BTreeSet<_>>(),
        inputs
    );
    for lang in ["clojure", "python"] {
        assert!(
            cases.iter().filter(|(g, _)| g.language == lang).count() >= 5,
            "missing corpus: {lang}"
        );
    }
    cases
}

fn painted(units: &[u16], g: &Golden) -> Vec<(usize, usize, String, String)> {
    // Use the role catalog from the golden painter data, not a second palette.
    let base = &g.palette["code-block-fg"];
    let bg = &g.palette["code-block-bg"];
    let mut fg = base;
    let mut offset = 0;
    let mut pos = 0;
    let mut out = Vec::new();
    while pos < units.len() {
        if units[pos..].starts_with(&[27, 91])
            && let Some(n) = units[pos + 2..].iter().position(|&u| u == 109)
        {
            let end = pos + 2 + n;
            let codes = String::from_utf16(&units[pos + 2..end]).unwrap();
            let mut parsed = codes
                .split(';')
                .filter_map(|s| s.parse::<i64>().ok())
                .peekable();
            if parsed.peek().is_none() {
                fg = base
            }
            for code in parsed {
                if let Ok(code) = u8::try_from(code)
                    && let Some(role) = g.sgr_roles.get(&code)
                {
                    fg = &g.palette[role];
                }
            }
            pos = end + 1;
        } else if matches!(units[pos], 10 | 13) {
            pos += 1;
            offset += 1;
            fg = base;
        } else {
            let mut end = pos + 1;
            while end < units.len() && !matches!(units[end], 10 | 13 | 27) {
                end += 1
            }
            out.push((offset, offset + end - pos, fg.clone(), bg.clone()));
            offset += end - pos;
            pos = end;
        }
    }
    out
}

fn assert_runs<T: std::fmt::Debug + PartialEq>(
    actual: &[T],
    expected: &[T],
    id: &str,
    phase: &str,
) {
    for (i, (a, e)) in actual.iter().zip(expected).enumerate() {
        assert_eq!(a, e, "{id}: {phase}, item {i}");
    }
    assert_eq!(actual.len(), expected.len(), "{id}: {phase} length");
}

#[test]
fn matches_golden_tokens_ansi_and_paint() {
    let cases = cases();
    let mut matched = BTreeMap::new();
    for (g, source) in &cases {
        assert_eq!(g.format, "vis-tui-syntax/1");
        assert_eq!(source.encode_utf16().count(), g.utf16, "{}", g.id);
        let spans: Vec<_> = paint_spans(source, &g.language)
            .into_iter()
            .map(|s| (s.range.start, s.range.end, s.sgr))
            .collect();
        assert_runs(&spans, &g.spans, &g.id, "span");
        if let Some(expected) = &g.tokens {
            let tokens: Vec<_> = python_tokens(source)
                .into_iter()
                .map(|t| (t.range.start, t.range.end, t.kind as u8, t.sgr))
                .collect();
            assert_runs(&tokens, expected, &g.id, "token");
        }
        let units = highlight_utf16(source, &g.language);
        let expected = g
            .ansi
            .as_ref()
            .map(|s| s.encode_utf16().collect::<Vec<_>>())
            .or_else(|| g.ansi_utf16.clone())
            .expect("ANSI output");
        assert_runs(&units, &expected, &g.id, "ANSI UTF-16");
        let utf8 = highlight(source, &g.language);
        if let Some(expected) = &g.ansi {
            assert_eq!(utf8.as_ref(), expected, "{}", g.id);
        } else {
            assert_eq!(
                utf8.as_ref(),
                String::from_utf16_lossy(&expected),
                "{}",
                g.id
            );
        }
        assert_runs(&painted(&units, g), &g.paint, &g.id, "paint");
        *matched.entry(&g.language).or_insert(0) += 1;
    }
    for (lang, n) in matched {
        println!("{lang}: {n}/{n} goldens matched");
    }
    println!("Total: {0}/{0} goldens matched", cases.len());
}

#[test]
fn aliases_and_uncolored_source() {
    for lang in ["Python", "python3", "PY"] {
        assert_eq!(
            highlight("if True: f()", lang),
            highlight("if True: f()", "python")
        );
    }
    for lang in ["clj", "CLJS", "cljc", "Edn"] {
        assert_eq!(
            highlight("(defn f [] :key)", lang),
            highlight("(defn f [] :key)", "clojure")
        );
    }
    assert!(matches!(
        highlight("(defn f [] :key)", "unknown"),
        std::borrow::Cow::Borrowed(_)
    ));
    assert!(matches!(
        highlight("x", "py"),
        std::borrow::Cow::Borrowed(_)
    ));
}

#[test]
fn nested_strings_fall_back_without_stack_overflow() {
    let source = format!("{}x{}", "f'{".repeat(1024), "}'".repeat(1024));
    assert_eq!(highlight(&source, "python"), source);
    assert!(python_tokens(&source).is_empty());
}

#[test]
#[ignore = "run in release mode to time the highlighter"]
fn benchmark() {
    let rounds = std::env::var("VIS_SYNTAX_BENCH_ROUNDS")
        .ok()
        .map_or(500, |s| s.parse::<usize>().unwrap());
    let cases = cases();
    let run = || {
        let mut bytes = 0;
        for _ in 0..rounds {
            for (g, source) in &cases {
                bytes += black_box(highlight(black_box(source), black_box(&g.language))).len();
            }
        }
        black_box(bytes)
    };
    run();
    let start = Instant::now();
    let bytes = run();
    println!(
        "Syntax: {:.3} ms, {} cases x {rounds} runs, {bytes} output UTF-8 bytes",
        start.elapsed().as_secs_f64() * 1_000.0,
        cases.len()
    );
}
