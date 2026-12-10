#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;

use std::{fs, hint::black_box, path::PathBuf, time::Instant};
use vis_tui_syntax::{highlight, highlight_utf16, paint_spans, python_tokens};

fn cases() -> Vec<(String, PathBuf, String)> {
    let root = workspace::current_workspace()
        .unwrap()
        .join("apps/vis-tui/fixtures/syntax/inputs");
    let mut cases = Vec::new();
    for language in fs::read_dir(root).unwrap() {
        let language = language.unwrap();
        let name = language.file_name().into_string().unwrap();
        for file in fs::read_dir(language.path()).unwrap() {
            let path = file.unwrap().path();
            cases.push((
                name.clone(),
                path.clone(),
                fs::read_to_string(path).unwrap(),
            ));
        }
    }
    cases.sort_by(|a, b| a.1.cmp(&b.1));
    cases
}

fn plain_units(units: &[u16]) -> Vec<u16> {
    let mut plain = Vec::new();
    let mut rest = units;
    while let Some((&unit, tail)) = rest.split_first() {
        if let Some(sgr) = rest.strip_prefix(&[27, 91]) {
            let end = sgr
                .iter()
                .position(|&n| n == u16::from(b'm'))
                .expect("SGR end");
            assert!(sgr[..end].iter().all(|n| (48..=57).contains(n)));
            rest = &sgr[end + 1..];
        } else {
            plain.push(unit);
            rest = tail;
        }
    }
    plain
}

#[test]
fn highlighted_sources_keep_text_and_use_bounded_spans() {
    let cases = cases();
    assert_eq!(cases.len(), 20);
    for (language, path, source) in cases {
        let plain: Vec<_> = source.encode_utf16().collect();
        let units = highlight_utf16(&source, &language);
        let utf8 = highlight(&source, &language);
        assert_eq!(utf8, String::from_utf16_lossy(&units), "{}", path.display());
        let spans = paint_spans(&source, &language);
        if source.contains('\x1b') || language == "unknown" {
            assert_eq!(units, plain, "{}", path.display());
            assert!(spans.is_empty(), "{}", path.display());
            continue;
        }
        assert_eq!(plain_units(&units), plain, "{}", path.display());
        assert!(!spans.is_empty(), "{}", path.display());
        let mut end = 0;
        for span in spans {
            assert!(span.range.start >= end && span.range.end > span.range.start);
            assert!(
                !plain[span.range.clone()]
                    .iter()
                    .any(|u| matches!(u, 10 | 13))
            );
            end = span.range.end;
        }
    }
}

#[test]
fn python_tokens_mark_keywords_names_numbers_and_comments() {
    let source = "def check():\n    return 42  # count";
    let units: Vec<_> = source.encode_utf16().collect();
    let tokens = python_tokens(source);
    for (text, sgr) in [
        ("def", 36),
        ("check", 33),
        ("return", 36),
        ("42", 34),
        ("# count", 90),
    ] {
        assert!(
            tokens.iter().any(|token| {
                token.sgr == sgr && String::from_utf16_lossy(&units[token.range.clone()]) == text
            }),
            "Missing color for {text}"
        );
    }
}

#[test]
fn aliases_and_uncolored_source() {
    for (source, language, aliases) in [
        ("if True: f()", "python", &["Python", "python3", "PY"][..]),
        (
            "(defn f [] :key)",
            "clojure",
            &["clj", "CLJS", "cljc", "Edn"][..],
        ),
    ] {
        let expected = highlight(source, language);
        for alias in aliases {
            assert_eq!(highlight(source, alias), expected, "{alias}");
        }
    }
    for (source, language) in [("(defn f [] :key)", "unknown"), ("x", "py")] {
        assert!(
            matches!(highlight(source, language), std::borrow::Cow::Borrowed(_)),
            "{language}: {source}"
        );
    }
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
            for (language, _, source) in &cases {
                bytes += black_box(highlight(black_box(source), black_box(language))).len();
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
