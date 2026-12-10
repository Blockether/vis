use super::*;

const CASES: &[(&str, &str, (usize, usize))] = &[
    ("", "", (0, 0)),
    ("a\nb\n", "a\nb\n", (0, 0)),
    ("", "a\nb\n", (2, 0)),
    ("a\nb\n", "", (0, 2)),
    ("a\nb\nc\n", "a\nB\nc\nd\n", (2, 1)),
    ("a\nb\n", "b\na\n", (1, 1)),
    ("a", "a\n", (1, 1)),
    ("a\n", "a", (1, 1)),
    ("a\r\nb\r\n", "a\nb\n", (2, 2)),
    ("a\n\n\nb\n", "a\n\nb\n", (0, 1)),
    ("a\u{c}b\n", "a\nb\n", (2, 1)),
];

#[test]
fn newlines_and_parity_fixture() {
    for &(before, after, counts) in CASES {
        assert_eq!(line_changes(before, after), counts);
    }
    let fixture: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../../../contract/fixtures/language-parity.json"
    ))
    .unwrap();
    for item in fixture["line_changes"].as_array().unwrap() {
        let actual = line_changes(
            item["before"].as_str().unwrap(),
            item["after"].as_str().unwrap(),
        );
        assert_eq!(serde_json::json!(actual), item["result"]);
    }
}

fn longest(old: &[&str], new: &[&str]) -> usize {
    let mut row = vec![0; new.len() + 1];
    for a in old {
        let mut diagonal = 0;
        for (i, b) in new.iter().enumerate() {
            let above = row[i + 1];
            row[i + 1] = if a == b {
                diagonal + 1
            } else {
                above.max(row[i])
            };
            diagonal = above;
        }
    }
    row[new.len()]
}

fn pick(seed: &mut u32, limit: u32) -> usize {
    *seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
    ((*seed >> 8) % limit) as usize
}

fn repeat_text(seed: &mut u32, max_lines: u32) -> String {
    let lines = ["a\n", "b\n", "c\n", "\n", "  (x)\n", "a\r\n", "}\n"];
    let mut text: String = (0..pick(seed, max_lines))
        .map(|_| lines[pick(seed, lines.len() as u32)])
        .collect();
    if pick(seed, 5) == 0 {
        text.pop();
    }
    text
}

#[test]
fn exact_searches_match_the_quadratic_reference() {
    let mut seed = 2;
    for _ in 0..3000 {
        let before = repeat_text(&mut seed, 160);
        let after = repeat_text(&mut seed, 160);
        let old: Vec<_> = before.split_inclusive('\n').collect();
        let new: Vec<_> = after.split_inclusive('\n').collect();
        let kept = longest(&old, &new);
        assert_eq!(
            line_changes(&before, &after),
            (new.len() - kept, old.len() - kept)
        );
        assert_eq!(myers(&old, &new, STEPS), Some(kept));
        assert_eq!(bit_parallel(&old, &new, MASK_BITS), Some(kept));
        assert_eq!(sparse(&old, &new, &mut { PAIRS }), kept);
    }
}

#[test]
fn mask_and_search_limits_preserve_a_real_common_subsequence() {
    assert_eq!(bit_parallel(&["a", "b"], &["b", "a", "b"], 2), None);
    assert_eq!(bit_parallel(&["a", "b"], &["b", "a", "c"], 2), Some(1));
    let mut seed = 4;
    for _ in 0..2000 {
        let before = repeat_text(&mut seed, 30);
        let after = repeat_text(&mut seed, 30);
        let (add, remove) = line_changes(&before, &after);
        for (steps, bits, pairs) in [
            (30, MASK_BITS, PAIRS),
            (0, MASK_BITS, PAIRS),
            (0, MASK_BITS, 5),
            (STEPS, 0, PAIRS),
        ] {
            let (bounded_add, bounded_remove) = count(&before, &after, steps, bits, pairs);
            assert!(bounded_add >= add && bounded_remove >= remove);
        }
    }
}

#[test]
fn large_edits_keep_shared_ends_and_sparse_moves() {
    let text: String = (0..20_000).map(|i| format!("line {i}\n")).collect();
    let (a, b) = text.split_at(text.find("line 10000\n").unwrap());
    assert_eq!(line_changes(&text, &format!("{b}{a}")), (10_000, 10_000));
    assert_eq!(
        line_changes(&text, &text.replace("line 19\n", "line XIX\n")),
        (1, 1)
    );
}

#[test]
fn counts_agree_with_git_minimal_numstat() {
    use std::{fs, process::Command};
    if Command::new("git").arg("--version").output().is_err() {
        eprintln!("Git not installed; not checking --minimal --numstat");
        return;
    }
    let dir = std::env::temp_dir().join(format!("vis-language-diff-{}", std::process::id()));
    fs::create_dir(&dir).expect("new temp directory");
    let before_path = dir.join("before");
    let after_path = dir.join("after");
    let mut seed = 1;
    let pairs = CASES
        .iter()
        .map(|&(before, after, _)| (before.to_owned(), after.to_owned()))
        .chain((0..40).map(|_| (repeat_text(&mut seed, 60), repeat_text(&mut seed, 60))));
    for (before, after) in pairs {
        fs::write(&before_path, &before).unwrap();
        fs::write(&after_path, &after).unwrap();
        let result = Command::new("git")
            .current_dir(&dir)
            .args([
                "-c",
                "core.autocrlf=false",
                "diff",
                "--no-index",
                "--no-ext-diff",
                "--no-textconv",
                "--diff-algorithm=myers",
                "--minimal",
                "--numstat",
                "before",
                "after",
            ])
            .output()
            .unwrap();
        assert!(matches!(result.status.code(), Some(0 | 1)), "{result:?}");
        let out = String::from_utf8(result.stdout).unwrap();
        let mut fields = out.split_whitespace();
        let mut count = || {
            fields
                .next()
                .map_or(0, |field| field.parse::<usize>().unwrap())
        };
        assert_eq!(
            line_changes(&before, &after),
            (count(), count()),
            "{before:?} -> {after:?}"
        );
    }
    fs::remove_dir_all(dir).unwrap();
}
