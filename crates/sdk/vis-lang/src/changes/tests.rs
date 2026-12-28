use super::*;

const CASES: &[(&str, &str, (u64, u64))] = &[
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
    ("x\na\nb\nc\n", "a\nb\nc\ny\n", (1, 1)),
    ("a\nb\na\nb\n", "b\na\nb\na\n", (1, 1)),
];

#[test]
fn newlines_and_parity_fixture() {
    for &(before, after, counts) in CASES {
        assert_eq!(line_changes(before, after), counts);
    }
    let fixture: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../../contract/fixtures/language-parity.json"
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
            ((new.len() - kept) as u64, (old.len() - kept) as u64)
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
