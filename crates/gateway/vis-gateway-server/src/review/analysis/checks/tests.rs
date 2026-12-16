use super::*;

#[test]
fn added_lines_follow_hunk_counts_and_do_not_confuse_content_with_headers() {
    let patch = "--- a/a.py\n+++ b/a.py\n@@ -3,2 +3,3 @@ heading\n context\n-old\n+++ source text\n+new\n@@ -10 +11 @@\n-lost\n+kept\n\\ No newline at end of file\n+++ b/other.py\n";
    assert_eq!(
        added_lines(patch).collect::<Vec<_>>(),
        vec![(4, "++ source text"), (5, "new"), (11, "kept")]
    );
}

#[test]
fn diff_checks_new_content_without_echoing_secrets() {
    let secret = format!("{}{}", "ghp_", "A".repeat(36));
    let patch = format!(
        "@@ -1,2 +1,5 @@\n-<<<<<<< old\n context\n+<<<<<<< new\n+breakpoint() # TODO \n+{secret}\n+last\n\\ No newline at end of file\n"
    );
    let files = [
        json!({"path":"tool.py", "diff":patch}),
        json!({"path":"notes.md", "diff":"@@ -0,0 +1 @@\n+Line with a hard break  \n"}),
    ];
    let findings = diff(&files);
    assert_eq!(
        findings.iter().map(|row| row.line).collect::<Vec<_>>(),
        vec![2, 3, 3, 3, 4, 0]
    );
    assert!(
        findings
            .iter()
            .all(|finding| !finding.body.contains(&secret))
    );
}

#[test]
fn an_old_missing_newline_does_not_count_and_binary_journal_rows_are_not_text() {
    let files = [
        json!({"path":"fixed.txt", "diff":"@@ -1 +1 @@\n-old\n\\ No newline at end of file\n+new\n"}),
        json!({"path":"deleted.txt", "diff":"--- a/deleted.txt\n+++ /dev/null\n@@ -1 +0,0 @@\n-old\n\\ No newline at end of file\n"}),
        json!({"path":"picture.png", "diff":"Binary file or saved content unavailable.\n", "size":LARGE + 1 }),
    ];
    let findings = diff(&files);
    assert_eq!(findings.len(), 2);
    assert!(
        findings
            .iter()
            .all(|finding| finding.path == "picture.png" && finding.line == 0)
    );
}

#[test]
fn formats_only_in_preview_and_reads_grouped_tool_diagnostics() {
    let root = Path::new(".");
    let args = Verb::Format.arguments(&["file with a quote and apostrophe\"'.py"], ".");
    assert_eq!(args["dry"], true);
    assert!(tool_block("py", Verb::Format, &args).contains("await py.format("));
    let result = json!({"diagnostics":[{"rule":"F401", "path":"a.py", "line":2, "message":"Unused import", "also":[{"path":"b.py", "line":8}]}]});
    let mut findings = Vec::new();
    assert!(add_tool_findings(
        "py",
        Verb::Check,
        root,
        &result,
        &mut findings
    ));
    assert_eq!(
        findings,
        vec![
            Finding::new("a.py", 2, "F401: Unused import"),
            Finding::new("b.py", 8, "F401: Unused import")
        ]
    );
    assert_eq!(worktree_path(root, "../other.py"), None);
}
