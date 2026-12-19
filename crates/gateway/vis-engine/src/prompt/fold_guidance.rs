use super::*;

// FOLD-18 controls: b692ea3 prompt.clj:399-403 (runtime syntax adapted)
// and d1caf98ca2 prompt.rs. Only the revised text ships.
const HISTORICAL: &str = include_str!("fold_guidance/clojure.txt");
const BASELINE: &str = include_str!("fold_guidance/baseline.txt");
const REVISED: &str = include_str!("fold_guidance/revised.txt");

#[test]
fn fold_guidance_changes_only_the_fold_part() {
    for audience in [Audience::Leader, Audience::Subagent] {
        for interactive in [false, true] {
            let mut runtime = Runtime::default();
            let render = |r: &Runtime| assemble(&PromptInput::default(), r, audience, interactive);
            let plain = render(&runtime);
            assert!(
                !plain
                    .iter()
                    .flat_map(|s| &s.parts)
                    .any(|p| p.owner == "context:fold")
            );
            for template in [
                r#"`await fold_session({scope}, "Summary of completed work")` inside `py3`"#,
                "show(fold({scope}, gist))",
            ] {
                runtime.presentation.fold_call = Some(template.into());
                let prompt = render(&runtime);
                let text = whole(&prompt);
                let parts: Vec<_> = prompt
                    .iter()
                    .flat_map(|s| &s.parts)
                    .filter(|p| p.owner == "context:fold")
                    .collect();
                assert_eq!(parts.len(), 1);
                let span = template.replace("{scope}", r#""t2/i1-i4""#);
                let prefix = template.replace("{scope}", r#""-t3/i7""#);
                let revised = REVISED.replace("{example}", &span);
                assert_eq!(parts[0].content, revised);
                assert_eq!(text.matches(&revised).count(), 1);
                for (fixture, example) in
                    [(HISTORICAL, &prefix), (BASELINE, &span), (REVISED, &span)]
                {
                    let guidance = fixture.replace("{example}", example);
                    let arm = text.replace(&revised, &guidance);
                    assert_eq!(arm.matches(example).count(), 1);
                    assert_eq!(arm.replace(&format!("\n\n{guidance}"), ""), whole(&plain));
                }
            }
        }
    }
}
