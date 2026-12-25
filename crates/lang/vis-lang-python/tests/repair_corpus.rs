//! The Python repair corpus: broken source and the repair that it must get.

use serde::Deserialize;
use vis_lang_python::repair;

#[derive(Deserialize)]
struct Case {
    name: String,
    source: String,
    /// The repaired source: the byte offset, how many bytes go, and the text that comes.
    /// Without it the source stays as it is.
    edit: Option<(usize, usize, String)>,
    fixes: Vec<String>,
    problems: Vec<String>,
}

impl Case {
    fn repaired(&self) -> String {
        let mut text = self.source.clone();
        if let Some((at, gone, new)) = &self.edit {
            text.replace_range(*at..at + gone, new);
        }
        text
    }

    /// What the repair does another way, or none.
    fn difference(&self) -> Option<String> {
        let result = repair::repair(&self.source);
        let problems: Vec<_> = result.problems.iter().map(|p| p.message.clone()).collect();
        let is_same = result.source == self.repaired()
            && result.changed == self.edit.is_some()
            && result.notes() == self.fixes
            && problems == self.problems;
        (!is_same).then(|| {
            let (name, notes) = (&self.name, result.notes());
            let source = &result.source;
            format!("{name}:\n  source {source:?}\n  notes {notes:?}\n  problems {problems:?}")
        })
    }
}

#[test]
fn every_corpus_case_keeps_its_answer() {
    let cases: Vec<Case> =
        serde_json::from_str(include_str!("fixtures/repair_corpus.json")).unwrap();
    let different: Vec<_> = cases.iter().filter_map(Case::difference).take(25).collect();
    assert!(different.is_empty(), "{}", different.join("\n"));
}
