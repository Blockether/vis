//! Load the prompt parts together and keep the original UTF-8 bytes.

use std::sync::LazyLock;

const PARTS: [usize; 4] = [
    include_bytes!("../../../../contract/engine/prompts/common-cli.txt").len(),
    include_bytes!("../../../../contract/engine/prompts/common-interactive.txt").len(),
    crate::goal::RULES.len(),
    crate::goal::CONTINUATION.len(),
];
const ENDS: [usize; 5] = [
    0,
    PARTS[0],
    PARTS[0] + PARTS[1],
    PARTS[0] + PARTS[1] + PARTS[2],
    PARTS[0] + PARTS[1] + PARTS[2] + PARTS[3],
];
#[expect(
    clippy::expect_used,
    reason = "the compressed prompts are embedded at compile time and a test reads them"
)]
static TEXT: LazyLock<String> = LazyLock::new(|| {
    let bytes = vis_codec::compression::decompress(include_bytes!("prompts.gen.txt.zst"), ENDS[4])
        .expect("compressed engine prompts");
    String::from_utf8(bytes).expect("engine prompts UTF-8")
});

pub(crate) fn common(interactive: bool) -> &'static str {
    get(usize::from(interactive))
}

pub(crate) fn goal_rules() -> &'static str {
    get(2)
}

pub(crate) fn goal_continuation() -> &'static str {
    get(3)
}

fn get(index: usize) -> &'static str {
    match ENDS.get(index..index + 2) {
        Some(&[start, end]) => TEXT.get(start..end).unwrap_or_default(),
        _ => "",
    }
}

#[cfg(test)]
#[test]
fn prompt_parts_match_the_original_text() {
    for (index, text) in [
        include_str!("../../../../contract/engine/prompts/common-cli.txt"),
        include_str!("../../../../contract/engine/prompts/common-interactive.txt"),
        crate::goal::RULES,
        crate::goal::CONTINUATION,
    ]
    .into_iter()
    .enumerate()
    {
        assert_eq!(get(index), text);
    }
}
