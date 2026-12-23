//! Load the prompt parts together and keep the original UTF-8 bytes.

use std::sync::LazyLock;

const PARTS: [usize; 3] = [
    include_bytes!("../../../../contract/engine/prompts/common.txt").len(),
    crate::goal::RULES.len(),
    crate::goal::CONTINUATION.len(),
];
const ENDS: [usize; 4] = [
    0,
    PARTS[0],
    PARTS[0] + PARTS[1],
    PARTS[0] + PARTS[1] + PARTS[2],
];
#[expect(
    clippy::expect_used,
    reason = "the compressed prompts are embedded at compile time and a test reads them"
)]
static TEXT: LazyLock<String> = LazyLock::new(|| {
    let bytes = vis_codec::compression::decompress(include_bytes!("prompts.gen.txt.zst"), ENDS[3])
        .expect("compressed engine prompts");
    String::from_utf8(bytes).expect("engine prompts UTF-8")
});

pub(crate) fn common() -> &'static str {
    get(0)
}

pub(crate) fn goal_rules() -> &'static str {
    get(1)
}

pub(crate) fn goal_continuation() -> &'static str {
    get(2)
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
        include_str!("../../../../contract/engine/prompts/common.txt"),
        crate::goal::RULES,
        crate::goal::CONTINUATION,
    ]
    .into_iter()
    .enumerate()
    {
        assert_eq!(get(index), text);
    }
}
