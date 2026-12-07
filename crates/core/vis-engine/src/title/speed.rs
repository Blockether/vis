//! The speed rank of a model, as svar `infer-model-metadata` gives it: the
//! `KNOWN_MODEL_METADATA` table first, then a guess from the name.

/// svar `KNOWN_MODEL_METADATA` `:speed`: 3 fast, 2 medium, 1 slow.
const KNOWN: [(&str, u8); 45] = [
    ("gpt-4o", 2),
    ("gpt-4.1", 2),
    ("gpt-5", 2),
    ("gpt-5-mini", 3),
    ("gpt-5.1", 2),
    ("gpt-5.1-codex", 2),
    ("gpt-5.1-codex-mini", 3),
    ("gpt-5.1-codex-max", 2),
    ("gpt-5.3-codex", 2),
    ("gpt-5.3-codex-spark", 3),
    ("gpt-5.4", 2),
    ("gpt-5.4-mini", 3),
    ("gpt-5.5", 3),
    ("gpt-5.6-sol", 2),
    ("claude-fable-5", 1),
    ("claude-mythos-5", 1),
    ("claude-opus-5", 1),
    ("claude-opus-4-8", 1),
    ("claude-opus-4-7", 1),
    ("claude-opus-4-6", 1),
    ("claude-opus-4-5", 1),
    ("claude-sonnet-4", 2),
    ("claude-sonnet-4-6", 2),
    ("claude-sonnet-5", 2),
    ("claude-sonnet-4-5", 2),
    ("claude-sonnet-4-20250514", 2),
    ("claude-haiku-4-5", 3),
    ("gemini-2.5-pro", 2),
    ("gemini-2.5-flash", 3),
    ("gemini-3-flash-preview", 3),
    ("gemini-3-pro-preview", 2),
    ("gemini-3.1-pro-preview", 2),
    ("gemini-2.0-flash", 3),
    ("grok-code-fast-1", 3),
    ("glm-4.6", 2),
    ("glm-4.6v", 2),
    ("glm-4.7", 2),
    ("glm-5.1", 2),
    ("glm-5.2", 2),
    ("glm-5-turbo", 3),
    ("glm-5v-turbo", 3),
    ("deepseek-v3", 2),
    ("deepseek-v3.2", 2),
    ("deepseek-chat", 2),
    ("deepseek-reasoner", 1),
];

/// Replace `from` between two digits with `to`, as svar `model-key-variants`.
fn swap_separator(name: &str, from: char, to: char) -> String {
    let chars: Vec<char> = name.chars().collect();
    chars
        .iter()
        .enumerate()
        .map(|(i, &c)| {
            let digit = |j: Option<usize>| {
                j.and_then(|j| chars.get(j))
                    .is_some_and(char::is_ascii_digit)
            };
            if c == from && digit(i.checked_sub(1)) && digit(i.checked_add(1)) {
                to
            } else {
                c
            }
        })
        .collect()
}

fn guess(name: &str) -> u8 {
    let m = name.to_lowercase();
    let any = |words: &[&str]| words.iter().any(|w| m.contains(w));
    if any(&["mini", "haiku", "flash", "lite", "small", "nano"]) {
        3
    } else if any(&["reasoner", "thinking", "opus", "frontier"]) {
        1
    } else {
        2
    }
}

/// The speed rank of `name`: higher is faster.
pub(super) fn rank(name: &str) -> u8 {
    [
        name.to_owned(),
        swap_separator(name, '.', '-'),
        swap_separator(name, '-', '.'),
    ]
    .iter()
    .find_map(|key| KNOWN.iter().find(|(k, _)| k == key).map(|(_, s)| *s))
    .unwrap_or_else(|| guess(name))
}
