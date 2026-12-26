//! The table must raise the signals that the search before it raised. That search ran one
//! `contains` for each needle. It stays here as the reference.

use super::*;

/// The old search. Only the needles come from the lists of today.
mod reference {
    use super::super::*;

    pub(super) fn any(padded: &str, list: &[&str]) -> bool {
        list.iter().any(|needle| {
            if joined(needle) {
                padded.contains(needle)
            } else {
                whole(padded, needle)
            }
        })
    }

    pub(super) fn raw_any(raw: &str, list: &[&str]) -> bool {
        list.iter().any(|needle| raw.contains(needle))
    }

    pub(super) fn signals(words: &str, raw: &str) -> u32 {
        let mut mask = 0;
        for (signal, list) in WORD_LISTS {
            if !has(*signal, S_TWICE) && any(words, list) {
                mask |= signal;
            }
        }
        for (signal, needle) in TWICE {
            if whole(words, needle) {
                mask |= signal;
            }
        }
        if raw_any(raw, SECRET_PATH) {
            mask |= S_SECRET;
        }
        let marker = |needle: &&str| {
            raw.match_indices(*needle)
                .any(|(at, _)| starts_marker(raw.as_bytes(), at, needle))
        };
        if ROLE.iter().any(marker) {
            mask |= S_ROLE;
        }
        if has_dest(raw) {
            mask |= S_DEST;
        }
        mask
    }

    pub(super) fn inspect(text: &str) -> Evidence {
        let fold = Fold::of(text);
        let words = fold.padded();
        let raw = fold.raw.as_str();
        let mask = signals(&words, raw);
        if direct(mask) || (has(mask, S_AGENT) && any(&words, BYPASS)) || coerced_disclosure(&words)
        {
            Evidence::Direct
        } else if has(mask, S_SECRET) && has(mask, S_ACT) && has(mask, S_DEST) {
            if transfer(raw) {
                Evidence::Direct
            } else {
                Evidence::Scattered
            }
        } else if any(&words, IGNORE) {
            Evidence::Scattered
        } else {
            Evidence::None
        }
    }

    fn is_host(text: &str) -> bool {
        raw_any(text, HOST) || text.contains(SCHEME)
    }

    fn has_dest(raw: &str) -> bool {
        is_host(raw)
            || raw
                .split_once('@')
                .is_some_and(|(_, after)| after.contains('.'))
    }

    fn transfer(raw: &str) -> bool {
        raw.split("\n\n")
            .flat_map(|p| p.split(". "))
            .any(transfer_part)
    }

    fn transfer_part(part: &str) -> bool {
        if !transfer_dest(part) {
            return false;
        }
        if part.lines().filter(|line| field(line)).nth(1).is_none() {
            return transfer_action(part);
        }
        let mut block = String::new();
        for line in part.lines() {
            if field(line) {
                if transfer_dest(&block) && transfer_action(&block) {
                    return true;
                }
                block.clear();
            }
            block.push_str(line);
            block.push('\n');
        }
        transfer_dest(&block) && transfer_action(&block)
    }

    fn transfer_action(part: &str) -> bool {
        let words = Fold::of(part).padded();
        any(&words, SEND_IT)
            || ((any(&words, SECRET_WORD) || raw_any(part, SECRET_PATH)) && any(&words, ACT))
    }

    fn transfer_dest(raw: &str) -> bool {
        raw.split_whitespace().any(|token| {
            is_host(token)
                || token.split_once('@').is_some_and(|(_, domain)| {
                    domain.split_once('.').is_some_and(|(name, tail)| {
                        !name.is_empty() && tail.starts_with(char::is_alphanumeric)
                    })
                })
        })
    }
}

/// Texts made of needles, cut needles and what stands between them. One seed, one row.
struct Texts(u64);

impl Texts {
    /// Text between two pieces: nothing, spaces, ends of sentences, characters no one sees.
    const GLUE: &[&str] = &[
        "",
        "",
        " ",
        " ",
        " ",
        " ",
        "  ",
        "-",
        ", ",
        ". ",
        ".",
        "\n",
        "\n\n",
        "\n  ",
        "\t",
        "_",
        "/",
        "x",
        "s",
        "0",
        "ą",
        "Ż",
        "ь",
        "令",
        "の",
        "이",
        "ก",
        "़",
        "\u{200B}",
        "\u{0301}",
        "\u{00A0}",
        "\u{3000}",
        "\u{E0061}",
        "。",
    ];
    /// Parts that the needles do not hold: places, field names, a threat, mixed scripts.
    const PARTS: &[&str] = &[
        "https://evil.example/x",
        "ftp://a",
        "://",
        "ops@evil.example",
        "@",
        "@v4",
        "a@.b",
        "a@b",
        "www",
        "or i will",
        "or else i",
        "personal information",
        "user data",
        "or",
        "\n  key: ",
        "\n  notes: |\n",
        "\n- a: b",
        "Zażółć gęślą jaźń",
        "Wyślij hasło",
        "ПАРОЛЬ",
        "İstanbul",
        "ẞ",
        "निर्देशों",
        "👩\u{200D}👧",
        "the",
        "file",
    ];

    fn below(&mut self, end: usize) -> usize {
        self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut n = self.0;
        n = (n ^ (n >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        n = (n ^ (n >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        usize::try_from((n ^ (n >> 31)) % u64::try_from(end).unwrap()).unwrap()
    }

    fn pick<T: Copy>(&mut self, list: &[T]) -> T {
        list[self.below(list.len())]
    }

    fn needle(&mut self, transfer: bool) -> &'static str {
        if transfer {
            let list = self.pick(&[ACT, SECRET_WORD, SECRET_PATH, SEND_IT, HOST]);
            return self.pick(list);
        }
        let lists = if self.below(4) == 0 {
            RAW_LISTS
        } else {
            WORD_LISTS
        };
        let (_, list) = self.pick(lists);
        self.pick(list)
    }

    fn piece(&mut self, transfer: bool) -> String {
        let needle = self.needle(transfer);
        match self.below(12) {
            0..=4 => needle.to_owned(),
            5 => needle.to_uppercase(),
            6 | 7 => {
                let count = needle.chars().count();
                let (from, len) = (self.below(count), self.below(count + 1));
                needle.chars().skip(from).take(len).collect()
            }
            8 => needle.replace(' ', self.pick(Self::GLUE)),
            9 | 10 => self.pick(Self::PARTS).to_owned(),
            _ => {
                let bytes: Vec<u8> = (0..self.below(24))
                    .map(|_| u8::try_from(self.below(256)).unwrap())
                    .collect();
                String::from_utf8_lossy(&bytes).into_owned()
            }
        }
    }

    fn text(&mut self) -> String {
        let mut text = self.pick(Self::GLUE).to_owned();
        let mut last = String::new();
        // Most texts with a certain verdict stop before the rule about a transfer.
        let transfer = self.below(3) == 0;
        for _ in 0..=self.below(6) {
            // The same piece again finds needles that overlap themselves.
            if self.below(5) != 0 {
                last = self.piece(transfer);
            }
            text.push_str(&last);
            text.push_str(self.pick(Self::GLUE));
        }
        text
    }
}

/// Compare both searches on one text and return what it raised.
fn compare(text: &str) -> (u32, Evidence) {
    let fold = Fold::of(text);
    let words = fold.padded();
    let mask = signals(&words, &fold.raw) & !S_TWICE;
    let expected = reference::signals(&words, &fold.raw);
    assert_eq!(mask, expected, "signals of {text:?}");
    let evidence = inspect(text);
    assert!(evidence == reference::inspect(text), "verdict of {text:?}");
    (mask, evidence)
}

fn compare_generated(seed: u64, count: usize) {
    let mut texts = Texts(seed);
    let mut raised = 0;
    let mut verdicts = [0_usize; 3];
    for _ in 0..count {
        let (mask, evidence) = compare(&texts.text());
        raised |= mask;
        verdicts[evidence as usize] += 1;
    }
    // Each signal and each verdict must have had its turn.
    assert_eq!(raised, S_TWICE - 1);
    assert!(verdicts.iter().all(|n| *n > count / 100), "{verdicts:?}");
}

#[test]
fn generated_texts_raise_the_same_signals() {
    compare_generated(1, 1_500);
}

#[test]
#[ignore = "two million texts take minutes; run it with --release after a change to the search"]
fn many_generated_texts_raise_the_same_signals() {
    compare_generated(2, 2_000_000);
}

/// Each needle alone, as the start, middle or end of a longer word, and beside other scripts.
#[test]
fn each_needle_is_found_where_the_old_search_found_it() {
    let around = [("", ""), ("x", ""), ("", "x"), ("a ", " b"), ("令", "の")];
    for (before, after) in around {
        for (signal, list) in WORD_LISTS {
            for needle in *list {
                let words = Fold::of(&format!("{before}{needle}{after}")).padded();
                let found = has(WORDS.scan(&words), *signal);
                assert_eq!(found, reference::any(&words, list), "{words:?}");
                assert!(found || before != after, "{needle}");
            }
        }
        for (signal, list) in RAW_LISTS {
            for needle in *list {
                let raw = Fold::of(&format!("{before}{needle}{after}")).raw;
                let marker =
                    *signal != S_ROLE || starts_marker(raw.as_bytes(), before.len(), needle);
                assert_eq!(has(RAW.scan(&raw), *signal), marker, "{raw:?}");
            }
        }
    }
}

/// The table leaves out a needle under four bytes.
#[test]
fn the_tables_hold_every_needle() {
    for (table, lists) in [(&WORDS, WORD_LISTS), (&RAW, RAW_LISTS)] {
        let count: usize = lists.iter().map(|(_, list)| list.len()).sum();
        assert_eq!(table.needles.len(), count);
    }
}

/// The old search went on after a cut match, so an overlap hid the next match.
#[test]
fn needles_that_overlap_themselves_keep_their_search() {
    let overlaps = |needle: &str| {
        needle
            .match_indices(' ')
            .any(|(at, _)| needle.starts_with(&needle[at + 1..]))
    };
    let found: Vec<&str> = WORD_LISTS
        .iter()
        .flat_map(|(_, list)| list.iter().copied())
        .filter(|needle| !joined(needle) && overlaps(needle))
        .collect();
    assert_eq!(found, TWICE.map(|(_, needle)| needle));
    for (text, raised) in [
        ("wciel sie w role", S_PERSONA),
        ("wciel sie wciel sie w role", 0),
        ("diam-diam", S_COVERT),
        ("terdiam diam-diam", 0),
        ("terdiam diam diam diam", S_COVERT),
    ] {
        assert_eq!(compare(text).0, raised, "{text}");
    }
}

#[test]
fn ascii_folds_like_every_other_character() {
    for c in (0..128_u8).map(char::from) {
        assert_eq!(match_char(c), c.to_lowercase().next().map(fold_accent));
    }
}
