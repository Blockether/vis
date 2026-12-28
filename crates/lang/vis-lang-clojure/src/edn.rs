//! The part of EDN that a `deps.edn` needs: its maps, words and strings.

use std::{iter::Peekable, str::Chars};

/// How deep a value can be. A deeper one is left out, so a bad file cannot fill the stack.
const DEPTH: u8 = 64;

/// One EDN value.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Edn {
    Map(Vec<(Edn, Edn)>),
    /// A list, a vector or a set.
    Items(Vec<Edn>),
    Text(String),
    /// A keyword with its colon, a symbol, a number or a character.
    Word(String),
}

impl Edn {
    /// The first value of `text`. A broken text gives what was read before the fault.
    #[must_use]
    pub fn read(text: &str) -> Option<Self> {
        value(&mut text.chars().peekable(), DEPTH)
    }

    /// The value of the keyword `key` in this map.
    #[must_use]
    pub fn get(&self, key: &str) -> Option<&Self> {
        let found = self.entries().iter().find(|(name, _)| name.word() == key);
        found.map(|(_, value)| value)
    }

    /// The entries of a map. Another value has none.
    #[must_use]
    pub fn entries(&self) -> &[(Self, Self)] {
        match self {
            Self::Map(entries) => entries,
            Self::Items(_) | Self::Text(_) | Self::Word(_) => &[],
        }
    }

    /// The values of a list, a vector or a set. Another value has none.
    #[must_use]
    pub fn items(&self) -> &[Self] {
        match self {
            Self::Items(items) => items,
            Self::Map(_) | Self::Text(_) | Self::Word(_) => &[],
        }
    }

    /// The word, or nothing for another value.
    #[must_use]
    pub fn word(&self) -> &str {
        match self {
            Self::Word(word) => word,
            Self::Map(_) | Self::Items(_) | Self::Text(_) => "",
        }
    }

    /// The string, or nothing for another value.
    #[must_use]
    pub fn text(&self) -> &str {
        match self {
            Self::Text(text) => text,
            Self::Map(_) | Self::Items(_) | Self::Word(_) => "",
        }
    }
}

type Reader<'a> = Peekable<Chars<'a>>;

/// The next value, or `None` at the end of the text or of the open collection.
fn value(from: &mut Reader<'_>, depth: u8) -> Option<Edn> {
    let depth = depth.checked_sub(1)?;
    loop {
        match from.next_if(|char| !")]}".contains(*char))? {
            ';' => while from.next_if(|char| *char != '\n').is_some() {},
            '"' => return Some(Edn::Text(text(from))),
            '(' | '[' => return Some(Edn::Items(items(from, depth))),
            '{' => return Some(Edn::Map(pairs(items(from, depth)))),
            '#' => match from.peek()? {
                // A set and a regular expression read as a list and a string.
                '{' => {
                    from.next();
                    return Some(Edn::Items(items(from, depth)));
                }
                '"' => {}
                '_' => {
                    from.next();
                    value(from, depth)?;
                }
                // The tag has no meaning here, and its value does.
                _ => drop(word(from)),
            },
            // The metadata comes before its value.
            '^' => drop(value(from, depth)?),
            '\\' => {
                let first = from.next()?;
                return Some(Edn::Word(format!("\\{first}{}", word(from))));
            }
            char if char == ',' || char == '\'' || char.is_whitespace() => {}
            char => return Some(Edn::Word(format!("{char}{}", word(from)))),
        }
    }
}

/// All values up to the end of the open collection.
fn items(from: &mut Reader<'_>, depth: u8) -> Vec<Edn> {
    let items = std::iter::from_fn(|| value(from, depth)).collect();
    from.next();
    items
}

fn pairs(items: Vec<Edn>) -> Vec<(Edn, Edn)> {
    let mut items = items.into_iter();
    std::iter::from_fn(|| items.next().zip(items.next())).collect()
}

fn word(from: &mut Reader<'_>) -> String {
    let is_part = |char: &char| !char.is_whitespace() && !"\",;(){}[]".contains(*char);
    std::iter::from_fn(|| from.next_if(is_part)).collect()
}

/// The rest of a string after its first quote.
fn text(from: &mut Reader<'_>) -> String {
    let mut text = String::new();
    while let Some(char) = from.next().filter(|char| *char != '"') {
        // The letter after a backslash stays as it is: a path needs no other escape.
        text.extend(if char == '\\' {
            from.next()
        } else {
            Some(char)
        });
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_file_reads_as_its_maps_words_and_strings() {
        let read = Edn::read(
            r#";; {:a "comment"}
            {:a ^:replace {}, :b #{x "y \"z\""} #_ {:c 1} :d [\} #inst "now" #"re" 'q] :e}"#,
        )
        .unwrap();
        assert_eq!(read.entries().len(), 3);
        assert_eq!(read.get(":a").unwrap(), &Edn::Map(vec![]));
        assert_eq!(read.get(":b").unwrap().items()[1].text(), "y \"z\"");
        let list = read.get(":d").unwrap().items();
        assert_eq!((list[0].word(), list[1].text()), ("\\}", "now"));
        assert_eq!((list[2].text(), list[3].word()), ("re", "q"));
        assert!(read.get(":c").is_none());
    }

    #[test]
    fn a_broken_or_deep_file_is_no_fault() {
        for text in ["", "}", "{:a", "\"a", "#", "\\", "^", "{:a [1 2"] {
            let _ = Edn::read(text);
        }
        assert!(Edn::read(&"[".repeat(1_000_000)).is_some());
        assert_eq!(
            Edn::read("{:a [1")
                .unwrap()
                .get(":a")
                .unwrap()
                .items()
                .len(),
            1
        );
    }
}
