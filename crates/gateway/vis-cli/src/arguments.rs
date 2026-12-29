use crate::Name;

/// The options and arguments of one command, in the order of the command line.
#[derive(Default, PartialEq, Eq)]
pub struct Arguments {
    /// The words after the command, for commands that read them themselves.
    pub raw: Vec<String>,
    given: Vec<(Name, Option<String>)>,
}

/// Values can be secret.
impl std::fmt::Debug for Arguments {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Arguments")
            .field("argument_count", &self.raw.len())
            .finish_non_exhaustive()
    }
}

impl Arguments {
    pub(crate) fn from_raw(raw: Vec<String>) -> Self {
        Self {
            raw,
            given: Vec::new(),
        }
    }

    /// Add an option. The last value of a name counts.
    pub fn give(&mut self, name: Name, value: Option<String>) {
        self.given.push((name, value));
    }

    /// Add words to the value that `name` has.
    pub(crate) fn extend(&mut self, name: Name, words: &str) {
        match self.given.iter_mut().rfind(|(given, _)| *given == name) {
            Some((_, Some(text))) => {
                text.push(' ');
                text.push_str(words);
            }
            _ => self.give(name, Some(words.to_owned())),
        }
    }

    /// If the command line has the name.
    pub fn flag(&self, name: Name) -> bool {
        self.given.iter().any(|(given, _)| *given == name)
    }

    pub fn value(&self, name: Name) -> Option<&str> {
        let (_, value) = self.given.iter().rfind(|(given, _)| *given == name)?;
        value.as_deref()
    }

    /// Each value of an option that can occur more than once.
    pub fn repeated(&self, name: Name) -> impl Iterator<Item = &str> {
        self.given
            .iter()
            .filter(move |(given, _)| *given == name)
            .filter_map(|(_, value)| value.as_deref())
    }
}
