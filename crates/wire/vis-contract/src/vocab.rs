//! The closed word lists of the contract as enums.
//!
//! `vis-gen` writes the lists from `contract/schema` into the module of their file. Match the
//! enum. Never compare its word, so there is no `Display` and no `PartialEq<str>`.

/// A closed word list, for code that reads one without knowing which.
pub trait Vocabulary: Copy + 'static {
    const ALL: &'static [Self];

    #[must_use]
    fn wire(self) -> &'static str;

    /// `None` for a word that the contract does not have.
    #[must_use]
    fn from_wire(text: &str) -> Option<Self>;
}

/// A closed word list as an enum, with `ALL`, `wire()` and `from_wire()`.
#[macro_export]
macro_rules! vocabulary {
    ($($(#[$doc:meta])* $name:ident {
        $($(#[$word:meta])* $variant:ident => $wire:literal,)*
    })*) => {$(
        $(#[$doc])*
        #[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
        pub enum $name {
            $($(#[$word])* #[serde(rename = $wire)] $variant,)*
        }

        impl $name {
            pub const ALL: &[Self] = &[$(Self::$variant,)*];

            /// The word on the wire and in SQL.
            #[must_use]
            pub const fn wire(self) -> &'static str {
                match self {
                    $(Self::$variant => $wire,)*
                }
            }

            /// `None` for a word that the contract does not have.
            #[must_use]
            pub fn from_wire(text: &str) -> Option<Self> {
                match text {
                    $($wire => Some(Self::$variant),)*
                    _ => None,
                }
            }
        }

        impl $crate::vocab::Vocabulary for $name {
            const ALL: &'static [Self] = Self::ALL;

            fn wire(self) -> &'static str {
                Self::wire(self)
            }

            fn from_wire(text: &str) -> Option<Self> {
                Self::from_wire(text)
            }
        }
    )*};
}

pub(crate) use crate::vocabulary;
