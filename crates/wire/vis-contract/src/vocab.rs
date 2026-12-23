//! The closed vocabularies of the contract as enums.
//!
//! `vis-gen` writes the lists from `contract/schema`. Match the enum. Never compare its
//! word, so there is no `Display` and no `PartialEq<str>`.
//!
//! The Council cutover removes `budget_limited`, `held` and `unknown` from the schema.
//! Do not use the variants of these words.

use serde::{Deserialize, Serialize};

macro_rules! vocabulary {
    ($($(#[$doc:meta])* $name:ident { $($variant:ident => $wire:literal,)* })*) => {$(
        $(#[$doc])*
        #[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
        pub enum $name {
            $(#[serde(rename = $wire)] $variant,)*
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
    )*};
}

include!("vocab_gen.rs");
