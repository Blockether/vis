use std::fmt;

/// The result of one store operation.
pub type Result<T, E = Error> = std::result::Result<T, E>;

/// Why a write lost against another write. The caller can read again and retry.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Conflict {
    /// A row with the same key exists, or a reference has no target.
    Constraint,
    /// The caller read an older revision than the stored one.
    StaleRevision,
    /// The session already runs a turn.
    TurnRunning,
}

impl Conflict {
    fn message(self) -> &'static str {
        match self {
            Self::Constraint => "The write breaks a store constraint.",
            Self::StaleRevision => "Stale settings revision.",
            Self::TurnRunning => "turn-already-running",
        }
    }
}

/// A failed store operation.
#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    /// The store is closed.
    Closed,
    /// The write lost against another write.
    Conflict(Conflict),
    /// The store refuses the input or the stored state does not allow the operation.
    Invalid(&'static str),
    /// A stored or given value has an encoding that the store cannot read.
    Codec(Box<dyn std::error::Error + Send + Sync>),
    /// A file operation failed.
    Io(std::io::Error),
    /// The backend failed, for example an SQLite error or a schema mismatch.
    Backend(Box<dyn std::error::Error + Send + Sync>),
}

impl Error {
    /// Wrap a backend failure.
    #[cold]
    pub fn backend(error: impl std::error::Error + Send + Sync + 'static) -> Self {
        Self::Backend(Box::new(error))
    }

    /// Whether another write won. The caller can read again and retry.
    pub fn is_conflict(&self) -> bool {
        matches!(self, Self::Conflict(_))
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Closed => f.write_str("The store is closed."),
            Self::Conflict(conflict) => f.write_str(conflict.message()),
            Self::Invalid(message) => f.write_str(message),
            Self::Codec(error) | Self::Backend(error) => error.fmt(f),
            Self::Io(error) => error.fmt(f),
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Codec(error) | Self::Backend(error) => Some(error.as_ref()),
            Self::Io(error) => Some(error),
            Self::Closed | Self::Conflict(_) | Self::Invalid(_) => None,
        }
    }
}

impl From<Conflict> for Error {
    fn from(conflict: Conflict) -> Self {
        Self::Conflict(conflict)
    }
}

impl From<std::io::Error> for Error {
    fn from(error: std::io::Error) -> Self {
        Self::Io(error)
    }
}

impl From<serde_json::Error> for Error {
    #[cold]
    fn from(error: serde_json::Error) -> Self {
        Self::Codec(Box::new(error))
    }
}

impl From<vis_codec::storage::Error> for Error {
    #[cold]
    fn from(error: vis_codec::storage::Error) -> Self {
        Self::Codec(Box::new(error))
    }
}

impl From<vis_codec::wire::Error> for Error {
    #[cold]
    fn from(error: vis_codec::wire::Error) -> Self {
        Self::Codec(Box::new(error))
    }
}
