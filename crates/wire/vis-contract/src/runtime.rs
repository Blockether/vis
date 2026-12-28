//! The words that a runtime gives to the wire. `vis-gen` writes the types from
//! `contract/schema/runtime.json`.

include!("runtime_gen.rs");

impl FileErrorEnvelope {
    pub fn new(kind: FileErrorKind, message: impl Into<String>) -> Self {
        Self {
            vis_file_error__: FileError {
                kind,
                message: message.into(),
            },
        }
    }
}

impl PrintEnvelope {
    /// The value of a call that prints nothing.
    pub fn silent(value: impl Into<crate::open::Any>) -> Self {
        Self {
            vis_print__: None,
            value: Some(value.into()),
        }
    }
}

impl ToolParameter {
    /// An argument that a call gives by its place or by its name.
    pub fn new(name: impl Into<String>, required: bool) -> Self {
        Self {
            name: name.into(),
            kind: ToolParameterKind::PositionalOrKeyword,
            required,
        }
    }
}
