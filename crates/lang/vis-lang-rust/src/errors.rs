use vis_extension::Error;

pub fn failed(message: impl Into<String>) -> Error {
    Error::fault("rust-tool-failed", message, None)
}
