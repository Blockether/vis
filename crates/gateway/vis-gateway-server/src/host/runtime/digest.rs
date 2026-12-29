//! Hash runtime package bytes with the native TLS backend.

use ring::digest::{Context, SHA256};
use std::{fmt::Write, io};
use vis_tools::worker::host::PackageDigestInput;

pub(super) fn sha256(input: PackageDigestInput<'_>) -> io::Result<String> {
    let mut hash = Context::new(&SHA256);
    input.feed(&mut |bytes| hash.update(bytes))?;
    let mut hex = String::with_capacity(64);
    for byte in hash.finish().as_ref() {
        let _ = write!(hex, "{byte:02x}");
    }
    Ok(hex)
}
