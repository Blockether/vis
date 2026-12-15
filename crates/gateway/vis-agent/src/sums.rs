//! `SHA256SUMS` of a release and SHA-256 of files.
use ring::digest;
use std::{
    fs,
    io::{self, Read},
    path::Path,
};

/// The rows of a `SHA256SUMS` file: lower-case hash and asset name.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Sums(Vec<(String, String)>);

impl Sums {
    pub(crate) fn parse(text: &str) -> Self {
        Self(
            text.lines()
                .filter_map(|line| {
                    let (hash, name) = line.trim().split_once(char::is_whitespace)?;
                    let name = name.trim_start();
                    let name = name.strip_prefix('*').unwrap_or(name);
                    let hash = hash.to_ascii_lowercase();
                    (hash.len() == 64 && hash.bytes().all(|b| b.is_ascii_hexdigit()))
                        .then(|| (hash, name.to_owned()))
                })
                .collect(),
        )
    }

    /// The hash of `name`. A name listed twice with two hashes has none.
    pub(crate) fn get(&self, name: &str) -> Option<&str> {
        let mut found = self.0.iter().filter(|(_, n)| n == name).map(|(h, _)| h);
        let first = found.next()?;
        found.all(|other| other == first).then_some(first.as_str())
    }

    pub(crate) fn names(&self) -> impl Iterator<Item = &str> {
        self.0.iter().map(|(_, name)| name.as_str())
    }

    /// The archive of an edition and target: `<edition>-<version>-<target><ext>`.
    /// The version starts with a digit, so `vis-` does not match `vis-agent-`.
    pub(crate) fn archive(&self, edition: &str, target: &str, extension: &str) -> Option<String> {
        let prefix = format!("{edition}-");
        let suffix = format!("-{target}{extension}");
        let mut found = self.names().filter(|name| {
            name.strip_prefix(&prefix)
                .and_then(|rest| rest.strip_suffix(&suffix))
                .is_some_and(|version| {
                    version.bytes().next().is_some_and(|b| b.is_ascii_digit())
                        && crate::track::version_valid(version)
                })
        });
        let first = found.next()?;
        found.next().is_none().then(|| first.to_owned())
    }
}

pub(crate) fn sha256_reader(mut reader: impl Read) -> io::Result<String> {
    let mut context = digest::Context::new(&digest::SHA256);
    let mut buffer = vec![0; 64 * 1024];
    loop {
        let read = reader.read(&mut buffer)?;
        let Some(chunk) = buffer.get(..read) else {
            break;
        };
        if chunk.is_empty() {
            break;
        }
        context.update(chunk);
    }
    Ok(hex(context.finish().as_ref()))
}

pub(crate) fn sha256_file(path: &Path) -> io::Result<String> {
    sha256_reader(fs::File::open(path)?)
}

pub(crate) fn hex(bytes: &[u8]) -> String {
    use std::fmt::Write as _;
    bytes.iter().fold(String::new(), |mut out, byte| {
        let _ = write!(out, "{byte:02x}");
        out
    })
}

/// Stop unless `file` has the hash that `SHA256SUMS` lists for `name`.
pub(crate) fn verify(sums: &Sums, name: &str, file: &Path) -> io::Result<()> {
    let expected = sums.get(name).ok_or_else(|| {
        io::Error::other(format!(
            "the release SHA256SUMS has no entry for {name}\n  Installation unchanged."
        ))
    })?;
    let actual = sha256_file(file)?;
    if actual != expected {
        return Err(io::Error::other(format!(
            "checksum mismatch for {name}\n  Expected {expected}\n  Received {actual}\n  Installation unchanged. Retry; report it if the mismatch stays."
        )));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    const A: &str = "aa00000000000000000000000000000000000000000000000000000000000000";
    const B: &str = "BB00000000000000000000000000000000000000000000000000000000000000";

    #[test]
    fn parse_both_forms_and_find_the_archive() {
        let sums = Sums::parse(&format!(
            "{A}  vis-0.2.0-x86_64-unknown-linux-gnu.tar.gz\n{B} *vis-0.2.0-aarch64-apple-darwin.tar.gz\nbad line\n{A}  vis-agent-aarch64-apple-darwin\n"
        ));
        assert_eq!(
            sums.get("vis-0.2.0-aarch64-apple-darwin.tar.gz"),
            Some(B.to_ascii_lowercase().as_str())
        );
        let target = "aarch64-apple-darwin";
        assert_eq!(
            sums.archive("vis", target, ".tar.gz").as_deref(),
            Some("vis-0.2.0-aarch64-apple-darwin.tar.gz")
        );
        assert_eq!(
            sums.archive("vis", "x86_64-unknown-linux-gnu", ".tar.gz")
                .as_deref(),
            Some("vis-0.2.0-x86_64-unknown-linux-gnu.tar.gz")
        );
        assert_eq!(sums.archive("vis", target, ".zip"), None);
    }

    #[test]
    fn a_name_with_two_hashes_has_none() {
        let sums = Sums::parse(&format!("{A}  x\n{B}  x\n"));
        assert_eq!(sums.get("x"), None);
        let sums = Sums::parse(&format!("{A}  x\n{A}  x\n"));
        assert_eq!(sums.get("x"), Some(A));
    }

    #[test]
    fn sha256_of_known_input() {
        assert_eq!(
            sha256_reader(&b"abc"[..]).unwrap(),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
    }
}
