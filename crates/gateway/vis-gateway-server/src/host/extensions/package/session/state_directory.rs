//! Give an installed package only its own persistent directory.

use super::*;
use std::path::Component;

pub(super) struct Directory {
    home: PathBuf,
    relative: PathBuf,
}

impl Directory {
    pub(super) fn for_package(
        home: &Path,
        runtime: &str,
        layer: PackageLayer,
        directory: &Path,
        name: &str,
    ) -> io::Result<Self> {
        let component = |value: &str| {
            matches!(Path::new(value).components().next(), Some(Component::Normal(part))
                if part == value)
        };
        if !component(runtime) || !component(name) {
            return Err(bad("Invalid extension state directory name."));
        }
        // Use the reference wire bytes, including escaped slashes and Unicode.
        let scope = vis_codec::wire::canonical_json_str(&json!([layer, text(directory)?]));
        let key = vis_codec::etag::sha256_hex(scope.as_bytes());
        Ok(Self {
            home: home.to_owned(),
            relative: Path::new("extension-state")
                .join(runtime)
                .join(key)
                .join(name),
        })
    }

    pub(super) fn open(self) -> io::Result<String> {
        let mut path = self.home;
        for part in self.relative.components() {
            path.push(part);
            match fs::DirBuilder::new().mode(0o700).create(&path) {
                Ok(()) => (),
                Err(error) if error.kind() == ErrorKind::AlreadyExists => (),
                Err(error) => return Err(error),
            }
            // Never mount a link or an alias instead of the selected directory.
            real_dir(&path)?;
        }
        Ok(text(&path)?.to_owned())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn installed_state_scope_uses_the_pinned_json_bytes() {
        let dir = Directory::for_package(
            Path::new("state"),
            "example",
            PackageLayer::Project,
            Path::new("/work/café/.vis/extensions"),
            "sample",
        )
        .unwrap();
        assert_eq!(
            dir.relative,
            Path::new("extension-state")
                .join("example")
                .join("ab6fe5186defa84b69db9a5489e239d47a8e1a124efa7123dcbe7baf740a12d5")
                .join("sample")
        );
    }
}
