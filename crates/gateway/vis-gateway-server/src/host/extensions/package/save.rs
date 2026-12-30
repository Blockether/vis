//! Save an approved source without replacing unrelated project YAML.

use super::{bad, expand, record::Declared};
use crate::discovery;
use crate::server::Canonical;
use serde::Deserialize;
use serde_json::Value;
use std::{
    collections::BTreeMap,
    io,
    path::{Path, PathBuf},
};
use vis_config::{
    document::{self, Key},
    yaml,
};

pub(super) struct Save {
    project: bool,
    lock: PathBuf,
    snapshots: Vec<(PathBuf, Option<String>)>,
    selected: usize,
    raw: Value,
}

impl Save {
    pub(super) fn prepare(home: &Path, root: &Path, project: bool) -> io::Result<Self> {
        let lock = home.join("state.yml.lock");
        let mut paths = if project {
            vec![root.join("vis.yml"), root.join("vis.yaml")]
        } else {
            vec![home.join("state.yml")]
        };
        let overlay = root.join(".vis");
        if project && overlay.canonical().ok().as_deref() != Some(home) {
            paths.extend([overlay.join("config.yml"), overlay.join("config.yaml")]);
        }
        let snapshots = paths
            .into_iter()
            .map(|p| {
                let text = read(&p)?;
                if let Some(text) = &text {
                    document(text)?;
                }
                Ok((p, text))
            })
            .collect::<io::Result<Vec<_>>>()?;
        let has_text = |i: usize| snapshots.get(i).is_some_and(|s| s.1.is_some());
        let selected = usize::from(project && !has_text(0) && has_text(1));
        let original = snapshots
            .get(selected)
            .and_then(|s| s.1.as_deref())
            .unwrap_or("");
        let raw = document(original)?;
        if project {
            location(original, has_extensions(&raw))?;
        }
        Ok(Self {
            project,
            lock,
            snapshots,
            selected,
            raw,
        })
    }

    pub(super) fn commit(&self, user: &Path, name: &str, mut row: Declared) -> io::Result<()> {
        let (path, before) = self.snapshots.get(self.selected).ok_or_else(invalid)?;
        let parent = path.parent().ok_or_else(invalid)?;
        let source = canonical_source(parent, user, &row.source)?;
        if self.project && !source.contains("://") {
            row.source = relative(parent, Path::new(&source))?;
        }
        let canonical = Declared {
            source,
            ..row.clone()
        };
        let existing = declared(&self.raw, name)?;
        if let Some(existing) = &existing {
            match_source(parent, user, existing, &canonical, false)?;
        }
        if self.project {
            for (p, value) in self.snapshots.iter().skip(2) {
                if let Some(value) = value
                    && let Some(entry) = declared(&document(value)?, name)?
                {
                    match_source(
                        p.parent().ok_or_else(invalid)?,
                        user,
                        &entry,
                        &canonical,
                        true,
                    )?;
                }
            }
        }
        if self.lock.symlink_metadata().is_ok_and(|m| !m.is_file()) {
            return Err(bad("Refusing a symbolic extension-save lock"));
        }
        let _lock = discovery::lock(&self.lock)?;
        self.check_unchanged()?;
        if existing.is_some() {
            return Ok(());
        }
        let mut next = self.raw.clone();
        document::set(&mut next, &[Key::Extensions.into(), name.into()], &row);
        vis_config::validate(&next).map_err(|_| invalid())?;
        let text = if self.project {
            project_text(
                before.as_deref().unwrap_or(""),
                has_extensions(&self.raw),
                name,
                &row,
            )?
        } else {
            yaml::write(&next)
        };
        if document(&text)? != next {
            return Err(bad(
                "Cannot preserve this YAML layout while saving the extension",
            ));
        }
        discovery::write_atomic(path, text.as_bytes())
    }

    /// Refuse to save over a change that came during the installation.
    fn check_unchanged(&self) -> io::Result<()> {
        for (path, original) in &self.snapshots {
            if read(path)? != *original {
                return Err(bad(
                    "Configuration changed during installation; retry --save",
                ));
            }
        }
        Ok(())
    }
}

fn has_extensions(document: &Value) -> bool {
    document::get(document, &[Key::Extensions.into()]).is_some()
}

fn document(text: &str) -> io::Result<Value> {
    if text
        .lines()
        .all(|l| l.trim().is_empty() || l.trim_start().starts_with('#'))
    {
        return Ok(Value::Object(Default::default()));
    }
    let value = yaml::read(text).ok_or_else(invalid)?;
    vis_config::validate(&value).map_err(|_| invalid())?;
    Ok(value)
}

/// The declaration of the package `name` in a checked document.
fn declared(document: &Value, name: &str) -> io::Result<Option<Declared>> {
    #[derive(Deserialize)]
    struct Document {
        #[serde(default)]
        extensions: BTreeMap<String, Declared>,
    }
    let mut document = Document::deserialize(document).map_err(|_| invalid())?;
    Ok(document.extensions.remove(name))
}

fn read(path: &Path) -> io::Result<Option<String>> {
    match path.symlink_metadata() {
        Ok(meta) if meta.is_file() && meta.len() <= 1024 * 1024 => {
            use std::io::Read;
            let mut reader = super::approval::open_regular(path)?.take(1024 * 1024 + 1);
            let mut text = String::new();
            reader.read_to_string(&mut text)?;
            if text.len() > 1024 * 1024 {
                return Err(invalid());
            }
            Ok(Some(text))
        }
        Err(err) if err.kind() == io::ErrorKind::NotFound => Ok(None),
        _ => Err(invalid()),
    }
}

fn invalid() -> io::Error {
    bad("Use valid YAML configuration before saving an extension declaration")
}

fn layout() -> io::Error {
    bad(
        "Use block-style project YAML before --save; edit the declaration and run sync for other layouts",
    )
}

fn canonical_source(base: &Path, user: &Path, source: &str) -> io::Result<String> {
    if source.contains("://") {
        return Ok(source.to_owned());
    }
    let path = base.join(expand(Path::new(source), user)).canonical()?;
    Ok(super::text(&path)?.to_owned())
}

fn match_source(
    base: &Path,
    user: &Path,
    existing: &Declared,
    want: &Declared,
    overlay: bool,
) -> io::Result<()> {
    let existing = Declared {
        source: canonical_source(base, user, &existing.source)?,
        ..existing.clone()
    };
    if existing != *want {
        return Err(bad(if overlay {
            "A project overlay overrides this extension declaration"
        } else {
            "An extension declaration already exists with different settings; edit it and run extension sync"
        }));
    }
    Ok(())
}

fn relative(base: &Path, source: &Path) -> io::Result<String> {
    let mut path = PathBuf::new();
    for ancestor in base.ancestors() {
        if let Ok(tail) = source.strip_prefix(ancestor) {
            if path.as_os_str().is_empty() {
                path.push(".");
            }
            path.push(tail);
            return Ok(super::text(&path)?.to_owned());
        }
        path.push("..");
    }
    Err(invalid())
}

/// A YAML key without its quotes.
fn unquoted(key: &str) -> &str {
    let mut quotes = ['\'', '"'].into_iter();
    let inner = quotes.find_map(|quote| key.strip_prefix(quote)?.strip_suffix(quote));
    inner.unwrap_or(key)
}

fn location(text: &str, has_field: bool) -> io::Result<Option<(usize, usize, Option<usize>)>> {
    let mut found = None;
    let mut start = 0;
    for line in text.split_inclusive('\n') {
        let end = start + line.len();
        let form = line.trim_end();
        if form.starts_with('{') || form.starts_with("--- {") {
            return Err(layout());
        }
        if let Some((head, tail)) = form.split_once(':')
            && Key::Extensions.is(unquoted(head))
        {
            let value = tail.split_once('#').map_or(tail, |(value, _)| value).trim();
            let empty = (value == "{}").then(|| line.find("{}")).flatten();
            if found.is_some() || (!value.is_empty() && empty.is_none()) {
                return Err(layout());
            }
            found = Some((start, end, empty));
        }
        start = end;
    }
    if has_field != found.is_some() {
        return Err(layout());
    }
    Ok(found)
}

#[expect(
    clippy::string_slice,
    clippy::indexing_slicing,
    reason = "each offset comes from split_inclusive, lines or find on this text"
)]
fn project_text(text: &str, has_field: bool, name: &str, entry: &Declared) -> io::Result<String> {
    let newline = if text.contains("\r\n") { "\r\n" } else { "\n" };
    let mut result = String::new();
    let mut content = Value::Null;
    let (offset, pad) = if let Some((start, end, empty)) = location(text, has_field)? {
        let mut indent = "  ";
        if empty.is_none() {
            for line in text[end..].lines() {
                let content = line.trim_start();
                if content.is_empty() || content.starts_with('#') {
                    continue;
                }
                let spaces = line.len() - content.len();
                if spaces != 0 {
                    indent = &line[..spaces];
                }
                break;
            }
        }
        if let Some(empty) = empty {
            let position = start + empty;
            result.push_str(&text[..position]);
            result.push_str(&text[position + 2..end]);
        } else {
            result.push_str(&text[..end]);
        }
        document::set(&mut content, &[name.into()], entry);
        (end, indent)
    } else {
        let end = text
            .match_indices("...")
            .find_map(|(i, _)| {
                let line = text[i + 3..].lines().next().unwrap_or("").trim_start();
                ((i == 0 || text.as_bytes()[i - 1] == b'\n')
                    && (line.is_empty() || line.starts_with('#')))
                .then_some(i)
            })
            .unwrap_or(text.len());
        result.push_str(&text[..end]);
        document::set(&mut content, &[Key::Extensions.into(), name.into()], entry);
        (end, "")
    };
    if !result.is_empty() && !result.ends_with('\n') {
        result.push_str(newline);
    }
    for line in yaml::write(&content).lines() {
        if line != "---" {
            result.push_str(pad);
            result.push_str(line);
            result.push_str(newline);
        }
    }
    result.push_str(&text[offset..]);
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn save_preserves_comments_newlines_and_project_fields() {
        let input = "# Keep this\r\nextensions: {} # Keep this too\r\nruntime: fixture\r\n...\r\n";
        let entry = Declared {
            source: "./fixture".into(),
            ..Declared::default()
        };
        let saved = project_text(input, true, "fixture", &entry).unwrap();
        assert_eq!(
            document(&saved).unwrap(),
            json!({"extensions":{"fixture":{"source":"./fixture"}},"runtime":"fixture"})
        );
        assert!(saved.starts_with("# Keep this\r\nextensions:  # Keep this too\r\n"));
        assert!(saved.ends_with("runtime: fixture\r\n...\r\n"));
        assert!(location("extensions: {other: {}}\n", true).is_err());
        assert!(location("extensions: {}\nextensions: {}\n", true).is_err());
    }

    /// `commit` puts a row into the map, so another value there must stop before it.
    #[test]
    fn extensions_that_are_no_map_are_refused_and_not_replaced() {
        for other in ["[]", "null", "text", "1"] {
            assert!(document(&format!("extensions: {other}\n")).is_err());
        }
    }
}
