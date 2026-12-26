use super::{Repository, checked};
use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, collections::HashMap, path::Path};
use vis_contract::foreign;

/// Git is optional. Only decorate rows already authorized by the file picker.
pub(crate) fn file_badges(root: &Path, rows: &mut Value) {
    // Git runs outside the jail and follows a `.git` file to any repository.
    #[cfg(feature = "identity-bootstrap")]
    if crate::host::runtime::member::owns(root) {
        return;
    }
    let Some(rows) = rows.as_array_mut().filter(|rows| !rows.is_empty()) else {
        return;
    };
    if let Some(statuses) = statuses(root, rows) {
        for row in rows {
            let status = name(row).and_then(|name| statuses.get(&*name));
            if let (Some(status), Some(fields)) = (status, row.as_object_mut()) {
                fields.insert("status".into(), Value::from(*status));
            }
        }
    }
}

/// A row of the file picker. The picker owns its other keys.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Row<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    name: Option<Cow<'a, str>>,
}

fn name(row: &Value) -> Option<Cow<'_, str>> {
    foreign::view::<Row<'_>>(row).name
}

fn statuses(root: &Path, rows: &[Value]) -> Option<HashMap<String, &'static str>> {
    let mut repo = Repository::find(root).ok()??;
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .ok()?;
    repo.prepare(root, &runtime).ok()?;
    let git = repo.git(root, &runtime);
    let mut args = vec![
        "--no-optional-locks",
        "status",
        "--porcelain",
        "-z",
        "--no-renames",
        "--ignored=matching",
        "--untracked-files=normal",
        "--ignore-submodules=all",
        "--",
    ];
    let names: Vec<_> = rows.iter().filter_map(name).collect();
    args.extend(names.iter().map(|name| &**name));
    let bytes = checked(git.run(&args).ok()?, "Git status").ok()?;
    let mut statuses = HashMap::new();
    for record in bytes.split(|byte| *byte == 0) {
        let [x, y, b' ', name @ ..] = record else {
            continue;
        };
        let status = match (*x, *y) {
            (b'?', b'?') => "untracked",
            (b'!', b'!') => "ignored",
            (b'U', _) | (_, b'U') | (b'A', b'A') | (b'D', b'D') => "conflicted",
            (b'A', _) => "added",
            (_, b'D') | (b'D', _) => continue,
            _ => "modified",
        };
        let Ok(name) = std::str::from_utf8(name) else {
            continue;
        };
        let full = git.top().join(name);
        let Ok(relative) = full.strip_prefix(root) else {
            continue;
        };
        let mut path = relative.to_str()?.to_owned();
        #[cfg(windows)]
        {
            path = path.replace('\\', "/");
        }
        if name.ends_with('/') && !path.ends_with('/') {
            path.push('/');
        }
        statuses.insert(path, status);
    }
    Some(statuses)
}
