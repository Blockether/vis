//! The services that list, read and edit files.

use super::{
    Error, Refused, Service,
    arguments::{Extent, into_text, literal, whole},
};
use crate::runtime::Object;
use serde::Deserialize;
use serde_json::Value;
use vis_contract::{foreign, runtime::FileErrorKind};

/// Lines that `show` gives without a limit.
const LINES: usize = 250;
/// Entries that `ls` gives without a limit.
const ENTRIES: usize = 250;

/// Read the lines of a file.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Show {
    pub path: String,
    /// The first line, from 1.
    pub start: usize,
    /// The last line. The file can end before it.
    pub end: usize,
}

/// A null is not the same as no argument.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ShowArguments {
    path: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    start: Option<Value>,
    end: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    limit: Option<Value>,
}

/// The first and the last line of `show`.
fn lines(
    start: Option<Value>,
    end: Option<Value>,
    limit: Option<Value>,
) -> Result<(usize, usize), Error> {
    let place = |field: &str, value: Option<Value>| {
        let place = value.map(|value| whole(&value).filter(|place| *place > 0));
        place
            .map(|place| {
                place.ok_or_else(|| {
                    Error::file(
                        FileErrorKind::ValueError,
                        format!("show: {field} must be a positive integer"),
                    )
                })
            })
            .transpose()
    };
    let start = place("start", start)?.unwrap_or(1);
    let limit = place("limit", limit)?.unwrap_or(LINES);
    let end = place("end", end)?;
    if end.is_some_and(|end| end < start) {
        return Err(Error::file(
            FileErrorKind::ValueError,
            "show: end must not be less than start",
        ));
    }
    let last = start.saturating_sub(1).saturating_add(limit);
    Ok((start, end.unwrap_or(last)))
}

fn no_path() -> Error {
    Error::file(FileErrorKind::TypeError, "Give a file path string.")
}

impl Show {
    pub(super) fn read(arguments: Object) -> Result<Self, Refused> {
        let ShowArguments {
            path,
            start,
            end,
            limit,
        } = foreign::view(arguments);
        let path = path.and_then(into_text);
        match (lines(start, end, limit), path) {
            (Ok((start, end)), Some(path)) => Ok(Self { path, start, end }),
            (Ok(_), None) => Err(Refused::of(Service::Show, no_path())),
            (Err(error), path) => Err(Refused::of(Service::Show, error).about(path)),
        }
    }
}

/// Replace texts in a file.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Edit {
    pub path: String,
    pub changes: Vec<Change>,
    /// Show the whole diff.
    pub is_verbose: bool,
}

/// One text and what takes its place.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Change {
    pub old: String,
    pub new: String,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct EditArguments {
    path: Option<Value>,
    old: Value,
    new: Option<Value>,
    verbose: Option<Value>,
}

/// One old and new text, or a list of such pairs without `new`.
fn changes(old: Value, new: Option<Value>) -> Result<Vec<Change>, Error> {
    let pairs = match (old, new) {
        (old, Some(new)) => vec![Value::Array(vec![old, new])],
        (Value::Array(pairs), None) if !pairs.is_empty() => pairs,
        _ => {
            return Err(Error::file(
                FileErrorKind::TypeError,
                "edit: supply old and new text or a list of (old, new) pairs",
            ));
        }
    };
    let change = |(pair, number): (Value, usize)| {
        let texts = serde_json::from_value::<(String, String)>(pair);
        let texts = texts.map(|(old, new)| Change { old, new });
        texts.map_err(|_| {
            Error::file(
                FileErrorKind::TypeError,
                format!("edit: change #{number} must be an (old, new) pair of strings"),
            )
        })
    };
    pairs.into_iter().zip(1..).map(change).collect()
}

fn verbose(value: Option<&Value>) -> Result<bool, Error> {
    value.map_or(Ok(false), |value| {
        value
            .as_bool()
            .ok_or_else(|| Error::file(FileErrorKind::TypeError, "edit: verbose must be boolean"))
    })
}

impl Edit {
    pub(super) fn read(arguments: Object) -> Result<Self, Refused> {
        let EditArguments {
            path,
            old,
            new,
            verbose: is_verbose,
        } = foreign::view(arguments);
        let path = path.and_then(into_text);
        let checked = changes(old, new).and_then(|changes| {
            let is_verbose = verbose(is_verbose.as_ref())?;
            Ok((changes, is_verbose))
        });
        match (checked, path) {
            (Ok((changes, is_verbose)), Some(path)) => Ok(Self {
                path,
                changes,
                is_verbose,
            }),
            (Ok(_), None) => Err(Refused::of(Service::Edit, no_path())),
            (Err(error), path) => Err(Refused::of(Service::Edit, error).about(path)),
        }
    }
}

/// List files and folders.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Ls {
    pub places: Vec<Place>,
    /// The call names a list, also when it has one path.
    pub is_list: bool,
    /// Give the plain paths, not a text.
    pub is_paths: bool,
    /// Entries of one page.
    pub limit: Option<usize>,
    pub extent: Extent,
}

/// One folder to list.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Place {
    pub path: String,
    pub walk: WalkOptions,
    /// A glob of names.
    pub pattern: Option<String>,
    /// Entries to leave out at the start.
    pub offset: usize,
}

/// How far a listing goes into folders.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct WalkOptions {
    pub depth: usize,
    pub hidden: bool,
    pub ignored: bool,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct LsArguments {
    paths: Value,
    #[serde(deserialize_with = "foreign::object")]
    options: LsOptions,
}

/// The options of the call. An entry of `paths` can have a path and the first ones of its own.
/// Where a null is refused or has a meaning, it is not the same as no option.
#[derive(Default, Deserialize)]
#[serde(default)]
struct LsOptions {
    path: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    depth: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    is_hidden: Option<Value>,
    /// Another spelling of `is_hidden`. This one wins.
    hidden: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    is_ignored: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    pattern: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    as_paths: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    limit: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    offset: Option<Value>,
    #[serde(deserialize_with = "foreign::given")]
    max_pages: Option<Value>,
}

/// The checked options. One that is absent stays open for the options of the call.
#[derive(Clone, Default)]
struct Walk {
    depth: Option<usize>,
    is_hidden: Option<bool>,
    is_ignored: Option<bool>,
    pattern: Option<Names>,
}

/// Which names a listing shows.
#[derive(Clone)]
enum Names {
    /// A null takes the pattern of the call away.
    Every,
    Like(String),
}

fn flag(key: &str, value: Option<&Value>) -> Result<Option<bool>, Error> {
    value
        .map(|value| {
            value
                .as_bool()
                .ok_or_else(|| Error::tool(format!("ls: {key} must be a boolean")))
        })
        .transpose()
}

impl LsOptions {
    fn walk(&mut self) -> Result<Walk, Error> {
        let depth = self.depth.as_ref().map(|depth| {
            whole(depth).ok_or_else(|| Error::tool("ls: depth must be a non-negative integer"))
        });
        let is_hidden = flag("is_hidden", self.is_hidden.as_ref())?;
        let is_ignored = flag("is_ignored", self.is_ignored.as_ref())?;
        let hidden = flag("hidden", self.hidden.as_ref())?;
        let pattern = self.pattern.take().map(|pattern| match pattern {
            Value::Null => Ok(Names::Every),
            Value::String(pattern) => Ok(Names::Like(pattern)),
            Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => {
                Err(Error::tool("ls: `pattern` must be a glob string or None"))
            }
        });
        Ok(Walk {
            depth: depth.transpose()?,
            is_hidden: hidden.or(is_hidden),
            is_ignored,
            pattern: pattern.transpose()?,
        })
    }
}

fn count(label: &str, value: &Value, min: usize, or_none: &str) -> Result<usize, Error> {
    whole(value).filter(|n| *n >= min).ok_or_else(|| {
        let given = literal(value);
        Error::tool(format!(
            "ls: {label} must be an int >= {min}{or_none}, got {given}"
        ))
    })
}

/// One offset for each of `count` places.
fn offsets(
    offset: Option<&Value>,
    count_of_places: usize,
    is_list: bool,
) -> Result<Vec<usize>, Error> {
    let read = |value: &Value| count("offset", value, 0, "");
    match offset {
        None => Ok(vec![0; count_of_places]),
        Some(Value::Array(offsets)) if is_list && offsets.len() == count_of_places => {
            offsets.iter().map(read).collect()
        }
        Some(offset) => Ok(vec![read(offset)?; count_of_places]),
    }
}

/// An entry of `paths`: a text, or a map with a path and own options.
fn place(entry: Value, of_call: &Walk, offset: usize) -> Result<Place, Error> {
    let (path, own) = if let Value::String(path) = entry {
        (Some(path), Walk::default())
    } else {
        let mut options: LsOptions = foreign::view(entry);
        let path = options.path.take().and_then(into_text);
        (path, options.walk()?)
    };
    let path = path.filter(|path| !path.trim().is_empty()).ok_or_else(|| {
        Error::tool("ls `paths` entries must be a path string or a {\"path\": …} object")
    })?;
    Ok(Place {
        path,
        walk: WalkOptions {
            depth: own.depth.or(of_call.depth).unwrap_or(1),
            hidden: own.is_hidden.or(of_call.is_hidden).unwrap_or(false),
            ignored: own.is_ignored.or(of_call.is_ignored).unwrap_or(false),
        },
        pattern: match own.pattern.as_ref().or(of_call.pattern.as_ref()) {
            Some(Names::Like(pattern)) => Some(pattern.clone()),
            Some(Names::Every) | None => None,
        },
        offset,
    })
}

impl Ls {
    pub(super) fn read(arguments: Object) -> Result<Self, Error> {
        let LsArguments { paths, mut options } = foreign::view(arguments);
        let walk = options.walk()?;
        let LsOptions {
            as_paths,
            limit,
            offset,
            max_pages,
            ..
        } = options;
        let is_paths = flag("as_paths", as_paths.as_ref())?.unwrap_or(false);
        let (entries, is_list) = match paths {
            Value::Null => (vec![Value::from(".")], false),
            Value::Array(entries) => (entries, true),
            Value::Bool(_) | Value::Number(_) | Value::String(_) | Value::Object(_) => {
                (vec![paths], false)
            }
        };
        let extent = Extent::read(max_pages.as_ref())?;
        if is_paths && (limit.is_some() || offset.is_some()) {
            return Err(Error::tool(
                "ls: limit and offset require a text page, not as_paths=True",
            ));
        }
        if entries.is_empty() {
            return Err(Error::tool("ls `paths` must be a non-empty array of paths"));
        }
        let limit = match limit {
            None => Some(ENTRIES),
            Some(Value::Null) => None,
            Some(limit) => Some(count("limit", &limit, 1, " or None")?),
        };
        let offsets = offsets(offset.as_ref(), entries.len(), is_list)?;
        let places = entries
            .into_iter()
            .zip(offsets)
            .map(|(entry, offset)| place(entry, &walk, offset));
        Ok(Self {
            places: places.collect::<Result<_, _>>()?,
            is_list,
            is_paths,
            limit,
            extent,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn object(value: Value) -> Object {
        let Value::Object(fields) = value else {
            panic!("arguments have names");
        };
        fields
    }

    #[test]
    fn show_counts_its_lines_from_the_start() {
        let read = |arguments| {
            let Show { start, end, .. } = Show::read(object(arguments)).unwrap();
            (start, end)
        };
        assert_eq!(read(json!({"path":"a"})), (1, 250));
        assert_eq!(read(json!({"path":"a","start":5,"limit":2})), (5, 6));
        assert_eq!(
            read(json!({"path":"a","start":5,"end":7,"limit":1})),
            (5, 7)
        );
        assert_eq!(read(json!({"path":"a","end":null})), (1, 250));
        let huge: Value = serde_json::from_str("36893488147419103232").unwrap();
        assert_eq!(read(json!({"path":"a","end":huge})), (1, usize::MAX));
    }

    #[test]
    fn a_refused_call_still_names_its_file() {
        for (arguments, message) in [
            (
                json!({"path":"a","start":null}),
                "show: start must be a positive integer",
            ),
            (
                json!({"path":"a","limit":0}),
                "show: limit must be a positive integer",
            ),
            (
                json!({"path":"a","start":3,"end":2}),
                "show: end must not be less than start",
            ),
        ] {
            let refused = Show::read(object(arguments)).unwrap_err();
            assert_eq!(refused.error.message, message);
            assert_eq!(refused.subject.as_deref(), Some("a"));
        }
        let refused = Edit::read(object(json!({"path":"a","old":"x"}))).unwrap_err();
        assert_eq!(refused.subject.as_deref(), Some("a"));
        let refused = Edit::read(object(json!({"path":1,"old":"x","new":"y"}))).unwrap_err();
        assert_eq!(refused.error.message, "Give a file path string.");
    }

    #[test]
    fn edit_takes_one_change_or_a_list_of_pairs() {
        let change = |old: &str, new: &str| Change {
            old: old.into(),
            new: new.into(),
        };
        let one = Edit::read(object(json!({"path":"a","old":"x","new":"y"}))).unwrap();
        assert_eq!(
            (one.changes, one.is_verbose),
            (vec![change("x", "y")], false)
        );
        let pairs = json!({"path":"a","old":[["x","y"],["z",""]],"verbose":true});
        let two = Edit::read(object(pairs)).unwrap();
        assert_eq!(two.changes, [change("x", "y"), change("z", "")]);
        assert!(two.is_verbose);
        for (arguments, message) in [
            (
                json!({"path":"a","old":[]}),
                "edit: supply old and new text or a list of (old, new) pairs",
            ),
            (
                json!({"path":"a","old":[["x","y"],["z"]]}),
                "edit: change #2 must be an (old, new) pair of strings",
            ),
            (
                json!({"path":"a","old":1,"new":"y"}),
                "edit: change #1 must be an (old, new) pair of strings",
            ),
            (
                json!({"path":"a","old":"x","new":"y","verbose":1}),
                "edit: verbose must be boolean",
            ),
        ] {
            let refused = Edit::read(object(arguments)).unwrap_err();
            assert_eq!(refused.error.message, message);
        }
    }

    #[test]
    fn a_place_keeps_the_options_of_the_call_that_it_does_not_set() {
        let ls = Ls::read(object(json!({
            "paths": ["a", {"path":"b","depth":3,"pattern":null}],
            "options": {"depth":2,"is_hidden":true,"pattern":"*.rs","offset":[1,2],"max_pages":4},
        })))
        .unwrap();
        let place = |path: &str, depth, pattern: Option<&str>, offset| Place {
            path: path.into(),
            walk: WalkOptions {
                depth,
                hidden: true,
                ignored: false,
            },
            pattern: pattern.map(Into::into),
            offset,
        };
        assert_eq!(
            ls,
            Ls {
                places: vec![place("a", 2, Some("*.rs"), 1), place("b", 3, None, 2)],
                is_list: true,
                is_paths: false,
                limit: Some(250),
                extent: Extent::Pages(4),
            }
        );
        let here = Ls::read(Object::new()).unwrap();
        assert_eq!((here.places.len(), here.is_list), (1, false));
        assert_eq!(here.places[0].path, ".");
    }

    #[test]
    fn ls_names_the_option_that_does_not_fit() {
        for (options, message) in [
            (
                json!({"depth":-1}),
                "ls: depth must be a non-negative integer",
            ),
            (json!({"is_hidden":null}), "ls: is_hidden must be a boolean"),
            (json!({"hidden":1}), "ls: hidden must be a boolean"),
            (json!({"as_paths":"x"}), "ls: as_paths must be a boolean"),
            (
                json!({"pattern":1}),
                "ls: `pattern` must be a glob string or None",
            ),
            (
                json!({"limit":0}),
                "ls: limit must be an int >= 1 or None, got 0",
            ),
            (
                json!({"offset":"x"}),
                "ls: offset must be an int >= 0, got 'x'",
            ),
            (json!({"max_pages":0}), "The page count must be positive."),
            (
                json!({"as_paths":true,"limit":1}),
                "ls: limit and offset require a text page, not as_paths=True",
            ),
        ] {
            let error = Ls::read(object(json!({"options":options}))).unwrap_err();
            assert_eq!(error.message, message);
        }
        for paths in [json!(5), json!([" "]), json!([{"depth":1}])] {
            let error = Ls::read(object(json!({"paths":paths}))).unwrap_err();
            assert!(error.message.starts_with("ls `paths` entries"), "{paths}");
        }
        let error = Ls::read(object(json!({"paths":[]}))).unwrap_err();
        assert_eq!(
            error.message,
            "ls `paths` must be a non-empty array of paths"
        );
    }
}
