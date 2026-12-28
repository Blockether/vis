use super::*;
use serde_json::json;
use std::fs;

struct Project(PathBuf);

impl Project {
    fn new() -> Self {
        let nonce = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let path = std::env::temp_dir().join(format!("js-format-{}-{nonce}", std::process::id()));
        fs::create_dir_all(path.join(".git")).unwrap();
        Self(path.canonicalize().unwrap())
    }

    fn install(&self, tool: Formatter) {
        let bin = self.0.join("node_modules/.bin");
        fs::create_dir_all(&bin).unwrap();
        let name = tool.bin();
        fs::write(
            bin.join(if cfg!(windows) {
                format!("{name}.cmd")
            } else {
                name.into()
            }),
            "",
        )
        .unwrap();
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).ok();
    }
}

#[test]
fn writes_explicit_files_by_default_and_previews_with_dry() {
    let project = Project::new();
    let file = project.0.join("a.ts");
    fs::write(&file, "let a=1;").unwrap();
    for (args, written) in [
        (json!({"paths":["a.ts"], "dry":true}), false),
        (json!({"paths":"a.ts"}), true),
    ] {
        let plan = Plan::new(&project.0, &args).unwrap();
        let Input::Files(paths) = plan.input else {
            panic!("expected a file target");
        };
        let mut result = FormatResult::default();
        let edit = FileEdit {
            name: name_in(&plan.cwd, &paths[0]),
            path: paths[0].clone(),
            before: fs::read_to_string(&file).unwrap(),
            after: "let a = 1;\n".into(),
        };
        apply_edits(&[edit], plan.dry, &mut result).unwrap();
        assert_eq!(result.changed, ["a.ts"]);
        assert_eq!(result.is_written, written);
        assert_eq!((result.lines_added, result.lines_removed), (1, 1));
        assert_eq!(
            fs::read_to_string(&file).unwrap(),
            if written { "let a = 1;\n" } else { "let a=1;" }
        );
    }
}

#[test]
fn empty_source_is_explicit_and_never_resolves_to_a_write_target() {
    let project = Project::new();
    fs::write(project.0.join("a.ts"), "keep this").unwrap();
    let args = json!({"source":"", "filename":"a.ts", "dry":false});
    let plan = Plan::new(&project.0, &args).unwrap();
    let Input::Source { contents, filename } = plan.input else {
        panic!("expected in-memory formatting");
    };
    assert_eq!(contents, "");
    assert_eq!(filename, project.0.join("a.ts"));
    assert_eq!(fs::read_to_string(&filename).unwrap(), "keep this");
}

#[test]
fn rejects_unsafe_arguments_and_checks_every_target_before_writing() {
    let project = Project::new();
    fs::write(project.0.join("a.js"), "keep this").unwrap();
    for args in [
        json!({}),
        json!({"paths":[]}),
        json!({"paths":""}),
        json!({"paths":[" "]}),
        json!({"paths":"."}),
        json!({"paths":"*.js"}),
        json!({"paths":["a.js", "missing.js"]}),
        json!({"source":"", "paths":[]}),
        json!({"paths":"a.js", "write":false}),
        json!({"paths":"a.js", "is_written":false}),
        json!({"paths":"a.js", "dry":"true"}),
        json!({"source":"", "filename":"../escape.js"}),
        json!({"paths":"a.js", "cwd":42}),
    ] {
        assert!(Plan::new(&project.0, &args).is_err(), "accepted {args}");
    }
    assert_eq!(
        fs::read_to_string(project.0.join("a.js")).unwrap(),
        "keep this"
    );
}

#[cfg(unix)]
#[test]
fn refuses_targets_that_resolve_outside_the_session_root() {
    let project = Project::new();
    let other = Project::new();
    let outside = other.0.join("outside.js");
    fs::write(&outside, "untouched").unwrap();
    std::os::unix::fs::symlink(&outside, project.0.join("alias.js")).unwrap();
    assert!(Plan::new(&project.0, &json!({"paths":"alias.js"})).is_err());
    assert!(Plan::new(&project.0, &json!({"paths":outside})).is_err());
}

#[test]
fn selects_nearest_config_and_requires_its_local_formatter() {
    let project = Project::new();
    let nested = project.0.join("nested");
    fs::create_dir(&nested).unwrap();
    project.install(Formatter::Prettier);
    assert_eq!(select(&nested).unwrap().2, project.0);
    fs::write(project.0.join(".prettierrc"), "{}").unwrap();
    assert_eq!(select(&nested).unwrap().0, Formatter::Prettier);
    fs::write(nested.join("biome.jsonc"), "{}").unwrap();
    assert!(select(&nested).is_err());
    project.install(Formatter::Biome);
    assert_eq!(select(&nested).unwrap().0, Formatter::Biome);
    fs::write(nested.join(".oxfmtrc.json"), "{}").unwrap();
    fs::remove_file(nested.join("biome.jsonc")).unwrap();
    project.install(Formatter::Oxfmt);
    assert_eq!(select(&nested).unwrap().0, Formatter::Oxfmt);
}

#[test]
fn every_adapter_formats_stdin_without_a_write_flag() {
    for (formatter, flags) in [
        (Formatter::Biome, &["format", "--stdin-file-path"][..]),
        (Formatter::Oxfmt, &["--stdin-filepath"][..]),
        (Formatter::Prettier, &["--stdin-filepath"][..]),
    ] {
        let argv = formatter.argv("local-bin", Path::new("with space.ts"));
        assert_eq!(&argv[..1], ["local-bin"]);
        assert_eq!(&argv[1..argv.len() - 1], flags);
        assert_eq!(argv.last().unwrap(), "with space.ts");
    }
}

#[tokio::test]
async fn formatters_run_side_by_side_and_answer_in_order() {
    let paths = |count: usize| (0..count).map(|n| PathBuf::from(n.to_string())).collect();
    let number = |path: &Path| path.to_str().unwrap().parse::<usize>().unwrap();
    // Each group waits until all its members run, so fewer jobs at a time never end.
    let meet = tokio::sync::Barrier::new(FORMAT_JOBS);
    let running = std::cell::Cell::new(0);
    let done = side_by_side(paths(3 * FORMAT_JOBS), async |path| {
        running.set(running.get() + 1);
        assert!(running.get() <= FORMAT_JOBS);
        meet.wait().await;
        running.set(running.get() - 1);
        Ok(number(&path))
    });
    let limit = std::time::Duration::from_secs(5);
    let done = tokio::time::timeout(limit, done).await.unwrap().unwrap();
    assert_eq!(done, (0..3 * FORMAT_JOBS).collect::<Vec<_>>());

    // The second file fails first. The answer is still the failure of the first file.
    let started = std::cell::RefCell::new(Vec::new());
    let failed = side_by_side(paths(3 * FORMAT_JOBS), async |path| {
        let number = number(&path);
        started.borrow_mut().push(number);
        for _ in 0..if number == 0 { 2 } else { 1 } {
            tokio::task::yield_now().await;
        }
        if number > 1 {
            return Ok(());
        }
        Err::<(), _>(fault(format!("file {number}")))
    });
    let Err(Error::Handler(error)) = failed.await else {
        panic!("expected a failure");
    };
    assert_eq!(error.message, "file 0");
    assert_eq!(*started.borrow(), (0..FORMAT_JOBS).collect::<Vec<_>>());
}
