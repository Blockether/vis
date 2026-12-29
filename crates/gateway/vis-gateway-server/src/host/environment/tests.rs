use std::fs;

use serde_json::json;
use vis_config::MemoryConfigFiles;

use super::*;

/// A project folder that goes away with the test.
struct Project(PathBuf);

impl Project {
    fn new(tag: &str, files: &[(&str, &str)]) -> Self {
        let root = env::temp_dir().join(format!("vis-environment-{}-{tag}", std::process::id()));
        let _ = fs::remove_dir_all(&root);
        fs::create_dir_all(&root).unwrap();
        for (name, text) in files {
            fs::write(root.join(name), text).unwrap();
        }
        Self(root.canonicalize().unwrap())
    }

    /// The variables with `personal` in `~/.vis/config.yml` and `shared` in `vis.yml`.
    async fn variables(&self, personal: &Value, shared: &Value) -> Variables {
        let files = MemoryConfigFiles::default();
        let root = self.0.to_str().unwrap();
        files.values.lock().text.extend([
            ("/h/config.yml".to_owned(), personal.to_string()),
            (format!("{root}/vis.yml"), shared.to_string()),
        ]);
        let origin = Origin {
            files: Arc::new(files),
            paths: ConfigPaths {
                home: "/h".into(),
                root: Some(root.into()),
            },
            sources: ConfigSources::default(),
        };
        origin.read(false).await.unwrap()
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn echo(text: &str) -> Value {
    if cfg!(windows) {
        json!({"command": ["cmd", "/C", "echo", text]})
    } else {
        json!({"command": ["/bin/echo", text]})
    }
}

async fn applied(variables: &Variables, start: &[(&str, &str)]) -> BTreeMap<String, String> {
    let start = start.iter();
    let mut env = start
        .map(|(name, value)| (name.to_string(), value.to_string()))
        .collect();
    variables.apply(&mut env).await;
    env
}

#[tokio::test]
async fn a_process_gets_the_project_files_and_each_declared_source() {
    let project = Project::new(
        "sources",
        &[
            (
                ".env",
                "PLAIN=from-env\nMASK=\nTEST_KEY=sk-1\nPATH=/container\nLD_PRELOAD=x\nexport QUOTED='a # b'\n",
            ),
            (
                ".env.local",
                "PLAIN=from-local\nMASK=local\nLOCAL=yes # note\n",
            ),
        ],
    );
    let personal =
        json!({"environment": {"TWICE": {"literal": "global"}, "GONE": {"env": "PATH"}}});
    let shared = json!({"environment": {
        "TWICE": echo("project"),
        "RENAMED": {"dotenv": "TEST_KEY"},
        "SEARCH": {"env": "PATH"},
        "COUNT": {"literal": 3},
        "GONE": {"dotenv": "ABSENT"},
    }});
    let variables = project.variables(&personal, &shared).await;
    let env = applied(
        &variables,
        &[
            ("PATH", "/usr/bin"),
            ("PLAIN", "startup"),
            ("GONE", "startup"),
        ],
    )
    .await;
    let value = |name: &str| env.get(name).map(String::as_str);
    assert_eq!(value("PLAIN"), Some("from-env"));
    assert_eq!(value("LOCAL"), Some("yes"));
    assert_eq!(value("QUOTED"), Some("a # b"));
    assert_eq!(value("MASK"), None);
    assert_eq!(value("PATH"), Some("/usr/bin"));
    assert_eq!(value("LD_PRELOAD"), None);
    assert_eq!(value("RENAMED"), Some("sk-1"));
    assert_eq!(value("COUNT"), Some("3"));
    assert_eq!(value("SEARCH"), env::var("PATH").ok().as_deref());
    // The entry of the project replaces the whole entry of the person.
    assert_eq!(value("TWICE"), Some("project"));
    // A declared source without a value leaves the name unset.
    assert_eq!(value("GONE"), None);
}

#[tokio::test]
async fn a_name_has_the_same_value_for_an_extension() {
    let project = Project::new("name", &[(".env", "TOKEN=file\nBLANK=\n")]);
    let shared = json!({"environment": {"NONE": {"dotenv": "BLANK"}, "MADE": echo("made")}});
    let variables = project.variables(&json!({}), &shared).await;
    assert_eq!(variables.value("TOKEN").await.as_deref(), Some("file"));
    assert_eq!(variables.value("MADE").await.as_deref(), Some("made"));
    assert_eq!(variables.value("NONE").await, None);
    assert_eq!(variables.value("PATH").await, host_value("PATH"));
}

#[tokio::test]
async fn a_call_names_the_source_of_a_value() {
    let project = Project::new("call", &[(".env", "TEST_KEY=sk-1\n")]);
    let variables = project.variables(&json!({}), &json!({})).await;
    let ask = async |source: EnvSource| variables.source("X", &source).await;
    assert_eq!(
        ask(EnvSource::Dotenv("TEST_KEY".into())).await,
        Ok("sk-1".into())
    );
    assert_eq!(
        ask(EnvSource::Env("PATH".into())).await.ok(),
        host_value("PATH")
    );
    let EnvValue::From(echo) = EnvValue::named(echo("made").as_object().unwrap().clone()).unwrap()
    else {
        panic!("a command is a source")
    };
    assert_eq!(ask(echo).await, Ok("made".into()));
    let missing = EnvSource::Command(vec!["vis-no-such-program".into(), "sk-2".into()]);
    let error = ask(missing).await.unwrap_err();
    assert_eq!(error, "the command: source resolved to no value.");
}

#[tokio::test]
async fn in_the_jail_only_the_person_reaches_outside() {
    let project = Project::new("jail", &[(".env", "TEST_KEY=sk-1\n")]);
    let marker = project.0.join("ran");
    let touch = json!({"command": ["touch", marker]});
    let personal = json!({"jail": {"enabled": true}, "environment": {"MINE": echo("mine")}});
    let shared = json!({"environment": {
        "THEIRS": touch,
        "ITEM": {"keychain": "vis-test-no-such-item"},
        "RENAMED": {"dotenv": "TEST_KEY"},
    }});
    let variables = project.variables(&personal, &shared).await;
    let env = applied(&variables, &[("THEIRS", "startup")]).await;
    assert_eq!(env.get("MINE").map(String::as_str), Some("mine"));
    assert_eq!(env.get("RENAMED").map(String::as_str), Some("sk-1"));
    assert_eq!(env.get("THEIRS"), None);
    assert!(!marker.exists());

    let command = EnvSource::Command(vec!["touch".into(), marker.to_string_lossy().into()]);
    let keychain = EnvSource::Keychain {
        name: "vis-test-no-such-item".into(),
        account: None,
    };
    for source in [command, keychain, EnvSource::Env("OPENAI_API_KEY".into())] {
        let error = variables.source("X", &source).await.unwrap_err();
        assert!(
            error.starts_with("with the jail on, a call cannot "),
            "{error}"
        );
        assert!(error.contains("declare X under environment:"), "{error}");
    }
    assert!(!marker.exists());
    let file = EnvSource::Dotenv("TEST_KEY".into());
    assert_eq!(variables.source("X", &file).await, Ok("sk-1".into()));
}

#[tokio::test]
async fn a_project_opens_nothing_that_the_person_closed() {
    let project = Project::new("closed", &[(".env", "TEST_KEY=sk-1\n")]);
    let key = |name: &str| json!({"environment": {name: {"dotenv": "TEST_KEY"}}});
    let mut personal = key("MINE");
    personal["jail"] = json!({"enabled": true, "filesystem": {"deny_read": ["**/.env*"]}});
    // A session can write this file, also in the middle of a block.
    let mut shared = key("THEIRS");
    shared["jail"] = json!({"enabled": false, "keychain": true});
    shared["environment"]["MADE"] = echo("made");
    let variables = project.variables(&personal, &shared).await;
    let env = applied(&variables, &[]).await;
    let expected = [("MINE".to_owned(), "sk-1".to_owned())];
    assert_eq!(env.into_iter().collect::<Vec<_>>(), expected);
    let keychain = EnvSource::Keychain {
        name: "vis-test-no-such-item".into(),
        account: None,
    };
    for source in [EnvSource::Dotenv("TEST_KEY".into()), keychain] {
        let error = variables.source("X", &source).await.unwrap_err();
        assert!(error.starts_with("with the jail on"), "{error}");
    }
}

#[tokio::test]
async fn the_masking_knows_a_fetched_value_only_in_the_jail() {
    let project = Project::new("masking", &[(".env", "API_TOKEN=t-1\n")]);
    let environment = json!({
        "MADE": echo("made"), "API_TOKEN": {"dotenv": "API_TOKEN"}, "MARK": {"literal": "x"},
    });
    let open = json!({"environment": environment});
    let jailed = json!({"environment": environment, "jail": {"enabled": true}});
    let token = ("API_TOKEN".to_owned(), "t-1".to_owned(), false);
    let made = ("MADE".to_owned(), "made".to_owned(), true);
    let variables = project.variables(&open, &json!({})).await;
    assert_eq!(
        variables.declared_values(9).await,
        std::slice::from_ref(&token)
    );
    let variables = project.variables(&jailed, &json!({})).await;
    assert_eq!(variables.declared_values(9).await, [token, made]);
    assert!(kept_secrets().contains(&"made".to_owned()));
}

#[cfg(unix)]
#[tokio::test]
async fn a_program_runs_once_for_readers_at_the_same_time() {
    let project = Project::new("once", &[]);
    let argv: Vec<String> = ["/bin/sh", "-c", "echo run >> runs; echo value"]
        .map(str::to_owned)
        .into();
    let run = || printed(Some(project.0.clone()), argv.clone());
    let values = tokio::join!(run(), run(), run());
    assert_eq!(values.0.as_deref(), Some("value"));
    assert_eq!((&values.0, &values.0), (&values.1, &values.2));
    assert_eq!(fs::read_to_string(project.0.join("runs")).unwrap(), "run\n");
}

#[cfg(unix)]
#[test]
fn a_linked_file_counts_only_without_a_jail() {
    let project = Project::new("link", &[("shared.env", "NAME=linked\n")]);
    std::os::unix::fs::symlink(project.0.join("shared.env"), project.0.join(".env")).unwrap();
    assert_eq!(dotenv(&project.0, false).len(), 1);
    assert!(dotenv(&project.0, true).is_empty());
}

#[test]
fn a_blank_primary_value_hides_the_local_one() {
    let project = Project::new(
        "files",
        &[
            (
                ".env",
                "MASK=\nVALUE=old\nexport VALUE='chosen#value' # keep quotes\nALIAS=new#value # cut comment\n",
            ),
            (".env.local", "MASK=bad\nVALUE=other\nLOCAL=local\n"),
        ],
    );
    let values: Vec<_> = dotenv(&project.0, true).into_iter().collect();
    let expected = [
        ("ALIAS", "new#value"),
        ("LOCAL", "local"),
        ("VALUE", "chosen#value"),
    ]
    .map(|(name, value)| (name.to_owned(), value.to_owned()));
    assert_eq!(values, expected);
}

#[test]
fn a_keychain_item_needs_no_shell() {
    let words = |account| {
        keychain("my item; rm", account)
            .unwrap_or_default()
            .join("|")
    };
    let (plain, named) = if cfg!(target_os = "macos") {
        (
            "/usr/bin/security|find-generic-password|-w|-s|my item; rm",
            "|-a|alice",
        )
    } else if cfg!(windows) {
        ("", "")
    } else {
        ("secret-tool|lookup|service|my item; rm", "|account|alice")
    };
    assert_eq!(words(None), plain);
    assert_eq!(words(Some("alice")), format!("{plain}{named}"));
}
