use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use vis_golden::{
    Micro, Options, Result, Summary, fixture_path, record, replay, replay_micro, required,
};

fn main() {
    match run() {
        Ok(true) => {}
        Ok(false) => std::process::exit(1),
        Err(error) => {
            eprintln!("golden: {error}");
            std::process::exit(2);
        }
    }
}

fn run() -> Result<bool> {
    let mut args = env::args().skip(1);
    match args.next().as_deref() {
        Some("record-one") => {
            let args: Vec<_> = args.collect();
            let [plan, output, base_url, home, token, engine] = args.as_slice() else { return Err("invalid record-one arguments".into()); };
            let home = Path::new(home);
            record(Path::new(plan), Path::new(output), serde_json::from_str(engine)?, &Options {
                base_url, shadow_home: home, workspace: &home.join("workspace"), token_file: Some(Path::new(token)),
            })?;
            Ok(true)
        }
        Some("sdk-report") => {
            let args: Vec<_> = args.collect();
            let [base_url, home, pid, token, files @ ..] = args.as_slice() else {
                return Err("usage: bin/golden sdk-report URL HOME PID TOKEN [RECORDINGS [ORDER]]".into());
            };
            let home = fs::canonicalize(home)?;
            let options = Options {
                base_url,
                shadow_home: &home,
                workspace: &home.join("workspace"),
                token_file: Some(Path::new(token)),
            };
            let pid = pid.parse()?;
            let out = std::io::stdout().lock();
            match files {
                [] => vis_golden::sdk::report(&options, pid, out)?,
                [recordings] | [recordings, _] => vis_golden::sdk::report_files(
                    &options, pid, Some(Path::new(recordings)), files.get(1).map(Path::new), out,
                )?,
                _ => return Err("expected one recording and at most one order plan".into()),
            }
            Ok(true)
        }
        Some("replay") => {
            let base_url = args.next().ok_or("replay needs a base URL")?;
            let fixture_dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../tests/golden");
            let mut token_file = None;
            let mut home = None;
            let mut names = vec![];
            let mut markdown = false;
            let mut micro = None;
            while let Some(arg) = args.next() {
                match arg.as_str() {
                    "--summary" => markdown = true,
                    "--micro" => micro = Some(Micro::load(&fixture_dir)?),
                    "--token-file" => token_file = Some(PathBuf::from(args.next().ok_or("missing token file path")?)),
                    "--shadow-home" => home = Some(PathBuf::from(args.next().ok_or("missing shadow home path")?)),
                    _ => names.push(arg),
                }
            }
            let scratch = if home.is_none() { Some(Scratch::new()?) } else { None };
            let home = home.as_deref().or(scratch.as_ref().map(|s| s.0.as_path())).unwrap();
            let workspace = fs::canonicalize(home.join("workspace"))?;
            let home = fs::canonicalize(home)?;
            let options = Options { base_url: &base_url, shadow_home: &home, workspace: &workspace, token_file: token_file.as_deref() };
            let must_match = required(&fixture_dir)?;
            if names.is_empty() {
                for entry in fs::read_dir(&fixture_dir)? {
                    let entry = entry?;
                    let path = entry.path();
                    if path.extension().is_some_and(|s| s == "json") && let Some(name) = path.file_stem().and_then(|s| s.to_str()) {
                        names.push(name.into());
                    }
                }
                names.sort();
            }
            let mut clean = true;
            let mut total = Summary::default();
            if markdown {
                println!("| Golden set | Match | Micro absent backend | Diff | Unimplemented | First diff |");
                println!("| --- | ---: | ---: | ---: | ---: | --- |");
            }
            for name in names {
                let file = fixture_path(&fixture_dir, &name)?;
                if !markdown {
                    println!("[{name}]");
                }
                let mut log = Vec::new();
                let summary = if let Some(micro) = &micro {
                    replay_micro(&file, &options, &mut log, micro)?
                } else {
                    replay(&file, &options, &mut log)?
                };
                let log = String::from_utf8(log)?;
                let first = log.lines().find(|line| line.starts_with("diff ")).unwrap_or("—");
                if markdown {
                    let first = first.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;").replace('|', "&#124;").replace('`', "&#96;");
                    println!("| {name} | {} | {} | {} | {} | {first} |", summary.matched, summary.absent_backend, summary.diff, summary.unimplemented);
                } else {
                    print!("{log}");
                    println!("{name}: {} match, {} absent-backend, {} diff, {} unimplemented; first diff: {first}", summary.matched, summary.absent_backend, summary.diff, summary.unimplemented);
                }
                clean &= !(must_match.contains(&name) || micro.as_ref().is_some_and(|m| m.requires(&name))) || summary.all_match();
                total += summary;
            }
            if markdown {
                println!("| Total | {} | {} | {} | {} | — |", total.matched, total.absent_backend, total.diff, total.unimplemented);
            } else {
                println!("summary: {} match, {} absent-backend, {} diff, {} unimplemented", total.matched, total.absent_backend, total.diff, total.unimplemented);
            }
            Ok(clean)
        }
        _ => Err("usage: bin/golden record [names...] | replay <base-url> [--token-file P] [--shadow-home P] [--micro] [--summary] [names...]".into()),
    }
}

struct Scratch(PathBuf);

impl Scratch {
    #[cfg(unix)]
    fn new() -> std::io::Result<Self> {
        use std::os::unix::fs::DirBuilderExt;
        let path = Path::new("/tmp").join(format!("vis-golden-replay-{}", std::process::id()));
        fs::DirBuilder::new().mode(0o700).create(&path)?;
        let dir = Self(path);
        fs::create_dir(dir.0.join("workspace"))?;
        Ok(dir)
    }

    #[cfg(not(unix))]
    fn new() -> std::io::Result<Self> {
        Err(std::io::Error::new(
            std::io::ErrorKind::Unsupported,
            "Supply a private directory with --shadow-home; automatic private directories are not supported on this platform",
        ))
    }
}

#[cfg(not(unix))]
#[test]
fn replay_scratch_requires_a_private_home() {
    let error = Scratch::new().err().unwrap();
    assert_eq!(error.kind(), std::io::ErrorKind::Unsupported);
    assert!(error.to_string().contains("--shadow-home"));
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
