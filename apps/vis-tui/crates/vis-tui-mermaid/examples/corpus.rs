//! Compare the complete corpus of golden Mermaid grids.
#[path = "../tests/support/mod.rs"]
mod support;

use std::{
    collections::{BTreeMap, HashMap, HashSet},
    fs, io,
    path::{Path, PathBuf},
    time::{Duration, Instant},
};

fn files(path: &Path) -> io::Result<Vec<PathBuf>> {
    let mut files: Vec<_> = fs::read_dir(path)?
        .filter_map(Result::ok)
        .map(|e| e.path())
        .filter(|f| f.extension().is_some_and(|s| s == "json"))
        .collect();
    files.sort_unstable();
    Ok(files)
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let default = support::golden_root();
    let path = std::env::args_os().nth(1).map_or(default, PathBuf::from);
    let filters: Vec<_> = std::env::args().skip(2).collect();
    let paths = files(&path)?;
    let mut durations = Duration::ZERO;
    let mut seen = HashSet::new();
    let mut inputs = HashMap::new();
    let mut counts = BTreeMap::<String, (usize, usize)>::new();
    let mut reported = HashMap::new();
    let mut matched = 0;
    let mut total = 0;
    for file in paths {
        let name = file.file_name().unwrap().to_string_lossy();
        if !filters.is_empty() && !filters.iter().any(|filter| name.contains(filter)) {
            continue;
        }
        let grid = support::read_grid(&file).map_err(|e| format!("{}: {e}", file.display()))?;
        let input_path = support::input_path(&path, &grid);
        if !inputs.contains_key(&input_path) {
            inputs.insert(input_path.clone(), fs::read_to_string(&input_path)?);
        }
        let input = &inputs[&input_path];
        let start = Instant::now();
        let result = vis_tui_mermaid::draw(input, grid.cols, |role| support::color(&grid, role));
        let elapsed = start.elapsed();
        if seen.insert((input_path, grid.cols)) {
            durations += elapsed;
        }
        let kind = input
            .lines()
            .find(|line| !line.trim().is_empty() && !line.trim_start().starts_with("%%"))
            .and_then(|line| line.split_ascii_whitespace().next())
            .unwrap_or("empty")
            .to_ascii_lowercase();
        let group = counts.entry(kind.clone()).or_default();
        group.1 += 1;
        total += 1;
        match support::check(&grid, result) {
            Ok(()) => {
                group.0 += 1;
                matched += 1;
            }
            Err(err) => {
                let reported = reported.entry(kind).or_insert(0);
                if std::env::var_os("MERMAID_ALL_DIFFS").is_some() || *reported < 2 {
                    eprintln!("{}: {err}", grid.id);
                    *reported += 1;
                }
            }
        }
    }
    for (kind, (matched, total)) in counts {
        println!("{kind:>23}  {matched:>5}/{total}");
    }
    println!(
        "Mermaid: {} source/width pairs in {:.1} ms (draw only)",
        seen.len(),
        durations.as_secs_f64() * 1000.0
    );
    println!("Matched {matched}/{total} grids");
    if total > 0 && matched == total {
        Ok(())
    } else {
        Err("Mermaid golden check failed".into())
    }
}
