//! Development PNG captures of production buffers and PTY replay frames.

#[path = "../../../../../tools/testenv/workspace.rs"]
mod workspace;

use anyhow::{Context, Result, bail, ensure};
use ratatui::{Terminal, backend::TestBackend};
use serde_json::Value;
use std::{
    env, fs,
    path::{Path, PathBuf},
};
use vis_tui::transcript::{self, Bubble, Disclosure};
use vis_tui_grid::{Grid, Source, write_capture_png, write_diff_png};
use vis_tui_theme::Theme;

#[path = "../tests/support/activity_fixture.rs"]
mod activity_fixture;
#[path = "../tests/support/live_fixture.rs"]
mod live_fixture;

const USAGE: &str = "capture docs|shell|views|cases|grid --out DIR [--theme ID] [--frame first|last|N|all] [--no-crop] [--grid-json] [GRID.json ...]
       capture compare OLD_DIR NEW_DIR NAME.png ...
       capture review OLD.json NEW.json OUT.png";
const DOCS: [&str; 5] = [
    "ask",
    "live-running",
    "live-stop",
    "nesting-finding",
    "nesting-clear",
];
const SHELL: [&str; 2] = ["shell-activity", "shell-activity-open"];
const VIEWS: [&str; 6] = [
    "views",
    "views-open",
    "views-plain",
    "views-plain-open",
    "views-ten",
    "views-ten-open",
];
const CASES: [&str; 3] = ["cases", "cases-open", "cases-live"];

/// Every run case of one turn (`fixtures/gallery/inputs/run-cases.json`). `-open` opens each
/// digest; `-live` is a running turn.
fn cases_frame(name: &str, theme: &Theme) -> Result<Terminal<TestBackend>> {
    let root = workspace::current_workspace()?.join("apps/vis-tui");
    let input: Value = read_json(&root.join("fixtures/gallery/inputs/run-cases.json"))?;
    let live = name.ends_with("-live");
    // The fixture keeps the wire's one-based `position`; the TUI projection counts from zero
    // (`state/iteration.rs`), as the live app paints it.
    let mut steps = input[if live { "live" } else { "settled" }]
        .as_array()
        .context("steps")?
        .clone();
    for step in &mut steps {
        if let Some(position) = step["position"].as_u64() {
            step["position"] = position.saturating_sub(1).into();
        }
    }
    let mut bubble = Bubble::assistant("cases", if live { "" } else { "Gotowe." });
    if live {
        bubble.status = "running".into();
    }
    let mut folds = Disclosure::default();
    if name.ends_with("-open") {
        for step in &steps {
            if step["run"]["kind"] == "steps" {
                folds.set(format!("cases:{}:digest", step["run"]["head"]), true);
            }
        }
    }
    bubble.iterations = steps;
    let cols = 100;
    let rows = u16::try_from(transcript::excerpt_height(&bubble, cols, &folds) + 1)?;
    let mut term = Terminal::new(TestBackend::new(cols, rows))?;
    term.draw(|frame| {
        let area = frame.area();
        transcript::render_excerpt(area, frame.buffer_mut(), &bubble, &folds, theme);
    })?;
    Ok(term)
}

fn docs_id(name: &str) -> String {
    if name.starts_with("nesting-") {
        name.to_owned()
    } else {
        format!("docs-{name}")
    }
}

fn read_json<T: serde::de::DeserializeOwned>(path: &Path) -> Result<T> {
    serde_json::from_slice(&fs::read(path).with_context(|| path.display().to_string())?)
        .with_context(|| path.display().to_string())
}

fn review_frame(mode: &str, name: &str, theme: &Theme) -> Result<Grid> {
    let root = workspace::current_workspace()?.join("apps/vis-tui");
    let inputs = root.join("fixtures/gallery/inputs");
    let term = if mode == "cases" {
        cases_frame(name, theme)?
    } else if mode == "docs" && !name.starts_with("nesting-") {
        let input = read_json(&inputs.join(format!("{}.json", docs_id(name))))?;
        let term = live_fixture::render_fixture(&input, theme);
        if name == "ask" {
            let text: String = term
                .backend()
                .buffer()
                .content()
                .iter()
                .map(|c| c.symbol())
                .collect();
            ensure!(
                !text.contains("example-only"),
                "Ask did not mask the example token"
            );
        }
        term
    } else {
        let (family, id, input, cols, rows): (_, _, Value, _, _) = if mode == "views" {
            let file = if name.starts_with("views-plain") {
                "activity-views-plain.json"
            } else if name.starts_with("views-ten") {
                "activity-views-ten.json"
            } else {
                "activity-views.json"
            };
            let input = read_json(&inputs.join(file))?;
            let open = name.ends_with("-open");
            ("views", name, input, 100, if open { 120 } else { 30 })
        } else if mode == "shell" {
            let input = read_json(&root.join("../../contract/fixtures/activity-shell.json"))?;
            (
                "shell",
                name,
                input,
                100,
                if name.ends_with("-open") { 95 } else { 27 },
            )
        } else {
            (
                "nesting",
                name,
                read_json(&inputs.join(format!("{name}.json")))?,
                80,
                20,
            )
        };
        let mut term = Terminal::new(TestBackend::new(cols, rows))?;
        term.draw(|frame| {
            let area = frame.area();
            activity_fixture::gallery_body(family, id, &input, area, frame.buffer_mut(), theme);
        })?;
        term
    };
    let id = if mode == "docs" {
        docs_id(name)
    } else {
        name.to_owned()
    };
    let mut grid = Grid::from_buffer(term.backend().buffer(), &theme.name);
    grid.id = format!("{}/{id}", theme.name);
    grid.source = Source {
        renderer: "vis-tui".to_owned(),
        input: if mode == "docs" {
            format!("fixtures/gallery/inputs/{id}.json")
        } else if mode == "views" {
            "fixtures/gallery/inputs/activity-views.json".to_owned()
        } else if mode == "cases" {
            "fixtures/gallery/inputs/run-cases.json".to_owned()
        } else {
            "contract/fixtures/activity-shell.json".to_owned()
        },
    };
    Ok(grid)
}

fn indices(n: usize, selector: &str) -> Result<Vec<usize>> {
    ensure!(n > 0, "no frames to capture");
    Ok(match selector {
        "all" => (0..n).collect(),
        "first" => vec![0],
        "last" => vec![n - 1],
        s => vec![
            s.parse::<usize>()
                .context("invalid frame selector")?
                .min(n - 1),
        ],
    })
}

fn compare_pngs(args: &[String]) -> Result<()> {
    ensure!(args.len() >= 3, "{USAGE}");
    let (old, new) = (Path::new(&args[0]), Path::new(&args[1]));
    for name in &args[2..] {
        let a = image::open(old.join(name))?.to_rgba8();
        let b = image::open(new.join(name))?.to_rgba8();
        let (w, h) = (a.width().min(b.width()), a.height().min(b.height()));
        let changed = (0..h)
            .map(|y| {
                (0..w)
                    .filter(|&x| a.get_pixel(x, y) != b.get_pixel(x, y))
                    .count()
            })
            .sum::<usize>();
        println!(
            "{name}: {}x{} -> {}x{}; {changed}/{} changed pixels in overlap",
            a.width(),
            a.height(),
            b.width(),
            b.height(),
            w * h
        );
    }
    Ok(())
}

fn main() -> Result<()> {
    let args: Vec<_> = env::args().skip(1).collect();
    let Some((mode, args)) = args.split_first() else {
        bail!("{USAGE}")
    };
    if matches!(mode.as_str(), "-h" | "--help") {
        println!("{USAGE}");
        return Ok(());
    }
    if mode == "compare" {
        return compare_pngs(args);
    }
    if mode == "review" {
        let [old, new, out] = args else {
            bail!("{USAGE}")
        };
        let old = read_json(Path::new(old))?;
        let new = read_json(Path::new(new))?;
        return Ok(write_diff_png(&old, &new, out)?);
    }
    let (mut out, mut theme_id, mut frame, mut crop) = (None, "blockether-light", "all", true);
    let mut grid_json = false;
    let mut paths = Vec::new();
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        let mut value = || {
            args.next()
                .with_context(|| format!("missing value for {arg}"))
        };
        match arg.as_str() {
            "--out" => out = Some(Path::new(value()?)),
            "--theme" => theme_id = value()?,
            "--frame" => frame = value()?,
            "--no-crop" => crop = false,
            "--grid-json" => grid_json = true,
            s if s.starts_with('-') => bail!("unknown option: {s}"),
            s => paths.push(PathBuf::from(s)),
        }
    }
    let out = out.context("--out DIR is required")?;
    let theme = Theme::by_id(theme_id).with_context(|| format!("unknown theme: {theme_id}"))?;
    let names = match mode.as_str() {
        "docs" if paths.is_empty() => DOCS.to_vec(),
        "shell" if paths.is_empty() => SHELL.to_vec(),
        "views" if paths.is_empty() => VIEWS.to_vec(),
        "cases" if paths.is_empty() => CASES.to_vec(),
        "grid" => paths
            .iter()
            .map(|p| {
                p.file_stem()
                    .and_then(|s| s.to_str())
                    .context("grid file needs a UTF-8 name")
            })
            .collect::<Result<_>>()?,
        _ => bail!("{USAGE}"),
    };
    let selected = indices(names.len(), frame)?;
    fs::create_dir_all(out)?;
    for i in selected {
        let name = names[i];
        let mut grid: Grid = if mode == "grid" {
            read_json(&paths[i])?
        } else {
            review_frame(mode, name, theme)?
        };
        if grid.palette.is_none() {
            grid.palette = Some(
                ["text-fg", "terminal-bg"]
                    .into_iter()
                    .map(|role| (role.to_owned(), theme.color(role).into()))
                    .collect(),
            );
        }
        if grid_json {
            grid.validate().map_err(anyhow::Error::msg)?;
            let id = if mode == "docs" {
                docs_id(name)
            } else {
                name.to_owned()
            };
            let file = out.join(format!("{id}.json"));
            fs::write(&file, serde_json::to_vec_pretty(&grid)?)?;
            println!("{}", file.display());
            continue;
        }
        let file = out.join(format!("{name}.png"));
        write_capture_png(&grid, &file, crop).with_context(|| file.display().to_string())?;
        println!("{}", file.display());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frame_selection() {
        for (selector, expected) in [
            ("all", &[0, 1, 2][..]),
            ("first", &[0][..]),
            ("1", &[1][..]),
            ("last", &[2][..]),
            ("900", &[2][..]),
        ] {
            assert_eq!(indices(3, selector).unwrap(), expected, "{selector}");
        }
        assert!(indices(0, "all").is_err());
    }

    #[test]
    fn docs_captures_have_valid_rows_and_expected_content() {
        for theme in Theme::all() {
            for (name, word) in [
                ("ask", "Deploy token"),
                ("live-running", "Watching"),
                ("live-stop", "Watching"),
                ("nesting-finding", "check_nesting"),
                ("nesting-clear", "check_nesting"),
            ] {
                let grid = review_frame("docs", name, theme).unwrap();
                let actual: Grid =
                    serde_json::from_slice(&serde_json::to_vec(&grid).unwrap()).unwrap();
                actual.validate().unwrap();
                assert_eq!(actual.id, format!("{}/{}", theme.name, docs_id(name)));
                assert_eq!(actual.theme, theme.name);
                let text: String = actual
                    .lines
                    .iter()
                    .flatten()
                    .map(|run| run.0.as_str())
                    .collect();
                assert!(text.contains(word), "{name}: missing {word}");
            }
        }
    }

    #[test]
    fn docs_ask_masks_the_example_token() {
        let grid = review_frame("docs", "ask", Theme::by_id("blockether-dark").unwrap()).unwrap();
        assert_eq!((grid.cols, grid.rows), (80, 36));
        let text: String = grid.lines.iter().flatten().map(|r| r.0.as_str()).collect();
        assert!(text.contains("Deploy token"));
        assert!(!text.contains("example-only"));
    }
}
