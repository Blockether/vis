use crate::terminal::{Mark, Terminal};
use crate::{clock::Clock, grid};
use anyhow::{Context, Result, bail, ensure};
use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
    time::Duration,
};

#[derive(Debug, PartialEq, Eq)]
enum Step {
    Clock(i64),
    Tick(u32),
    Release(u32),
    WaitText(String, bool, Duration),
    WaitAt(Mark, Duration),
    WaitIdle(Duration),
    WaitExit(u32, Duration),
    Keys(Vec<String>),
    Paste(String),
    Send(Vec<u8>),
    Mouse(String, u16, u16),
    ClickMarker(char),
    Resize(u16, u16),
    GuardFrames(String),
    GuardAnchor(Option<Mark>),
    GuardReading(String),
    EndGuard,
    Sleep(Duration),
    Snap(String, Vec<Mark>),
}

pub struct Script {
    path: PathBuf,
    steps: Vec<(usize, Step)>,
    clock_epoch: Option<i64>,
}

fn duration(value: &str) -> Result<Duration> {
    Ok(Duration::from_millis(
        value.parse::<u32>().context("invalid milliseconds")?.into(),
    ))
}

fn wait_timeout(fields: &[&str]) -> Result<Duration> {
    match fields {
        [] => Ok(Duration::from_secs(60)),
        [ms] => duration(ms),
        _ => bail!("expected one optional timeout"),
    }
}

fn mark(row: &str, col: &str, text: &str) -> Result<Mark> {
    let (row, col) = (row.parse::<i16>()?, col.parse::<u16>()?);
    ensure!(row != 0 && col != 0, "positions are one-based");
    ensure!(!text.is_empty(), "a position needs text");
    Ok(Mark {
        row,
        col,
        text: text.to_owned(),
    })
}

fn step(fields: &[&str]) -> Result<Step> {
    Ok(match fields {
        ["clock", millis] => {
            let millis = millis.parse().context("invalid clock epoch")?;
            ensure!(millis >= 0, "clock epoch must be non-negative");
            Step::Clock(millis)
        }
        ["tick", millis] => {
            let millis = millis.parse().context("invalid tick length")?;
            ensure!(millis > 0, "tick length must be positive");
            Step::Tick(millis)
        }
        ["release", step] => Step::Release(step.parse().context("invalid replay step")?),
        [op @ ("wait-text" | "wait-gone"), text, timeout @ ..] => Step::WaitText(
            (*text).to_owned(),
            *op == "wait-text",
            wait_timeout(timeout)?,
        ),
        ["wait-at", row, col, text, timeout @ ..] => {
            Step::WaitAt(mark(row, col, text)?, wait_timeout(timeout)?)
        }
        ["wait-idle", ms] => Step::WaitIdle(duration(ms)?),
        ["wait-exit", code, ms] => Step::WaitExit(code.parse()?, duration(ms)?),
        ["keys", more @ ..] if !more.is_empty() => {
            Step::Keys(more.iter().map(|s| (*s).into()).collect())
        }
        ["paste", text] => Step::Paste((*text).to_owned()),
        ["send-hex", bytes @ ..] if !bytes.is_empty() => Step::Send(
            bytes
                .iter()
                .map(|b| u8::from_str_radix(b, 16))
                .collect::<Result<_, _>>()?,
        ),
        ["mouse", "click-marker", glyph] => Step::ClickMarker(glyph.parse()?),
        [
            "mouse",
            op @ ("click" | "press" | "drag" | "release" | "move" | "wheel" | "wheel-up"
            | "wheel-down"),
            row,
            col,
        ] => Step::Mouse((*op).to_owned(), row.parse()?, col.parse()?),
        ["resize", cols, rows] => Step::Resize(cols.parse()?, rows.parse()?),
        ["guard-frames", text] if !text.is_empty() => Step::GuardFrames((*text).to_owned()),
        ["guard-anchor", row, col, text] => Step::GuardAnchor(Some(mark(row, col, text)?)),
        ["guard-reading", text] if !text.is_empty() => Step::GuardReading((*text).to_owned()),
        ["guard-anchor", "off"] => Step::GuardAnchor(None),
        ["end-guard"] => Step::EndGuard,
        ["sleep", ms] => Step::Sleep(duration(ms)?),
        ["snap", name, markers @ ..]
            if !name.is_empty()
                && name
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-')) =>
        {
            let (triples, remainder) = markers.as_chunks::<3>();
            ensure!(remainder.is_empty(), "expected ROW COL TEXT for each mark");
            let marks = triples
                .iter()
                .map(|[row, col, text]| mark(row, col, text))
                .collect::<Result<_>>()?;
            Step::Snap((*name).to_owned(), marks)
        }
        _ => bail!("invalid script step"),
    })
}

impl Script {
    pub fn load(path: &Path) -> Result<Self> {
        let text = fs::read_to_string(path).with_context(|| format!("read {}", path.display()))?;
        let mut steps = Vec::new();
        let mut snaps = BTreeSet::new();
        let mut clock_epoch = None;
        for (index, line) in text.lines().enumerate() {
            let line = line.trim();
            if line.is_empty() || line.starts_with('#') {
                continue;
            }
            let next = (|| {
                let mut fields = shell_words::split(line)?;
                // Preserve the distinction between a literal named key and a named key.
                if let Some(keys) = line
                    .strip_prefix("keys")
                    .filter(|s| s.starts_with(char::is_whitespace))
                {
                    fields = vec!["keys".into()];
                    fields.extend(key_fields(keys)?);
                }
                let parts: Vec<_> = fields.iter().map(String::as_str).collect();
                let next = step(&parts)?;
                match &next {
                    Step::Clock(epoch) => {
                        ensure!(steps.is_empty(), "clock must be the first step");
                        clock_epoch = Some(*epoch);
                    }
                    Step::Tick(_) => ensure!(clock_epoch.is_some(), "tick requires a clock"),
                    Step::Snap(name, _) => {
                        ensure!(snaps.insert(name.clone()), "duplicate snap {name}")
                    }
                    _ => {}
                }
                Ok::<_, anyhow::Error>(next)
            })()
            .with_context(|| format!("{}:{}", path.display(), index + 1))?;
            steps.push((index + 1, next));
        }
        let exits = matches!(steps.last(), Some((_, Step::WaitExit(..))));
        ensure!(
            !snaps.is_empty() || exits,
            "{} has no snapshots or exit check",
            path.display()
        );
        ensure!(
            !steps
                .iter()
                .take(steps.len().saturating_sub(1))
                .any(|(_, step)| matches!(step, Step::WaitExit(..))),
            "wait-exit must be the final step"
        );
        Ok(Self {
            path: path.to_owned(),
            steps,
            clock_epoch,
        })
    }

    pub fn clock_epoch(&self) -> Option<i64> {
        self.clock_epoch
    }

    pub fn execute(
        &self,
        terminal: &mut Terminal,
        out: &Path,
        mut clock: Option<&mut Clock>,
    ) -> Result<()> {
        fs::create_dir_all(out)?;
        for (line, step) in &self.steps {
            let result = match step {
                Step::Clock(_) => Ok(()),
                Step::Release(step) => {
                    let dir = std::env::var_os("TUIDIFF_GATE_DIR");
                    if let Some(dir) = dir {
                        fs::write(PathBuf::from(dir).join(step.to_string()), []).map_err(Into::into)
                    } else {
                        Err(anyhow::anyhow!("release needs TUIDIFF_GATE_DIR"))
                    }
                }
                Step::Tick(ms) => clock
                    .as_deref_mut()
                    .context("missing test clock")
                    .and_then(|clock| clock.tick(*ms, terminal)),
                Step::WaitText(text, present, timeout) => {
                    terminal.wait_text(text, *present, *timeout)
                }
                Step::WaitAt(mark, timeout) => {
                    terminal.wait_marks(std::slice::from_ref(mark), *timeout)
                }
                Step::WaitIdle(quiet) => terminal.wait_idle(*quiet),
                Step::WaitExit(code, timeout) => terminal.wait_exit(*code, *timeout),
                Step::Keys(keys) => terminal.keys(keys),
                Step::Paste(text) => terminal.paste(text),
                Step::Send(bytes) => terminal.send(bytes),
                Step::Mouse(op, row, col) => terminal.mouse(op, *row, *col),
                Step::ClickMarker(ch) => terminal.click_marker(*ch),
                Step::Resize(cols, rows) => terminal.resize(*cols, *rows),
                Step::GuardFrames(text) => terminal.guard_frames(text),
                Step::GuardAnchor(anchor) => terminal.guard_anchor(anchor.clone()),
                Step::GuardReading(prefix) => terminal.guard_reading_row(prefix),
                Step::EndGuard => terminal.end_guard(),
                Step::Sleep(time) => terminal.pump_for(*time),
                Step::Snap(name, marks) => {
                    let ready = if marks.is_empty() {
                        terminal.pump_for(Duration::ZERO)
                    } else {
                        terminal.wait_marks(marks, Duration::from_secs(60))
                    };
                    ready.and_then(|()| grid::snapshot(terminal, &self.path, name, out))
                }
            };
            if let Err(error) = result {
                // Save the screen when a step fails.
                let _ = fs::write(out.join("failure.txt"), terminal.plain());
                return Err(error).with_context(|| format!("{}:{}", self.path.display(), line));
            }
        }
        if matches!(self.steps.last(), Some((_, Step::WaitExit(..)))) {
            return Ok(());
        }
        terminal.check_child()
    }
}

// A quoted token is always literal. A prefixed NUL is internal and never sent to the PTY.
fn key_fields(mut text: &str) -> Result<Vec<String>> {
    let mut keys = Vec::new();
    while !text.trim_start().is_empty() {
        text = text.trim_start();
        let mut quote = None;
        let mut escape = false;
        let mut end = text.len();
        for (i, ch) in text.char_indices() {
            if escape {
                escape = false;
                continue;
            }
            if ch == '\\' && quote != Some('\'') {
                escape = true;
                continue;
            }
            match (quote, ch) {
                (Some(q), c) if q == c => quote = None,
                (None, '\'' | '"') => quote = Some(ch),
                (None, c) if c.is_whitespace() => {
                    end = i;
                    break;
                }
                _ => {}
            }
        }
        let token = &text[..end];
        if token.starts_with('#') {
            break;
        }
        let mut fields = shell_words::split(token)?;
        let mut value = fields.pop().context("missing key")?;
        if token.starts_with(['"', '\'']) {
            value.insert(0, '\0');
        }
        keys.push(value);
        text = &text[end..];
    }
    Ok(keys)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn quoted_keys_are_literal() {
        assert_eq!(
            key_fields(
                r#"Up \"Enter\" \"C-s hello\" C-x 'a b' # comment"#.replace("\\\"", "\"").as_str()
            )
            .unwrap(),
            ["Up", "\0Enter", "\0C-s hello", "C-x", "\0a b"]
        );
    }

    #[test]
    fn clock_must_precede_other_steps() {
        let folder = tempfile::tempdir().unwrap();
        let file = folder.path().join("clock.tuid");
        for (text, error) in [
            ("snap first\nclock 1000", "clock must be the first step"),
            ("tick 100\nsnap first", "tick requires a clock"),
            (
                "clock 0\ntick 0\nsnap first",
                "tick length must be positive",
            ),
            ("clock -1\nsnap first", "clock epoch must be non-negative"),
        ] {
            fs::write(&file, text).unwrap();
            let err = Script::load(&file).err().unwrap();
            assert!(format!("{err:#}").contains(error));
        }
        fs::write(&file, "# fixed time\nclock 1000\ntick 100\nsnap first").unwrap();
        let script = Script::load(&file).unwrap();
        assert_eq!(script.clock_epoch(), Some(1000));
        assert_eq!(script.steps[1].1, Step::Tick(100));
    }

    #[test]
    fn script_checks_arguments_and_snapshot_names() {
        for (fields, expected) in [
            (&["snap", "../outside"][..], None),
            (&["snap", "state", "2", "1"][..], None),
            (&["wait-at", "0", "1", "title"][..], None),
            (&["wait-idle", "-1"][..], None),
            (&["wait-exit", "-1", "3000"][..], None),
            (
                &["wait-gone", "Notice", "2000"][..],
                Some(Step::WaitText(
                    "Notice".into(),
                    false,
                    Duration::from_secs(2),
                )),
            ),
            (
                &["wait-exit", "0", "3000"][..],
                Some(Step::WaitExit(0, Duration::from_secs(3))),
            ),
            (&["resize", "120", "40"][..], Some(Step::Resize(120, 40))),
        ] {
            assert_eq!(step(fields).ok(), expected, "{fields:?}");
        }
    }
}
