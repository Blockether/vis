//! The word-wrapped CLI table of Vis: a header, a rule, and rows whose cells
//! wrap inside their columns. The table grows to the terminal width.

/// One table column.
#[derive(Clone, Copy)]
pub(super) struct Column {
    pub label: &'static str,
    pub width: usize,
    pub right: bool,
    /// The column takes a share of the extra width. When no column is marked,
    /// the last column takes all of it.
    pub grow: bool,
}

impl Column {
    pub(super) const fn left(label: &'static str, width: usize) -> Self {
        Self {
            label,
            width,
            right: false,
            grow: false,
        }
    }

    pub(super) const fn right(label: &'static str, width: usize) -> Self {
        Self {
            right: true,
            ..Self::left(label, width)
        }
    }

    pub(super) const fn grow(self) -> Self {
        Self { grow: true, ..self }
    }
}

const FALLBACK_WIDTH: usize = 120;

/// The terminal width: `COLUMNS`, then the controlling terminal, then 120.
pub(super) fn terminal_width() -> usize {
    std::env::var("COLUMNS")
        .ok()
        .and_then(|s| s.trim().parse::<usize>().ok())
        .filter(|n| *n > 0)
        .or_else(tty_width)
        .unwrap_or(FALLBACK_WIDTH)
}

#[cfg(unix)]
fn tty_width() -> Option<usize> {
    use std::os::fd::AsRawFd;
    let tty = std::fs::File::open("/dev/tty").ok()?;
    let mut size = libc::winsize {
        ws_row: 0,
        ws_col: 0,
        ws_xpixel: 0,
        ws_ypixel: 0,
    };
    // SAFETY: TIOCGWINSZ writes one winsize value to a valid pointer.
    let ok = unsafe { libc::ioctl(tty.as_raw_fd(), libc::TIOCGWINSZ, &raw mut size) } == 0;
    (ok && size.ws_col > 0).then_some(usize::from(size.ws_col))
}

#[cfg(not(unix))]
fn tty_width() -> Option<usize> {
    None
}

fn table_width(columns: &[Column]) -> usize {
    let cells: usize = columns.iter().map(|c| c.width).sum();
    cells
        .saturating_add(2)
        .saturating_add(columns.len().saturating_sub(1).saturating_mul(3))
}

fn expand(columns: &[Column], target: usize) -> Vec<Column> {
    let mut out = columns.to_vec();
    let extra = target.saturating_sub(table_width(columns));
    if extra == 0 || out.is_empty() {
        return out;
    }
    let mut grow: Vec<usize> = (0..out.len())
        .filter(|&i| out.get(i).is_some_and(|c| c.grow))
        .collect();
    if grow.is_empty() {
        grow.push(out.len().saturating_sub(1));
    }
    let base = extra.checked_div(grow.len()).unwrap_or_default();
    let remainder = extra.checked_rem(grow.len()).unwrap_or_default();
    for (n, &i) in grow.iter().enumerate() {
        if let Some(column) = out.get_mut(i) {
            column.width = column
                .width
                .saturating_add(base)
                .saturating_add(usize::from(n < remainder));
        }
    }
    out
}

fn split_at_chars(text: &str, count: usize) -> (&str, &str) {
    let at = text
        .char_indices()
        .nth(count)
        .map_or(text.len(), |(i, _)| i);
    text.split_at(at)
}

/// Wrap `text` at whitespace into lines of at most `width` characters. A word
/// longer than the column is broken.
pub(super) fn wrap(text: &str, width: usize) -> Vec<String> {
    if text.trim().is_empty() {
        return vec![String::new()];
    }
    if text.chars().count() <= width {
        return vec![text.to_owned()];
    }
    let width = width.max(1);
    let mut lines = Vec::new();
    let mut line = String::new();
    let mut words: std::collections::VecDeque<String> =
        text.split_whitespace().map(str::to_owned).collect();
    while let Some(word) = words.pop_front() {
        let len = word.chars().count();
        if len > width {
            let (head, tail) = split_at_chars(&word, width);
            if !line.is_empty() {
                lines.push(std::mem::take(&mut line));
            }
            line = head.to_owned();
            words.push_front(tail.to_owned());
        } else if line.trim().is_empty() {
            line = word;
        } else if line.chars().count().saturating_add(1).saturating_add(len) <= width {
            line.push(' ');
            line.push_str(&word);
        } else {
            lines.push(std::mem::replace(&mut line, word));
        }
    }
    if !line.is_empty() {
        lines.push(line);
    }
    lines
}

fn pad(text: &str, width: usize, right: bool) -> String {
    let fill = " ".repeat(width.saturating_sub(text.chars().count()));
    if right {
        format!("{fill}{text}")
    } else {
        format!("{text}{fill}")
    }
}

/// Write the table for this terminal width.
pub(super) fn render(text: &mut String, columns: &[Column], rows: &[Vec<String>]) {
    render_width(text, columns, rows, terminal_width());
}

pub(super) fn render_width(
    text: &mut String,
    columns: &[Column],
    rows: &[Vec<String>],
    width: usize,
) {
    let columns = expand(columns, width);
    let header: Vec<String> = columns
        .iter()
        .map(|c| pad(c.label, c.width, false))
        .collect();
    text.push(' ');
    text.push_str(&header.join(" │ "));
    text.push_str(" \n─");
    let rule: Vec<String> = columns.iter().map(|c| "─".repeat(c.width)).collect();
    text.push_str(&rule.join("─┼─"));
    text.push_str("─\n");
    for row in rows {
        let cells: Vec<Vec<String>> = columns
            .iter()
            .enumerate()
            .map(|(i, c)| wrap(row.get(i).map_or("", String::as_str), c.width))
            .collect();
        let height = cells.iter().map(Vec::len).max().unwrap_or(1).max(1);
        for line in 0..height {
            let parts: Vec<String> = columns
                .iter()
                .zip(&cells)
                .map(|(c, lines)| pad(lines.get(line).map_or("", String::as_str), c.width, c.right))
                .collect();
            text.push(' ');
            text.push_str(&parts.join(" │ "));
            text.push_str(" \n");
        }
    }
}

/// A time in milliseconds as `dd-MM-yyyy HH:mm` in the local time zone, as Vis shows it.
pub(super) fn date(ms: i64) -> String {
    let (year, month, day, hour, minute) = local_parts(ms);
    format!("{day:02}-{month:02}-{year:04} {hour:02}:{minute:02}")
}

#[cfg(unix)]
fn local_parts(ms: i64) -> (i64, i64, i64, i64, i64) {
    let seconds = libc::time_t::try_from(ms.div_euclid(1000)).unwrap_or_default();
    // SAFETY: an all-zero `tm` is a valid value for localtime_r to overwrite.
    let mut tm: libc::tm = unsafe { std::mem::zeroed() };
    // SAFETY: localtime_r reads one time_t and writes one tm, both valid.
    if unsafe { libc::localtime_r(&raw const seconds, &raw mut tm) }.is_null() {
        return utc_parts(ms);
    }
    (
        i64::from(tm.tm_year).saturating_add(1900),
        i64::from(tm.tm_mon).saturating_add(1),
        i64::from(tm.tm_mday),
        i64::from(tm.tm_hour),
        i64::from(tm.tm_min),
    )
}

#[cfg(not(unix))]
fn local_parts(ms: i64) -> (i64, i64, i64, i64, i64) {
    utc_parts(ms)
}

/// Civil date from days since 1970-01-01 (Howard Hinnant's algorithm).
fn utc_parts(ms: i64) -> (i64, i64, i64, i64, i64) {
    let seconds = ms.div_euclid(1000);
    let days = seconds.div_euclid(86_400);
    let of_day = seconds.rem_euclid(86_400);
    let z = days.saturating_add(719_468);
    let era = z.div_euclid(146_097);
    let doe = z.rem_euclid(146_097);
    // All values are small and not negative here: saturating steps keep the
    // arithmetic total.
    let yoe = doe
        .saturating_sub(doe.div_euclid(1460))
        .saturating_add(doe.div_euclid(36_524))
        .saturating_sub(doe.div_euclid(146_096))
        .div_euclid(365);
    let doy = doe.saturating_sub(
        yoe.saturating_mul(365)
            .saturating_add(yoe.div_euclid(4))
            .saturating_sub(yoe.div_euclid(100)),
    );
    let mp = doy.saturating_mul(5).saturating_add(2).div_euclid(153);
    let day = doy
        .saturating_sub(mp.saturating_mul(153).saturating_add(2).div_euclid(5))
        .saturating_add(1);
    let month = if mp < 10 {
        mp.saturating_add(3)
    } else {
        mp.saturating_sub(9)
    };
    let year = yoe
        .saturating_add(era.saturating_mul(400))
        .saturating_add(i64::from(month <= 2));
    (
        year,
        month,
        day,
        of_day.div_euclid(3600),
        of_day.rem_euclid(3600).div_euclid(60),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn utc_parts_are_civil_dates() {
        for (millis, expected) in [
            (0, (1970, 1, 1, 0, 0)),
            (1_796_669_274_066, (2026, 12, 7, 18, 47)),
            (951_782_400_000, (2000, 2, 29, 0, 0)),
        ] {
            assert_eq!(utc_parts(millis), expected, "{millis}");
        }
    }

    #[test]
    fn wraps_words_and_breaks_long_words() {
        for (text, width, expected) in [
            ("", 5, &[""][..]),
            ("abc", 5, &["abc"][..]),
            ("one two three", 7, &["one two", "three"][..]),
            ("abcdefghij", 4, &["abcd", "efgh", "ij"][..]),
            ("unverified", 6, &["unveri", "fied"][..]),
        ] {
            assert_eq!(wrap(text, width), expected, "{text:?} at {width}");
        }
    }

    /// The rows of `vis-agent providers list` in the recorded Vis table.
    #[test]
    fn renders_the_recorded_vis_table() {
        let columns = [
            Column::left("ID", 18),
            Column::left("Label", 28),
            Column::left("Auth", 6),
            Column::right("Catalog RPM", 11),
            Column::right("Catalog TPM", 12),
            Column::left("Base URL", 36),
        ];
        let mut text = String::new();
        render_width(
            &mut text,
            &columns,
            &[vec![
                "alibaba-coding-plan".into(),
                "Alibaba (Coding Plan)".into(),
                "unverified".into(),
                "-".into(),
                "-".into(),
                "https://coding-intl.dashscope.aliyuncs.com/v1".into(),
            ]],
            80,
        );
        assert_eq!(
            text,
            " ID                 │ Label                        │ Auth   │ Catalog RPM │ Catalog TPM  │ Base URL                             \n\
             ────────────────────┼──────────────────────────────┼────────┼─────────────┼──────────────┼──────────────────────────────────────\n \
             alibaba-coding-pla │ Alibaba (Coding Plan)        │ unveri │           - │            - │ https://coding-intl.dashscope.aliyun \n \
             n                  │                              │ fied   │             │              │ cs.com/v1                            \n"
        );
    }

    #[test]
    fn grows_marked_columns_to_the_terminal_width() {
        let columns = [
            Column::left("ID", 4),
            Column::left("Name", 4).grow(),
            Column::left("Root", 4).grow(),
        ];
        let grown = expand(&columns, table_width(&columns) + 5);
        assert_eq!(grown.iter().map(|c| c.width).collect::<Vec<_>>(), [4, 7, 6]);
        let last = expand(&[Column::left("A", 1), Column::left("B", 1)], 10);
        assert_eq!(last.iter().map(|c| c.width).collect::<Vec<_>>(), [1, 4]);
    }
}
