//! One line of the gateway log: the UTC time, the session when known, the text.
//!
//! The gateway log is standard error. Each line starts with the time, so a
//! stall can be dated, and with `session=<id>` when the writer knows one, so
//! the lines of one session can be found with grep.

use std::{
    fmt,
    io::Write as _,
    time::{SystemTime, UNIX_EPOCH},
};

/// Write one line to the gateway log.
pub fn line(session: Option<&str>, text: fmt::Arguments<'_>) {
    let ms = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |d| i64::try_from(d.as_millis()).unwrap_or(i64::MAX));
    std::io::stderr()
        .lock()
        .write_all(format(ms, session, text).as_bytes())
        .unwrap_or_default();
}

/// The text of one line: `2026-12-10T03:30:33.123Z session=<id> text`.
pub fn format(ms: i64, session: Option<&str>, text: fmt::Arguments<'_>) -> String {
    let (year, month, day, hour, minute) = utc_parts(ms);
    let second = ms.div_euclid(1000).rem_euclid(60);
    let milli = ms.rem_euclid(1000);
    let mut out = std::format!(
        "{year:04}-{month:02}-{day:02}T{hour:02}:{minute:02}:{second:02}.{milli:03}Z "
    );
    if let Some(session) = session.filter(|s| !s.is_empty()) {
        out.push_str("session=");
        out.push_str(session);
        out.push(' ');
    }
    out.push_str(&text.to_string());
    if !out.ends_with('\n') {
        out.push('\n');
    }
    out
}

/// Civil date from days since 1970-01-01 (Howard Hinnant's algorithm).
pub fn utc_parts(ms: i64) -> (i64, i64, i64, i64, i64) {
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
    fn a_line_has_the_time_and_the_session() {
        // 2026-12-10T03:30:33.123Z
        let ms = 1_796_873_433_123;
        assert_eq!(
            format(
                ms,
                Some("831ea134"),
                format_args!("hook failed: {}", "stopped")
            ),
            "2026-12-10T03:30:33.123Z session=831ea134 hook failed: stopped\n"
        );
        assert_eq!(
            format(ms, None, format_args!("listening")),
            "2026-12-10T03:30:33.123Z listening\n"
        );
        assert_eq!(
            format(ms, Some(""), format_args!("x\n")),
            "2026-12-10T03:30:33.123Z x\n"
        );
    }
}
