//! Select the system color scheme and encode terminal theme commands.

use ratatui::style::Color;
use serde::Deserialize;
use std::{
    io::{self, Write},
    process::Stdio,
    time::Duration,
};
use tokio::process::Command;

pub const QUERY: &str = "\x1b[?996n\x1b]11;?\x1b\\";
pub const ENABLE_REPORTS: &str = "\x1b[?2031h";
pub const DISABLE_REPORTS: &str = "\x1b[?2031l";
const RESET_COLORS: &str = "\x1b]111\x07\x1b]112\x07";

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Scheme {
    #[default]
    Light,
    Dark,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Report {
    Dsr(Scheme),
    Background(Scheme),
}

impl Report {
    pub fn scheme(self) -> Scheme {
        match self {
            Self::Dsr(scheme) | Self::Background(scheme) => scheme,
        }
    }
}

/// The DSR scheme is authoritative, regardless of report order.
pub fn terminal_report(input: &str) -> Option<Report> {
    if let Some((_, rest)) = input.rsplit_once("\x1b[?997;") {
        if rest.starts_with("1n") {
            return Some(Report::Dsr(Scheme::Dark));
        }
        if rest.starts_with("2n") {
            return Some(Report::Dsr(Scheme::Light));
        }
    }
    let (_, bg) = input.rsplit_once("\x1b]11;")?;
    let color = bg
        .strip_prefix("rgb:")
        .or_else(|| bg.strip_prefix("rgba:"))?;
    let mut parts = color.split('/');
    let channel = |s: &str| {
        let len = s.bytes().take_while(u8::is_ascii_hexdigit).count();
        if !(1..=4).contains(&len) {
            return None;
        }
        let value = u16::from_str_radix(&s[..len], 16).ok()?;
        Some(f64::from(value) / f64::from((1_u32 << (4 * len)) - 1))
    };
    let luma = 0.299 * channel(parts.next()?)?
        + 0.587 * channel(parts.next()?)?
        + 0.114 * channel(parts.next()?)?;
    Some(Report::Background(if luma > 0.5 {
        Scheme::Light
    } else {
        Scheme::Dark
    }))
}

pub fn sync_colors(
    out: &mut impl Write,
    theme: &super::Theme,
    follows_system: bool,
    tmux: bool,
    polled: bool,
) -> io::Result<()> {
    if follows_system && (tmux || polled) {
        reset_colors(out)
    } else {
        for (command, role) in [(11, "terminal-bg"), (12, "text-fg")] {
            if let Color::Rgb(r, g, b) = theme.color(role) {
                write!(out, "\x1b]{command};rgb:{r:02x}/{g:02x}/{b:02x}\x07")?;
            }
        }
        out.flush()
    }
}

pub fn reset_colors(out: &mut impl Write) -> io::Result<()> {
    out.write_all(RESET_COLORS.as_bytes())?;
    out.flush()
}

pub fn colorfgbg(value: &str) -> Option<Scheme> {
    let (_, field) = value.trim_end().rsplit_once(';')?;
    if field.is_empty() || field.len() > 2 || !field.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    match field.parse::<u8>().ok()? {
        0..=6 | 8 => Some(Scheme::Dark),
        7 | 9..=15 => Some(Scheme::Light),
        _ => None,
    }
}

async fn command(argv: &[&str]) -> Option<String> {
    let output = tokio::time::timeout(
        Duration::from_secs(1),
        Command::new(argv[0])
            .args(&argv[1..])
            .stdin(Stdio::null())
            .stderr(Stdio::null())
            .kill_on_drop(true)
            .output(),
    )
    .await
    .ok()?
    .ok()?;
    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).trim().to_owned())
}

const PORTAL: &[&[&str]] = &[
    &[
        "gdbus",
        "call",
        "--session",
        "--dest",
        "org.freedesktop.portal.Desktop",
        "--object-path",
        "/org/freedesktop/portal/desktop",
        "--method",
        "org.freedesktop.portal.Settings.ReadOne",
        "org.freedesktop.appearance",
        "color-scheme",
    ],
    &[
        "dbus-send",
        "--session",
        "--print-reply=literal",
        "--dest=org.freedesktop.portal.Desktop",
        "/org/freedesktop/portal/desktop",
        "org.freedesktop.portal.Settings.Read",
        "string:org.freedesktop.appearance",
        "string:color-scheme",
    ],
];

async fn linux_scheme() -> Option<Scheme> {
    for argv in PORTAL {
        if let Some(reply) = command(argv).await
            && let Some((_, value)) = reply.split_once("uint32 ")
            && let Some(byte) = value.bytes().next().filter(u8::is_ascii_digit)
        {
            return Some(if byte == b'1' {
                Scheme::Dark
            } else {
                Scheme::Light
            });
        }
    }
    command(&[
        "gsettings",
        "get",
        "org.gnome.desktop.interface",
        "color-scheme",
    ])
    .await
    .map(|s| {
        if s.contains("dark") {
            Scheme::Dark
        } else {
            Scheme::Light
        }
    })
}

async fn windows_scheme() -> Option<Scheme> {
    let value = command(&[
        "reg.exe",
        "query",
        r"HKCU\Software\Microsoft\Windows\CurrentVersion\Themes\Personalize",
        "/v",
        "AppsUseLightTheme",
    ])
    .await?;
    for line in value.lines() {
        let mut fields = line.split_whitespace();
        if fields.next() == Some("AppsUseLightTheme") && fields.next() == Some("REG_DWORD") {
            let digits: String = fields
                .next()?
                .strip_prefix("0x")?
                .chars()
                .take_while(char::is_ascii_digit)
                .collect();
            return Some(if digits.parse::<u64>().ok()? == 0 {
                Scheme::Dark
            } else {
                Scheme::Light
            });
        }
    }
    None
}

/// If the terminal did not answer, use its environment, then the platform.
pub async fn detect(env: impl Fn(&str) -> Option<String>) -> Option<Scheme> {
    if let Some(s) = env("COLORFGBG").as_deref().and_then(colorfgbg) {
        return Some(s);
    }
    if ["SSH_CONNECTION", "SSH_TTY", "SSH_CLIENT"]
        .iter()
        .any(|key| env(key).is_some_and(|s| !s.is_empty()))
    {
        return None;
    }
    match std::env::consts::OS {
        "macos" => Some(
            if command(&["defaults", "read", "-g", "AppleInterfaceStyle"])
                .await
                .as_deref()
                == Some("Dark")
            {
                Scheme::Dark
            } else {
                Scheme::Light
            },
        ),
        "linux" => {
            if (env("WSL_DISTRO_NAME").is_some()
                || env("WSL_INTEROP").is_some()
                || std::fs::read_to_string("/proc/version")
                    .is_ok_and(|v| v.to_lowercase().contains("microsoft")))
                && let Some(scheme) = windows_scheme().await
            {
                return Some(scheme);
            }
            linux_scheme().await
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn osc_and_dsr_use_the_threshold_and_precedence() {
        for (report, expected) in [
            (
                "\x1b]11;rgb:ffff/0000/0000\x07",
                Some(Report::Background(Scheme::Dark)),
            ),
            (
                "\x1b]11;rgba:0/f/0/f\x1b\\",
                Some(Report::Background(Scheme::Light)),
            ),
            (
                "\x1b[?997;2n\x1b]11;rgb:0000/0000/0000\x07",
                Some(Report::Dsr(Scheme::Light)),
            ),
            ("\x1b]11;rgb:gg/0/0\x07", None),
        ] {
            assert_eq!(terminal_report(report), expected, "{report:?}");
        }
    }

    #[test]
    fn auto_resets_default_colors_in_tmux() {
        let mut out = Vec::new();
        let theme = crate::Theme::resolve(Some(crate::AUTO_ID), Scheme::Dark);
        sync_colors(&mut out, theme, true, true, false).unwrap();
        assert_eq!(out, b"\x1b]111\x07\x1b]112\x07");
    }

    #[tokio::test]
    async fn ssh_uses_only_terminal_hint() {
        assert_eq!(
            detect(|key| match key {
                "COLORFGBG" => Some("0;default;15  ".into()),
                "SSH_TTY" => Some("/dev/pts/1".into()),
                _ => None,
            })
            .await,
            Some(Scheme::Light)
        );
        assert_eq!(
            detect(|key| (key == "SSH_CLIENT").then(|| "set".into())).await,
            None
        );
    }
}
