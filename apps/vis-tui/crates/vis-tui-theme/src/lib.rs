//! Theme data and color calculations for terminal views.

pub mod system;

use ratatui::style::Color;
use serde::Deserialize;
use serde_json::Value;
use std::{collections::BTreeMap, sync::LazyLock};
pub use system::Scheme;

pub const DEFAULT_ID: &str = "blockether-light";
pub const AUTO_ID: &str = "auto";

pub trait Palette {
    fn color(&self, role: &str) -> Option<Color>;

    fn contrast_ink(&self, bg: Color) -> Color {
        let fg = self.color("dialog-fg").unwrap_or_default();
        let surface = self.color("dialog-bg").unwrap_or_default();
        if (luminance(bg, false) - luminance(fg, false)).abs()
            >= (luminance(bg, false) - luminance(surface, false)).abs()
        {
            fg
        } else {
            surface
        }
    }

    fn zebra_bg(&self, bg: Color) -> Color {
        mix_color(bg, self.color("text-fg").unwrap_or_default(), 0.1)
    }

    fn table_head_bg(&self, bg: Color) -> Color {
        mix_color(bg, self.color("text-fg").unwrap_or_default(), 0.82)
    }

    fn legible_ink(&self, ink: Color, bg: Color) -> Color {
        let text = self.color("text-fg").unwrap_or(Color::Reset);
        let black = Color::Rgb(0, 0, 0);
        let white = Color::Rgb(255, 255, 255);
        let target = if contrast_ratio(text, bg) >= 4.5 {
            text
        } else if contrast_ratio(black, bg) > contrast_ratio(white, bg) {
            black
        } else {
            white
        };
        (0..20)
            .map(|step| mix_color(ink, target, 0.05 * f64::from(step)))
            .find(|color| contrast_ratio(*color, bg) >= 4.5)
            .unwrap_or(target)
    }
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct Theme {
    pub name: String,
    pub display_name: String,
    pub mode: Scheme,
    #[serde(deserialize_with = "decode_palette")]
    palette: BTreeMap<String, Color>,
    pub fonts: BTreeMap<String, Font>,
    pub widths: BTreeMap<String, f64>,
    pub spacing: BTreeMap<String, Value>,
    pub settings: BTreeMap<String, Value>,
}

#[derive(Debug, Deserialize, serde::Serialize, PartialEq, Eq)]
pub struct Font {
    pub family: String,
    pub size: String,
    pub weight: String,
    pub style: String,
}

fn decode_palette<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<BTreeMap<String, Color>, D::Error> {
    BTreeMap::<String, String>::deserialize(input)?
        .into_iter()
        .map(|(role, rgb)| {
            rgb.parse::<Color>()
                .map(|color| (role, color))
                .map_err(serde::de::Error::custom)
        })
        .collect()
}

// Read each theme from its palette file.
const TABLES: &[&str] = &[
    include_str!("../../../fixtures/theme/blockether-dark.json"),
    include_str!("../../../fixtures/theme/blockether-light.json"),
    include_str!("../../../fixtures/theme/solarized-dark.json"),
    include_str!("../../../fixtures/theme/solarized-light.json"),
    include_str!("../../../fixtures/theme/tokyonight-day.json"),
    include_str!("../../../fixtures/theme/tokyonight-moon.json"),
    include_str!("../../../fixtures/theme/tokyonight-night.json"),
    include_str!("../../../fixtures/theme/tokyonight-storm.json"),
    include_str!("../../../fixtures/theme/vis-dark.json"),
    include_str!("../../../fixtures/theme/vis-light.json"),
];

static BUILTINS: LazyLock<BTreeMap<String, Theme>> = LazyLock::new(|| {
    TABLES
        .iter()
        .map(|json| {
            let theme: Theme = serde_json::from_str(json).expect("valid built-in theme table");
            (theme.name.clone(), theme)
        })
        .collect()
});

impl Theme {
    pub fn all() -> impl Iterator<Item = &'static Theme> {
        BUILTINS.values()
    }

    pub fn by_id(id: &str) -> Option<&'static Self> {
        BUILTINS.get(id.trim())
    }

    pub fn follows_system(id: Option<&str>) -> bool {
        id.is_some_and(|id| Self::by_id(id).is_none())
    }

    pub fn resolve(id: Option<&str>, scheme: Scheme) -> &'static Self {
        let name = match (id, scheme) {
            (None, _) => DEFAULT_ID,
            (Some(id), _) if Self::by_id(id).is_some() => id,
            (_, Scheme::Dark) => "blockether-dark",
            _ => DEFAULT_ID,
        };
        Self::by_id(name).expect("built-in theme")
    }

    /// Use the terminal default if the role is not in this palette.
    pub fn color(&self, role: &str) -> Color {
        Palette::color(self, role).unwrap_or(Color::Reset)
    }

    pub fn contrast_ink(&self, bg: Color) -> Color {
        Palette::contrast_ink(self, bg)
    }

    pub fn chip_tint(&self, tint: &str) -> (Color, Color) {
        let c = |role| self.color(role);
        match tint {
            "git" => (c("header-active-tab-fg"), c("code-success-fg")),
            "warning" => (
                self.contrast_ink(c("warning-button-bg")),
                c("warning-button-bg"),
            ),
            "error" => (c("header-active-tab-fg"), c("footer-error-fg")),
            _ => (c("button-fg"), c("button-bg")),
        }
    }

    pub fn legible_ink(&self, ink: Color, bg: Color) -> Color {
        Palette::legible_ink(self, ink, bg)
    }

    pub fn dirty_fg(&self) -> Color {
        mix_color(Color::Rgb(169, 112, 63), self.color("text-fg"), 0.38)
    }

    pub fn zebra_bg(&self, bg: Color) -> Color {
        Palette::zebra_bg(self, bg)
    }

    pub fn field_resting_bg(&self, dialog_bg: Color) -> Color {
        mix_color(self.color("input-field-bg"), dialog_bg, 0.6)
    }

    pub fn table_head_bg(&self, bg: Color) -> Color {
        Palette::table_head_bg(self, bg)
    }
}

impl Palette for Theme {
    fn color(&self, role: &str) -> Option<Color> {
        self.palette.get(role).copied()
    }
}

pub fn mix_color(a: Color, b: Color, ratio: f64) -> Color {
    if let (Color::Rgb(ar, ag, ab), Color::Rgb(br, bg, bb)) = (a, b) {
        let mix =
            |a: u8, b: u8| ((1.0 - ratio) * f64::from(a) + ratio * f64::from(b)).round() as u8;
        Color::Rgb(mix(ar, br), mix(ag, bg), mix(ab, bb))
    } else {
        a
    }
}

fn luminance(color: Color, linear: bool) -> f64 {
    let Color::Rgb(r, g, b) = color else {
        return 0.0;
    };
    let channel = |x: u8| {
        let s = f64::from(x) / 255.0;
        if !linear {
            s
        } else if s <= 0.04045 {
            s / 12.92
        } else {
            ((s + 0.055) / 1.055).powf(2.4)
        }
    };
    0.2126 * channel(r) + 0.7152 * channel(g) + 0.0722 * channel(b)
}

pub fn contrast_ratio(a: Color, b: Color) -> f64 {
    let a = luminance(a, true);
    let b = luminance(b, true);
    (a.max(b) + 0.05) / (a.min(b) + 0.05)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn built_in_themes_have_distinct_ids_and_readable_text() {
        assert_eq!(Theme::all().count(), TABLES.len());
        for theme in Theme::all() {
            assert!(!theme.display_name.trim().is_empty(), "{}", theme.name);
            assert!(std::ptr::eq(theme, Theme::by_id(&theme.name).unwrap()));
            for (fg, bg) in [("text-fg", "terminal-bg"), ("dialog-fg", "dialog-bg")] {
                let fg = Palette::color(theme, fg).unwrap();
                let bg = Palette::color(theme, bg).unwrap();
                assert!(contrast_ratio(fg, bg) >= 3.0, "{}", theme.name);
                assert_eq!(
                    luminance(bg, true) < luminance(fg, true),
                    theme.mode == Scheme::Dark,
                    "{}",
                    theme.name,
                );
            }
        }
    }

    #[test]
    fn preference_resolves_default_auto_unknown_and_explicit() {
        for (id, scheme, want) in [
            (None, Scheme::Dark, DEFAULT_ID),
            (Some(AUTO_ID), Scheme::Dark, "blockether-dark"),
            (Some("old"), Scheme::Light, DEFAULT_ID),
            (Some("vis-light"), Scheme::Dark, "vis-light"),
        ] {
            assert_eq!(Theme::resolve(id, scheme).name, want);
        }
    }
}
