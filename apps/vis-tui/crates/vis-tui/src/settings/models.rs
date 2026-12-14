//! A model priority value: a preset that Vis ranks, or an order that a person sets.

use serde::Deserialize;
use serde_json::{Value, json};
use std::{collections::BTreeMap, sync::LazyLock};

/// The preset table. The gateway and every client read the same file.
static TABLE: LazyLock<BTreeMap<String, Vec<Pick>>> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../../../../contract/engine/model-presets.json"
    ))
    .expect("contract/engine/model-presets.json holds the preset table")
});

#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum Preset {
    Quality,
    #[default]
    Balanced,
    Cost,
}

impl Preset {
    pub const ALL: [Self; 3] = [Self::Quality, Self::Balanced, Self::Cost];

    pub fn id(self) -> &'static str {
        match self {
            Self::Quality => "quality",
            Self::Balanced => "balanced",
            Self::Cost => "cost",
        }
    }

    fn from_id(id: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|preset| preset.id() == id)
    }

    pub fn label(self) -> &'static str {
        match self {
            Self::Quality => "Max quality",
            Self::Balanced => "Balanced",
            Self::Cost => "Cost effective",
        }
    }

    pub fn hint(self) -> &'static str {
        match self {
            Self::Quality => "Strongest models first",
            Self::Balanced => "Balance quality and cost",
            Self::Cost => "Lowest cost first",
        }
    }

    /// The models of this preset, best or cheapest first.
    pub fn picks(self) -> Vec<Pick> {
        TABLE.get(self.id()).cloned().unwrap_or_default()
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Mode {
    Recommended,
    Custom,
}

/// One chat model of one provider.
#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub struct Pick {
    pub provider: String,
    pub model: String,
}

impl Pick {
    pub fn name(&self) -> String {
        format!("{}/{}", self.provider, self.model)
    }

    fn value(&self) -> Value {
        json!({"provider":self.provider,"model":self.model})
    }
}

/// The value of a models row.
#[derive(Clone, Debug, PartialEq)]
pub struct Priority {
    pub mode: Mode,
    pub preset: Preset,
    /// `None` follows the preset. An empty list is an order that names no model.
    pub custom: Option<Vec<Pick>>,
}

impl Default for Priority {
    fn default() -> Self {
        Self {
            mode: Mode::Recommended,
            preset: Preset::Balanced,
            custom: None,
        }
    }
}

impl Priority {
    /// Read a value that the gateway validated against the wire contract.
    pub fn read(value: &Value) -> Self {
        Self {
            mode: match value["mode"].as_str() {
                Some("custom") => Mode::Custom,
                _ => Mode::Recommended,
            },
            preset: Preset::from_id(value["preset"].as_str().unwrap_or_default())
                .unwrap_or_default(),
            custom: value["custom"].as_array().map(|rows| {
                rows.iter()
                    .filter_map(|row| {
                        Some(Pick {
                            provider: row["provider"].as_str().filter(|s| !s.is_empty())?.into(),
                            model: row["model"].as_str().filter(|s| !s.is_empty())?.into(),
                        })
                    })
                    .collect()
            }),
        }
    }

    pub fn value(&self) -> Value {
        json!({
            "mode":match self.mode { Mode::Recommended => "recommended", Mode::Custom => "custom" },
            "preset":self.preset.id(),
            "custom":self.custom.as_ref().map(|rows| rows.iter().map(Pick::value).collect::<Vec<_>>()),
        })
    }

    /// The order that Vis tries: the custom list, or the models of the preset.
    pub fn order(&self) -> Vec<Pick> {
        self.custom.clone().unwrap_or_else(|| self.preset.picks())
    }

    /// The custom order, seeded from the preset the first time it opens.
    pub fn seeded(&self) -> Vec<Pick> {
        self.order()
    }

    /// The one line that the settings list shows for this row.
    pub fn summary(&self) -> String {
        match self.mode {
            Mode::Recommended => format!("{} preset", self.preset.label()),
            Mode::Custom => names(&self.order()),
        }
    }
}

fn names(rows: &[Pick]) -> String {
    if rows.is_empty() {
        return "No models".into();
    }
    let shown: Vec<String> = rows.iter().take(3).map(Pick::name).collect();
    if rows.len() > 3 {
        format!("{}, … +{}", shown.join(", "), rows.len() - 3)
    } else {
        shown.join(", ")
    }
}

/// Where the editor is. The mode step shows the presets, then the custom order.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Step {
    Mode,
    Order,
    Entry(usize),
    Add,
}

/// The order that a person sets. The mode is custom after this edit.
pub enum Edit {
    MoveUp(usize),
    MoveDown(usize),
    Remove(usize),
    Add(Pick),
}

/// Apply one change to the custom order. `None` when the change is not possible.
pub fn edit(priority: &Priority, edit: Edit) -> Option<Priority> {
    let mut rows = priority.seeded();
    match edit {
        Edit::MoveUp(index) if index > 0 && index < rows.len() => {
            rows.swap(index, index - 1);
        }
        Edit::MoveDown(index) if index + 1 < rows.len() => rows.swap(index, index + 1),
        Edit::Remove(index) if index < rows.len() => {
            rows.remove(index);
        }
        Edit::Add(pick) => {
            if rows.contains(&pick) {
                return None;
            }
            rows.push(pick);
        }
        _ => return None,
    }
    Some(Priority {
        mode: Mode::Custom,
        preset: priority.preset,
        custom: Some(rows),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture() -> Value {
        serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/setting-models.json"
        ))
        .unwrap()
    }

    fn pick(provider: &str, model: &str) -> Pick {
        Pick {
            provider: provider.into(),
            model: model.into(),
        }
    }

    #[test]
    fn the_fixture_value_reads_and_writes_the_same_wire_shape() {
        for key in ["row", "write", "clear_write"] {
            let value = &fixture()[key]["value"];
            assert_eq!(&Priority::read(value).value(), value, "{key}");
        }
        assert_eq!(
            Priority::read(&fixture()["row"]["value"]).custom,
            Some(vec![
                pick("anthropic", "claude-sonnet-4-5"),
                pick("openai", "gpt-5")
            ])
        );
    }

    #[test]
    fn every_preset_lists_models_in_its_own_order() {
        for preset in Preset::ALL {
            let rows = preset.picks();
            assert!(!rows.is_empty(), "{}", preset.id());
            assert!(
                rows.iter()
                    .all(|row| !row.model.is_empty() && !row.provider.is_empty())
            );
        }
        assert_ne!(Preset::Quality.picks(), Preset::Cost.picks());
    }

    #[test]
    fn a_custom_order_moves_removes_and_adds_without_duplicates() {
        let value = Priority::read(&fixture()["row"]["value"]);
        let first = value.seeded();
        let moved = edit(&value, Edit::MoveUp(1)).unwrap();
        assert_eq!(moved.custom, Some(vec![first[1].clone(), first[0].clone()]));
        let removed = edit(&value, Edit::Remove(0)).unwrap();
        assert_eq!(removed.custom, Some(vec![first[1].clone()]));
        let added = edit(&value, Edit::Add(pick("anthropic", "claude-opus-4-1"))).unwrap();
        assert_eq!(&added.value(), &fixture()["write"]["value"]);
        assert!(edit(&added, Edit::Add(pick("openai", "gpt-5"))).is_none());
        assert!(edit(&value, Edit::MoveUp(0)).is_none());
    }

    #[test]
    fn a_recommended_row_follows_the_preset_until_the_order_changes() {
        let mut value = Priority::read(&fixture()["row"]["inherited_value"]);
        assert_eq!(value.mode, Mode::Recommended);
        assert_eq!(value.summary(), "Balanced preset");
        assert_eq!(value.order(), Preset::Balanced.picks());
        value.mode = Mode::Custom;
        value.custom = Some(Vec::new());
        assert_eq!(value.summary(), "No models");
    }
}
