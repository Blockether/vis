//! The local models that make small decisions. `vis-gen` writes the types from
//! `contract/schema/gateway.json`.

include!("decisions_gen.rs");

/// A model is not in memory until something loads it.
impl Default for DecisionModelResidency {
    fn default() -> Self {
        Self::Cold
    }
}
