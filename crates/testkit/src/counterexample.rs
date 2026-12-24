//! Offline regression cases. Generators shrink before export. Replay needs only
//! the ordered steps, not the generator, its PRNG or its shrink strategy.
//! The schedule models for the future federation use it.
use serde_json::{Value, json};

/// Use reviewed constants and symbolic test operations, never captured requests.
/// The seed is public generator input, not a credential or a key seed.
#[derive(Debug)]
pub struct Vocabulary<A: 'static, D: 'static> {
    pub invariant: &'static str,
    pub tool: &'static str,
    pub version: &'static str,
    pub actions: &'static [(&'static str, A)],
    pub decisions: &'static [(&'static str, D)],
}

#[derive(Debug, PartialEq, Eq)]
pub struct Case<A, D> {
    pub seed: u64,
    pub trace: Vec<(A, D)>,
}

impl<A: Copy, D: Eq> Case<A, D> {
    /// Return zero for an empty case or the first failing step, counting from one.
    pub fn check(&self, mut execute: impl FnMut(A) -> D) -> Result<(), usize> {
        if self.trace.is_empty() {
            return Err(0);
        }
        for (index, (action, expected)) in self.trace.iter().enumerate() {
            if execute(*action) != *expected {
                return Err(index.saturating_add(1));
            }
        }
        Ok(())
    }
}

fn unique<T: Eq>(table: &[(&str, T)]) -> bool {
    table.iter().enumerate().all(|(i, (name, value))| {
        !name.trim().is_empty()
            && !table
                .iter()
                .take(i)
                .any(|(other, item)| name == other || value == item)
    })
}

fn symbol<T: Eq>(table: &[(&'static str, T)], value: &T) -> Result<&'static str, &'static str> {
    table
        .iter()
        .find(|(_, item)| item == value)
        .map(|(name, _)| *name)
        .ok_or("unknown symbol")
}

fn lookup<T: Copy>(table: &[(&str, T)], value: &Value) -> Result<T, &'static str> {
    table
        .iter()
        .find(|(name, _)| Some(*name) == value.as_str())
        .map(|(_, item)| *item)
        .ok_or("unknown symbol")
}

impl<A: Copy + Eq, D: Copy + Eq> Vocabulary<A, D> {
    /// Serialize only names from the domain vocabulary. Keep object keys sorted
    /// across builds with different serde_json map features.
    pub fn encode(&self, case: &Case<A, D>) -> Result<String, &'static str> {
        if [self.invariant, self.tool, self.version]
            .iter()
            .any(|s| s.trim().is_empty())
            || !unique(self.actions)
            || !unique(self.decisions)
        {
            return Err("incomplete or ambiguous vocabulary");
        }
        if case.trace.is_empty() {
            return Err("empty trace");
        }
        let mut trace = Vec::new();
        for (action, decision) in &case.trace {
            trace.push(json!({
                "action": symbol(self.actions, action)?,
                "expected": symbol(self.decisions, decision)?,
            }));
        }
        let mut data = json!({
            "invariant":self.invariant,
            "generator":{"tool":self.tool,"version":self.version,"seed":case.seed},
            "trace":trace
        });
        data.sort_all_objects();
        Ok(data.to_string())
    }

    /// Require canonical JSON apart from indentation. Re-encoding rejects extra
    /// or duplicate fields, mismatched provenance and unreviewed trace data.
    /// Never echo rejected input into test logs.
    pub fn decode(&self, input: &str) -> Result<Case<A, D>, &'static str> {
        let data: Value = serde_json::from_str(input).map_err(|_| "invalid JSON")?;
        let generator = data.get("generator").ok_or("unexpected case provenance")?;
        if data.get("invariant").and_then(Value::as_str) != Some(self.invariant)
            || generator.get("tool").and_then(Value::as_str) != Some(self.tool)
            || generator.get("version").and_then(Value::as_str) != Some(self.version)
        {
            return Err("unexpected case provenance");
        }
        let seed = generator
            .get("seed")
            .and_then(Value::as_u64)
            .ok_or("missing or invalid seed")?;
        let mut trace = Vec::new();
        for step in data
            .get("trace")
            .and_then(Value::as_array)
            .ok_or("missing trace")?
        {
            trace.push((
                lookup(self.actions, step.get("action").ok_or("unknown symbol")?)?,
                lookup(
                    self.decisions,
                    step.get("expected").ok_or("unknown symbol")?,
                )?,
            ));
        }
        let case = Case { seed, trace };
        let compact = |s: &str| {
            s.bytes()
                .filter(|b| !b.is_ascii_whitespace())
                .collect::<Vec<_>>()
        };
        if compact(input) != compact(&self.encode(&case)?) {
            return Err("unexpected case format or provenance");
        }
        Ok(case)
    }
}
