//! Semantic fold selections. These change model replay, not saved transcript rows.

use crate::{queue::blank, transcript::trim_nonblank};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
    sync::Arc,
};
use vis_codec::lock::Lock;
use vis_contract::foreign::{given, view};

#[derive(Debug, Default)]
struct Snapshot {
    head: Option<(u64, u64)>,
    intents: Vec<Intent>,
    index: Arc<Index>,
}

/// A revision and its owners stay together even after the next checkpoint.
#[derive(Clone, Debug, Default)]
pub struct FoldSnapshot(Arc<Snapshot>, u64);

impl FoldSnapshot {
    pub fn new(revision: u64, intents: Vec<Intent>) -> Self {
        Self::build(revision, None, intents)
    }

    pub fn committed(head: (u64, u64), intents: Vec<Intent>) -> Self {
        Self::build(head.0, Some(head), intents)
    }

    fn build(revision: u64, head: Option<(u64, u64)>, intents: Vec<Intent>) -> Self {
        let index = Arc::new(Index::new(&intents));
        Self(
            Arc::new(Snapshot {
                head,
                intents,
                index,
            }),
            revision,
        )
    }

    /// Stored (revision, event ID), independent of the local ledger revision.
    pub fn committed_head(&self) -> Option<(u64, u64)> {
        self.0.head
    }

    pub fn event_id(&self) -> Option<u64> {
        self.0.head.map(|(_, id)| id)
    }

    pub fn revision(&self) -> u64 {
        self.1
    }

    pub fn intents(&self) -> &[Intent] {
        &self.0.intents
    }

    /// Cache budget including spare string capacity and both ownership maps.
    pub fn encoded_len(&self) -> usize {
        // Allow a sparse B-tree node for each set or map entry.
        const NODE: usize = 512;
        let index = &self.0.index;
        let mut bytes = size_of::<Snapshot>()
            .saturating_add(size_of::<Index>())
            .saturating_add(64)
            .saturating_add(
                self.0
                    .intents
                    .capacity()
                    .saturating_mul(size_of::<Intent>()),
            )
            .saturating_add(NODE.saturating_mul(index.turns.len()))
            .saturating_add(NODE.saturating_mul(index.steps.len()))
            .saturating_add(NODE.saturating_mul(index.receipts.len()));
        for intent in self.intents() {
            // An emptied set can retain its root node.
            bytes = bytes
                .saturating_add(intent.gist.as_ref().map_or(0, String::capacity))
                .saturating_add(NODE.saturating_mul(intent.turns.len().max(1)))
                .saturating_add(NODE.saturating_mul(intent.scopes.len().max(1)));
            for scope in &intent.scopes {
                bytes = bytes.saturating_add(scope.capacity());
            }
        }
        bytes
    }

    pub fn is_empty(&self) -> bool {
        self.0.intents.is_empty()
    }

    pub fn visibility(&self) -> Visibility<'_> {
        Visibility {
            ledger: &self.0.intents,
            index: Arc::clone(&self.0.index),
        }
    }
}

/// Replacing even a same-length selection may change which steps survive.
#[derive(Debug, Default)]
pub struct Ledger(Lock<FoldSnapshot>);

impl Ledger {
    pub fn replace(&self, intents: Vec<Intent>) {
        self.install(FoldSnapshot::new(0, intents));
    }

    pub fn install(&self, snapshot: FoldSnapshot) {
        let mut held = self.0.lock();
        // Different branches can have the same stored revision.
        let revision = held.revision().wrapping_add(1);
        let old = std::mem::replace(&mut *held, FoldSnapshot(snapshot.0, revision));
        drop(held);
        drop(old);
    }

    pub fn snapshot(&self) -> FoldSnapshot {
        self.0.lock().clone()
    }

    pub fn revision(&self) -> u64 {
        self.0.lock().revision()
    }
}

pub const REBASE_TOKENS: u64 = 200_000;
const GRAMMAR: &str = r#"the key is a string — "t2/i5" one step · "t2" a whole turn · "t2-t5" whole turns · "t2/i1-i56" a range · "-t2/i56" everything through it · "t2/i5-" everything since it · ".." works like "-" · comma-separate several"#;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
pub struct Scope {
    pub turn: u64,
    pub iteration: u64,
}

impl Scope {
    pub fn parse(raw: &str) -> Option<Self> {
        let Endpoint { turn, iteration } = Endpoint::parse(raw, None)?;
        Some(Self {
            turn,
            iteration: iteration?,
        })
    }
}

impl fmt::Display for Scope {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "t{}/i{}", self.turn, self.iteration)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Endpoint {
    turn: u64,
    iteration: Option<u64>,
}

impl Endpoint {
    fn parse(raw: &str, inherits: Option<u64>) -> Option<Self> {
        let s = raw.trim_matches(|c| c <= ' ');
        if let Some(turn) = s.strip_prefix('t') {
            if let Some((turn, rest)) = turn.split_once("/i") {
                let iter = if let Some((iter, form)) = rest.split_once("/f") {
                    number(form)?;
                    iter
                } else {
                    rest
                };
                return Some(Self {
                    turn: number(turn)?,
                    iteration: Some(number(iter)?),
                });
            }
            return Some(Self {
                turn: number(turn.strip_suffix("/*").unwrap_or(turn))?,
                iteration: None,
            });
        }
        Some(Self {
            turn: inherits?,
            iteration: Some(number(s.strip_prefix('i').unwrap_or(s))?),
        })
    }

    fn lower(self) -> (u64, u64) {
        (self.turn, self.iteration.unwrap_or(0))
    }
    fn upper(self) -> (u64, u64) {
        (self.turn, self.iteration.unwrap_or(u64::MAX))
    }
}

impl fmt::Display for Endpoint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "t{}", self.turn)?;
        if let Some(i) = self.iteration {
            write!(f, "/i{i}")?;
        }
        Ok(())
    }
}

fn number(s: &str) -> Option<u64> {
    (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()))
        .then(|| s.parse::<i64>().ok())
        .flatten()
        .map(|n| n as u64)
}

#[derive(Clone, Copy, Debug)]
struct Range {
    from: Option<Endpoint>,
    to: Option<Endpoint>,
}
impl Range {
    fn includes(&self, k: (u64, u64)) -> bool {
        self.from.is_none_or(|a| a.lower() <= k) && self.to.is_none_or(|b| b.upper() >= k)
    }
    fn label(&self) -> String {
        match (self.from, self.to) {
            (Some(a), Some(b)) => format!("{a}-{b}"),
            (Some(a), None) => format!("since {a}"),
            (None, Some(b)) => format!("through {b}"),
            (None, None) => String::new(),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Intent {
    /// Manual folds and older records carry no compaction reason.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub compaction: Option<TransportReason>,
    pub issued_turn: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub issued_iteration: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub gist: Option<String>,
    pub scopes: BTreeSet<String>,
    #[serde(default, skip_serializing_if = "BTreeSet::is_empty")]
    pub turns: BTreeSet<u64>,
}

/// Name each run of numbers once: `t1-t4`.
fn runs(numbers: impl Iterator<Item = u64>, mark: &str) -> Vec<String> {
    let mut runs: Vec<(u64, u64)> = Vec::new();
    for n in numbers {
        match runs.last_mut() {
            Some((_, last)) if last.checked_add(1) == Some(n) => *last = n,
            _ => runs.push((n, n)),
        }
    }
    runs.into_iter()
        .map(|(first, last)| {
            if first == last {
                format!("{mark}{first}")
            } else {
                format!("{mark}{first}-{mark}{last}")
            }
        })
        .collect()
}

impl Intent {
    /// The keys that a summary names. Automatic compaction covers whole ranges, so it names
    /// them: a long session would need hundreds of single keys.
    pub(crate) fn keys(&self) -> String {
        let steps = self
            .scopes
            .iter()
            .filter(|key| Scope::parse(key).is_none_or(|s| !self.turns.contains(&s.turn)));
        if self.compaction.is_none() {
            let turns = self.turns.iter().map(|turn| format!("t{turn}/*"));
            return turns.chain(steps.cloned()).collect::<Vec<_>>().join(",");
        }
        let mut keys = runs(self.turns.iter().copied(), "t");
        let mut by_turn = BTreeMap::<u64, BTreeSet<u64>>::new();
        for scope in steps.filter_map(|key| Scope::parse(key)) {
            by_turn
                .entry(scope.turn)
                .or_default()
                .insert(scope.iteration);
        }
        for (turn, steps) in by_turn {
            let steps = runs(steps.into_iter(), "i");
            keys.extend(steps.into_iter().map(|run| format!("t{turn}/{run}")));
        }
        keys.join(",")
    }

    /// Automatic compaction happens before a send and issues no tool receipt.
    pub fn receipt_scope(&self) -> Option<Scope> {
        if self.compaction.is_some() {
            return None;
        }
        Some(Scope {
            turn: self.issued_turn,
            iteration: self.issued_iteration?,
        })
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Fold {
    pub intent: Intent,
    pub label: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FoldError {
    pub code: &'static str,
    pub message: String,
    pub suggested_key: Option<String>,
}

#[derive(Clone, Debug, Default)]
pub struct Universe {
    pub current_turn: Option<u64>,
    pub steps: BTreeSet<Scope>,
    pub prior_turns: BTreeSet<u64>,
}

/// Old requests showed this in place of a gist, so a model can still copy it.
const OMITTED_GIST: &str = "[gist omitted]";

/// Resolve against a snapshot. Commit the intent under the active run before replying.
/// Every selector is frozen here so work that settles later cannot disappear.
pub fn select(
    universe: &Universe,
    key: &Value,
    gist: Option<&Value>,
) -> Result<Option<Fold>, FoldError> {
    let (keys, gist) = arguments(key, gist);
    let (points, ranges, label) = parse(&keys)?;
    if points.is_empty() && ranges.is_empty() {
        return Ok(None);
    }
    let turn = universe.current_turn.ok_or_else(|| {
        error(
            "vis/fold-session-turn-unknown",
            "fold_session cannot prove the current turn; folding is blocked.".into(),
        )
    })?;
    validate(universe, turn, &points, &ranges)?;
    let mut scopes = BTreeSet::new();
    let mut turns = BTreeSet::new();
    let mut observed = BTreeMap::<u64, (usize, usize)>::new();
    for scope in &universe.steps {
        let Scope { turn, iteration } = *scope;
        let ranged = ranges.iter().any(|r| r.includes((turn, iteration)));
        let counts = observed.entry(turn).or_default();
        counts.0 += 1;
        counts.1 += usize::from(ranged);
        if ranged
            || points.contains(&Endpoint {
                turn,
                iteration: None,
            })
            || points.contains(&Endpoint {
                turn,
                iteration: Some(iteration),
            })
        {
            scopes.insert(scope.to_string());
        }
    }
    for prior in universe
        .prior_turns
        .iter()
        .copied()
        .chain(observed.keys().copied())
        .filter(|t| *t < turn)
    {
        let entire = if let Some((all, covered)) = observed.get(&prior) {
            all == covered
        } else {
            ranges
                .iter()
                .any(|r| r.includes((prior, 0)) && r.includes((prior, u64::MAX)))
        };
        if entire
            || points.contains(&Endpoint {
                turn: prior,
                iteration: None,
            })
        {
            turns.insert(prior);
        }
    }
    if scopes.is_empty() && turns.is_empty() {
        let window = universe
            .steps
            .first()
            .zip(universe.steps.last())
            .map_or_else(|| "no completed step".into(), |(a, b)| format!("{a} … {b}"));
        return Err(error(
            "vis/fold-session-unknown-key",
            format!(
                "fold_session: {label} matches no settled step — this session's wire holds {window}. {GRAMMAR}"
            ),
        ));
    }
    let gist = gist
        .as_ref()
        .and_then(|v| match v {
            Value::Null => None,
            Value::String(s) => Some(s.clone()),
            other => Some(other.to_string()),
        })
        .and_then(|s| trim_nonblank(&s).map(str::to_owned));
    if gist.as_deref() == Some(OMITTED_GIST) {
        return Err(error(
            "vis/fold-session-gist",
            "Write the summary itself, or omit the gist to drop these steps without one.".into(),
        ));
    }
    Ok(Some(Fold {
        intent: Intent {
            compaction: None,
            issued_turn: turn,
            issued_iteration: None,
            gist,
            scopes,
            turns,
        },
        label,
    }))
}

/// Both arguments of `fold_session` in one object. A null counts as given.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Named {
    #[serde(deserialize_with = "given")]
    key: Option<Value>,
    #[serde(deserialize_with = "given")]
    gist: Option<Value>,
}

impl Named {
    fn read(value: &Value) -> Option<Self> {
        let named: Self = view(value);
        (named.key.is_some() || named.gist.is_some()).then_some(named)
    }
}

fn arguments(key: &Value, gist: Option<&Value>) -> (Value, Option<Value>) {
    let (mut key, gist) = if let Some(named) = gist.and_then(Named::read) {
        (named.key.unwrap_or_else(|| key.clone()), named.gist)
    } else if gist.is_none_or(Value::is_null)
        && let Some(named) = Named::read(key)
    {
        (named.key.unwrap_or_default(), named.gist)
    } else {
        (key.clone(), gist.cloned())
    };
    if let Some(legacy) = key
        .as_str()
        .filter(|s| s.trim_start().starts_with('['))
        .and_then(|s| serde_json::from_str::<Value>(s).ok())
        .filter(Value::is_array)
    {
        key = legacy;
    }
    (key, gist)
}

type Selection = (BTreeSet<Endpoint>, Vec<Range>, String);
fn parse(key: &Value) -> Result<Selection, FoldError> {
    let mut points = BTreeSet::new();
    let mut ranges = Vec::new();
    if key.is_object() {
        return Err(error(
            "vis/fold-session-key",
            format!("fold_session takes a key and a gist: {GRAMMAR}"),
        ));
    }
    let values = key
        .as_array()
        .map(Vec::as_slice)
        .unwrap_or_else(|| std::slice::from_ref(key));
    let mut bad = Vec::new();
    for value in values.iter().filter(|v| !v.is_null()) {
        let text = value
            .as_str()
            .map(str::to_owned)
            .unwrap_or_else(|| value.to_string());
        for token in text
            .split(|c: char| c == ',' || c.is_ascii_whitespace())
            .filter(|s| !blank(s))
        {
            let canonical = token.replace("..", "-");
            if let Some((a, b)) = canonical.split_once('-') {
                let from = Endpoint::parse(a, None);
                let to = Endpoint::parse(b, from.map(|p| p.turn));
                if (from.is_none() && !a.is_empty())
                    || (to.is_none() && !b.is_empty())
                    || (from.is_none() && to.is_none())
                {
                    let mut message = Value::String(token.into()).to_string();
                    if let Some((a, b)) =
                        canonical.strip_prefix('-').and_then(|s| s.split_once('-'))
                        && let Some(a) = Endpoint::parse(a, None)
                        && let Some(b) = Endpoint::parse(b, Some(a.turn))
                    {
                        message.push_str(&format!(" (one separator per key: \"{a}-{b}\" one window, \"-{b}\" everything through it)"));
                    }
                    bad.push(message);
                } else {
                    ranges.push(Range { from, to });
                }
            } else if let Some(point) = Endpoint::parse(token, None) {
                points.insert(point);
            } else {
                bad.push(Value::String(token.into()).to_string());
            }
        }
    }
    if !bad.is_empty() {
        return Err(error(
            "vis/fold-session-key",
            format!(
                "fold_session: not a step key: {} — {GRAMMAR}",
                bad.join(", ")
            ),
        ));
    }
    let mut labels: Vec<_> = points.iter().map(ToString::to_string).collect();
    labels.sort();
    labels.extend(ranges.iter().map(Range::label));
    Ok((points, ranges, labels.join(", ")))
}

fn validate(
    universe: &Universe,
    current: u64,
    points: &BTreeSet<Endpoint>,
    ranges: &[Range],
) -> Result<(), FoldError> {
    let endpoints = points.iter().copied().chain(
        ranges
            .iter()
            .flat_map(|r| [r.from, r.to].into_iter().flatten()),
    );
    let mut live = BTreeSet::new();
    let mut unknown = BTreeSet::new();
    for end in endpoints {
        if let Some(iteration) = end.iteration {
            let scope = Scope {
                turn: end.turn,
                iteration,
            };
            if !universe.steps.contains(&scope) {
                if end.turn >= current {
                    live.insert(scope.to_string());
                } else {
                    unknown.insert(scope.to_string());
                }
            }
        } else if end.turn > current
            || (end.turn < current
                && !universe.prior_turns.contains(&end.turn)
                && !universe.steps.iter().any(|s| s.turn == end.turn))
        {
            unknown.insert(end.to_string());
        }
    }
    if !live.is_empty() {
        let last = universe
            .steps
            .iter()
            .rev()
            .find(|s| s.turn == current)
            .map(|s| format!("-{s}"))
            .or_else(|| (current > 1).then(|| format!("-t{}", current - 1)));
        let suggested = last.as_ref().map_or_else(
            || "No step of this turn is complete yet. ".into(),
            |s| format!("The last completed step is \"{s}\". "),
        );
        return Err(FoldError {
            code: "vis/fold-session-active-turn",
            message: format!(
                "fold_session blocked: {} is not a completed step. {suggested}Fold only completed steps: every prior turn and the finished steps of the current turn. Do not retry these scopes this turn.",
                live.into_iter().collect::<Vec<_>>().join(", ")
            ),
            suggested_key: last,
        });
    }
    if !unknown.is_empty() {
        return Err(error(
            "vis/fold-session-unknown-key",
            format!(
                "fold_session: {} matches no settled step. {GRAMMAR}",
                unknown.into_iter().collect::<Vec<_>>().join(", ")
            ),
        ));
    }
    Ok(())
}

fn error(code: &'static str, message: String) -> FoldError {
    FoldError {
        code,
        message,
        suggested_key: None,
    }
}

/// Newer summaries own their covered scopes. This also anchors a gist once.
pub fn fold_owner(ledger: &[Intent], turn: u64, scope: Option<Scope>) -> Option<&Intent> {
    ledger.iter().rev().find(|fold| {
        (turn != fold.issued_turn && fold.turns.contains(&turn))
            || scope.is_some_and(|s| fold.scopes.contains(&s.to_string()))
    })
}

#[derive(Debug, Default)]
struct Index {
    turns: BTreeMap<u64, usize>,
    steps: BTreeMap<Scope, usize>,
    receipts: BTreeMap<Scope, Option<usize>>,
}

impl Index {
    fn new(ledger: &[Intent]) -> Self {
        let mut visible = Self::default();
        for (index, intent) in ledger.iter().enumerate() {
            if let Some(scope) = intent.receipt_scope() {
                visible
                    .receipts
                    .entry(scope)
                    .and_modify(|one| *one = None)
                    .or_insert(Some(index));
            }
            for turn in intent.turns.iter().filter(|t| **t != intent.issued_turn) {
                visible.turns.insert(*turn, index);
            }
            for scope in intent
                .scopes
                .iter()
                .filter_map(|raw| Scope::parse(raw).filter(|scope| scope.to_string() == *raw))
            {
                visible.steps.insert(scope, index);
            }
        }
        visible
    }
}

/// The same answers as `fold_owner`, read from one pass over the ledger.
#[derive(Debug, Default)]
pub struct Visibility<'a> {
    ledger: &'a [Intent],
    index: Arc<Index>,
}

impl<'a> Visibility<'a> {
    pub fn new(ledger: &'a [Intent]) -> Self {
        Self {
            ledger,
            index: Arc::new(Index::new(ledger)),
        }
    }

    pub fn intents(&self) -> &'a [Intent] {
        self.ledger
    }

    /// The newest intent that hides the turn, or this step of it.
    pub fn owner(&self, turn: u64, scope: Option<Scope>) -> Option<&'a Intent> {
        self.ledger.get(self.owner_index(turn, scope)?)
    }

    pub fn owner_index(&self, turn: u64, scope: Option<Scope>) -> Option<usize> {
        let whole = self.index.turns.get(&turn).copied();
        let step = scope.and_then(|scope| self.index.steps.get(&scope).copied());
        match (whole, step) {
            (Some(a), Some(b)) => Some(a.max(b)),
            (whole, step) => whole.or(step),
        }
    }

    pub(crate) fn is_receipt(&self, scope: Scope) -> bool {
        self.index.receipts.contains_key(&scope)
    }

    /// The fold that this step issued, while its gist is in the request.
    pub(crate) fn shown_fold(&self, scope: Scope, shown: &[bool]) -> Option<&'a Intent> {
        let index = (*self.index.receipts.get(&scope)?)?;
        if !shown.get(index).copied()? {
            return None;
        }
        self.ledger.get(index).filter(|owner| owner.gist.is_some())
    }

    pub fn hidden(&self, turn: u64, scope: Option<Scope>) -> bool {
        self.owner_index(turn, scope).is_some()
    }

    /// The folded steps of one turn, in order.
    pub fn steps(&self, turn: u64) -> impl Iterator<Item = Scope> + '_ {
        self.index
            .steps
            .range(
                Scope { turn, iteration: 0 }..=Scope {
                    turn,
                    iteration: u64::MAX,
                },
            )
            .map(|(scope, _)| *scope)
    }

    /// Position of an intent in the ledger, for callers that edit their copy.
    pub fn index(&self, intent: &Intent) -> Option<usize> {
        // Slice elements are ordered by address, even for equal intents.
        self.ledger
            .binary_search_by_key(&std::ptr::from_ref(intent), std::ptr::from_ref)
            .ok()
    }
}

pub fn folded_turn_prefix(ledger: &[Intent]) -> u64 {
    let turns: BTreeSet<_> = ledger
        .iter()
        .flat_map(|f| f.turns.iter())
        .copied()
        .collect();
    (1..)
        .zip(turns)
        .take_while(|(a, b)| a == b)
        .last()
        .map_or(0, |(n, _)| n)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TransportReason {
    /// The input reached the compaction threshold.
    OperatingBudget,
    /// The provider refused the input as too long.
    Overflow,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_compaction_names_ranges_and_a_manual_fold_names_each_key() {
        let mut intent = Intent {
            compaction: Some(TransportReason::Overflow),
            issued_turn: 9,
            issued_iteration: Some(1),
            gist: None,
            scopes: ["t1/i1", "t7/i1", "t7/i2", "t7/i10", "t8/i3"]
                .map(String::from)
                .into(),
            turns: [1, 2, 3, 5].into(),
        };
        assert_eq!(intent.keys(), "t1-t3,t5,t7/i1-i2,t7/i10,t8/i3");
        intent.compaction = None;
        assert_eq!(
            intent.keys(),
            "t1/*,t2/*,t3/*,t5/*,t7/i1,t7/i10,t7/i2,t8/i3"
        );
    }

    fn ledger(seed: u64) -> Vec<Intent> {
        let mut rnd = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        let mut next = move || {
            rnd = rnd.wrapping_mul(6364136223846793005).wrapping_add(1);
            rnd >> 33
        };
        let mut intents = Vec::new();
        for _ in 0..=(next() % 6) {
            let mut scopes = BTreeSet::new();
            for turn in 1..=6 {
                for iteration in 1..=4 {
                    if next() % 5 == 0 {
                        scopes.insert(format!("t{turn}/i{iteration}"));
                    }
                }
            }
            intents.push(Intent {
                compaction: None,
                issued_turn: 1 + next() % 6,
                issued_iteration: None,
                gist: Some("summary".into()),
                turns: (1..=6).filter(|_| next() % 3 == 0).collect(),
                scopes,
            });
        }
        intents
    }

    #[test]
    fn installing_same_revision_invalidates_local_readers_and_shares_index() {
        let folds = Ledger::default();
        assert_eq!(folds.snapshot().committed_head(), None);
        let first = FoldSnapshot::committed((7, 41), ledger(1));
        let next = FoldSnapshot::committed((7, 52), ledger(2));
        folds.install(first);
        let before = folds.snapshot();
        folds.install(next.clone());
        let after = folds.snapshot();
        assert_ne!(before.revision(), folds.revision());
        assert_eq!(after.revision(), folds.revision());
        assert_eq!(next.revision(), 7);
        assert_eq!(before.committed_head(), Some((7, 41)));
        assert_eq!(after.committed_head(), Some((7, 52)));
        assert_eq!(after.event_id(), Some(52));
        assert_eq!(after.intents(), next.intents());
        assert!(Arc::ptr_eq(
            &after.visibility().index,
            &next.visibility().index
        ));
    }

    #[test]
    fn snapshot_size_counts_spare_capacity_in_nested_values() {
        let mut intents = Vec::with_capacity(128);
        let mut scope = String::with_capacity(8192);
        scope.push_str("t1/i1");
        intents.push(Intent {
            compaction: None,
            issued_turn: 2,
            issued_iteration: None,
            gist: Some(String::with_capacity(8192)),
            scopes: BTreeSet::from([scope]),
            turns: BTreeSet::new(),
        });
        let minimum = intents
            .capacity()
            .saturating_mul(size_of::<Intent>())
            .saturating_add(16384);
        assert!(FoldSnapshot::new(0, intents).encoded_len() >= minimum);
    }

    #[test]
    fn snapshot_size_counts_strings_and_index_entries() {
        let mut intents = ledger(1);
        let base = FoldSnapshot::new(0, intents.clone()).encoded_len();
        intents[0].gist = Some("x".repeat(8192));
        let larger = FoldSnapshot::new(0, intents.clone()).encoded_len();
        assert!(larger >= base.saturating_add(8000));
        intents[0].turns.extend(10..110);
        let growth = 100usize.saturating_mul(size_of::<(u64, usize)>());
        assert!(FoldSnapshot::new(0, intents).encoded_len() >= larger.saturating_add(growth));
    }

    #[test]
    fn snapshots_share_one_index_until_same_length_replacement() {
        for count in [1, 1000] {
            let folds = Ledger::default();
            let intents: Vec<_> = (1..=count)
                .map(|turn| Intent {
                    compaction: None,
                    issued_turn: count + 1,
                    issued_iteration: None,
                    gist: Some(format!("summary {turn}")),
                    turns: BTreeSet::from([turn]),
                    scopes: BTreeSet::new(),
                })
                .collect();
            folds.replace(intents);
            let first = folds.snapshot();
            let warm = folds.snapshot();
            assert!(Arc::ptr_eq(&first.0, &warm.0));
            let visible = warm.visibility();
            assert!(Arc::ptr_eq(&first.visibility().index, &visible.index));
            let last = visible.owner(count, None).unwrap();
            assert_eq!(visible.index(last), Some(visible.intents().len() - 1));
            let mut next = folds.snapshot().intents().to_vec();
            next[0].turns.clear();
            folds.replace(next);
            let latest = folds.snapshot();
            assert_ne!(first.revision(), latest.revision());
            assert!(first.visibility().hidden(1, None));
            assert!(!latest.visibility().hidden(1, None));
        }
    }

    /// The index must answer exactly what the reference scan answers.
    #[test]
    fn visibility_agrees_with_the_reference_scan() {
        for seed in 0..200 {
            let ledger = ledger(seed);
            let visible = Visibility::new(&ledger);
            for turn in 1..=8 {
                let reference = fold_owner(&ledger, turn, None).map(std::ptr::from_ref);
                let indexed = visible.owner(turn, None).map(std::ptr::from_ref);
                assert_eq!(indexed, reference, "seed {seed}, turn {turn}");
                for iteration in 1..=5 {
                    let scope = Scope { turn, iteration };
                    assert_eq!(
                        visible.owner(turn, Some(scope)).map(std::ptr::from_ref),
                        fold_owner(&ledger, turn, Some(scope)).map(std::ptr::from_ref),
                        "seed {seed}, {scope}"
                    );
                }
            }
        }
    }

    #[test]
    fn a_turn_issued_its_own_fold_keeps_its_steps_visible() {
        let ledger = [Intent {
            compaction: None,
            issued_turn: 2,
            issued_iteration: Some(1),
            gist: Some("summary".into()),
            turns: BTreeSet::from([2, 3]),
            scopes: BTreeSet::from(["t2/i1".into()]),
        }];
        let visible = Visibility::new(&ledger);
        assert!(visible.owner(2, None).is_none());
        assert!(visible.owner(3, None).is_some());
        assert!(visible.hidden(
            2,
            Some(Scope {
                turn: 2,
                iteration: 1
            })
        ));
        assert!(!visible.hidden(
            2,
            Some(Scope {
                turn: 2,
                iteration: 2
            })
        ));
        assert_eq!(
            visible.steps(2).collect::<Vec<_>>(),
            [Scope {
                turn: 2,
                iteration: 1
            }]
        );
    }
}
