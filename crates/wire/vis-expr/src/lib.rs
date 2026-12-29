//! The view expression language: client state, bindings and local actions.
//!
//! A view declares `state`, a JSON object that each client keeps for itself. Nodes read it
//! with expressions and change it with local actions. Nothing here touches the patch
//! sequence: the owner never sees local state.
//!
//! An expression is a JSON literal or an object with one `$` key. `compile` checks it once;
//! `eval` is total, so it always ends and never fails. The gateway and terminal client use this
//! crate. Companion's evaluator runs the same `contract/fixtures/expr-cases.json` cases.

#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

/// Bounds of one expression and one view.
pub mod limits {
    /// Nested operators in one expression.
    pub const DEPTH: usize = 16;
    /// Operators in one expression.
    pub const OPS: usize = 256;
    /// Segments of one state path.
    pub const PATH_SEGMENTS: usize = 8;
    /// Bytes of the encoded initial state of a view.
    pub const STATE_BYTES: usize = 65_536;
    /// Characters of one `$text` result.
    pub const TEXT_CHARS: usize = 20_000;
}

/// Why an expression or action is refused. `rule` names the contract rule.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExprError {
    pub rule: &'static str,
    pub path: String,
    pub text: String,
}

impl ExprError {
    fn new(rule: &'static str, path: &str, text: impl Into<String>) -> Self {
        Self {
            rule,
            path: path.to_owned(),
            text: text.into(),
        }
    }
}

impl std::fmt::Display for ExprError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} - {} ({})", self.path, self.text, self.rule)
    }
}

/// Where a value comes from: the client state or the current item of an `each`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Root {
    State,
    Item,
}

/// One pointer segment with `~0` and `~1` decoded.
fn unescape(raw: &str, at: &str) -> Result<String, ExprError> {
    let mut parts = raw.split('~');
    let mut seg = parts.next().unwrap_or_default().to_owned();
    for part in parts {
        let (c, rest) = part
            .strip_prefix('0')
            .map(|r| ('~', r))
            .or_else(|| part.strip_prefix('1').map(|r| ('/', r)))
            .ok_or_else(|| ExprError::new("expr_path", at, "~ must be ~0 or ~1"))?;
        seg.push(c);
        seg.push_str(rest);
    }
    Ok(seg)
}

/// A checked JSON Pointer, such as `/filter/text`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Path {
    pub root: Root,
    pub segments: Vec<String>,
}

impl Path {
    /// Check `text` as a path from `root`; `at` names its place for errors.
    pub fn parse(root: Root, text: &str, at: &str) -> Result<Self, ExprError> {
        if text.is_empty() {
            return Ok(Self {
                root,
                segments: Vec::new(),
            });
        }
        let Some(rest) = text.strip_prefix('/') else {
            return Err(ExprError::new("expr_path", at, "a path starts with /"));
        };
        let mut segments = Vec::new();
        for raw in rest.split('/') {
            let seg = unescape(raw, at)?;
            if seg.is_empty() {
                return Err(ExprError::new(
                    "expr_path",
                    at,
                    "a path has an empty segment",
                ));
            }
            segments.push(seg);
        }
        if segments.len() > limits::PATH_SEGMENTS {
            return Err(ExprError::new(
                "expr_path",
                at,
                "a path has more than 8 segments",
            ));
        }
        Ok(Self { root, segments })
    }

    /// The value at this path, or null.
    pub fn read<'a>(&self, base: &'a Value) -> &'a Value {
        let mut at = base;
        for seg in &self.segments {
            at = match at {
                Value::Object(m) => m.get(seg).unwrap_or(&Value::Null),
                Value::Array(a) => seg
                    .parse::<usize>()
                    .ok()
                    .and_then(|i| a.get(i))
                    .unwrap_or(&Value::Null),
                Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => &Value::Null,
            };
        }
        at
    }

    /// The pointer text of this path.
    pub fn pointer(&self) -> String {
        self.segments
            .iter()
            .map(|s| format!("/{}", s.replace('~', "~0").replace('/', "~1")))
            .collect()
    }

    /// True when a change at `other` can change the value at `self`.
    pub fn overlaps(&self, other: &Path) -> bool {
        self.root == other.root
            && self
                .segments
                .iter()
                .zip(&other.segments)
                .all(|(a, b)| a == b)
    }
}

/// A compiled expression.
#[derive(Debug, Clone, PartialEq)]
pub enum Expr {
    Lit(Value),
    Read(Path),
    Index,
    Not(Box<Expr>),
    And(Vec<Expr>),
    Or(Vec<Expr>),
    Cmp(Cmp, Box<Expr>, Box<Expr>),
    If(Box<Expr>, Box<Expr>, Box<Expr>),
    Text(Vec<Expr>),
    Count(Box<Expr>),
    Contains(Box<Expr>, Box<Expr>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Cmp {
    Eq,
    Ne,
    Lt,
    Lte,
    Gt,
    Gte,
}

/// What a compiled expression may read.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Scope {
    /// True inside the template of an `each` node, where `$item` and `$index` exist.
    pub has_item: bool,
}

struct Budget {
    ops: usize,
}

/// Check `value` as an expression at JSON path `at`.
pub fn compile(value: &Value, scope: Scope, at: &str) -> Result<Expr, ExprError> {
    let mut budget = Budget { ops: 0 };
    build(value, scope, at, 0, &mut budget)
}

fn fault(rule: &'static str, at: &str, text: impl Into<String>) -> ExprError {
    ExprError::new(rule, at, text)
}

/// The one operator of an expression object, after the depth and size checks.
/// `None` means `value` is a plain literal.
fn head<'v>(
    value: &'v Value,
    at: &str,
    depth: usize,
    budget: &mut Budget,
) -> Result<Option<(&'v String, &'v Value)>, ExprError> {
    let map = match value {
        Value::Object(map) => map,
        Value::Array(_) => return Err(fault("expr_shape", at, "an array literal needs $lit")),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => return Ok(None),
    };
    if depth >= limits::DEPTH {
        return Err(fault(
            "expr_depth",
            at,
            "the expression nests more than 16 operators",
        ));
    }
    budget.ops = budget.ops.saturating_add(1);
    if budget.ops > limits::OPS {
        return Err(fault(
            "expr_size",
            at,
            "the expression has more than 256 operators",
        ));
    }
    let mut entries = map.iter();
    match (entries.next(), entries.next()) {
        (Some(entry), None) => Ok(Some(entry)),
        _ => Err(fault(
            "expr_shape",
            at,
            "an operator object has exactly one key",
        )),
    }
}

/// Where one operator sits, for its arguments and errors.
struct Site<'a> {
    op: &'a str,
    here: String,
    scope: Scope,
    depth: usize,
}

impl Site<'_> {
    fn one(&self, v: &Value, b: &mut Budget) -> Result<Box<Expr>, ExprError> {
        build(v, self.scope, &self.here, self.depth.saturating_add(1), b).map(Box::new)
    }

    fn list(
        &self,
        v: &Value,
        min: usize,
        max: usize,
        b: &mut Budget,
    ) -> Result<Vec<Expr>, ExprError> {
        let Value::Array(items) = v else {
            return Err(fault(
                "expr_shape",
                &self.here,
                format!("{} takes an array", self.op),
            ));
        };
        if items.len() < min || items.len() > max {
            return Err(fault(
                "expr_shape",
                &self.here,
                format!("{} takes {min} to {max} arguments", self.op),
            ));
        }
        items
            .iter()
            .enumerate()
            .map(|(i, v)| {
                build(
                    v,
                    self.scope,
                    &format!("{}/{i}", self.here),
                    self.depth.saturating_add(1),
                    b,
                )
            })
            .collect()
    }

    fn pair(&self, v: &Value, b: &mut Budget) -> Result<(Box<Expr>, Box<Expr>), ExprError> {
        let mut two = self.list(v, 2, 2, b)?.into_iter();
        let left = Box::new(two.next().unwrap_or_default());
        Ok((left, Box::new(two.next().unwrap_or_default())))
    }

    fn path(&self, v: &Value, root: Root) -> Result<Path, ExprError> {
        let Value::String(text) = v else {
            return Err(fault(
                "expr_shape",
                &self.here,
                format!("{} takes a path string", self.op),
            ));
        };
        Path::parse(root, text, &self.here)
    }
}

fn comparison(op: &str) -> Option<Cmp> {
    Some(match op {
        "$eq" => Cmp::Eq,
        "$ne" => Cmp::Ne,
        "$lt" => Cmp::Lt,
        "$lte" => Cmp::Lte,
        "$gt" => Cmp::Gt,
        "$gte" => Cmp::Gte,
        _ => return None,
    })
}

fn build(
    value: &Value,
    scope: Scope,
    at: &str,
    depth: usize,
    budget: &mut Budget,
) -> Result<Expr, ExprError> {
    let Some((op, arg)) = head(value, at, depth, budget)? else {
        return Ok(Expr::Lit(value.clone()));
    };
    let site = Site {
        op,
        here: format!("{at}/{}", op.replace('~', "~0").replace('/', "~1")),
        scope,
        depth,
    };
    if matches!(op.as_str(), "$item" | "$index") && !scope.has_item {
        return Err(fault(
            "expr_scope",
            &site.here,
            format!("{op} is only valid inside an each node"),
        ));
    }
    if let Some(cmp) = comparison(op) {
        let (l, r) = site.pair(arg, budget)?;
        return Ok(Expr::Cmp(cmp, l, r));
    }
    Ok(match op.as_str() {
        "$lit" => Expr::Lit(arg.clone()),
        "$state" => Expr::Read(site.path(arg, Root::State)?),
        "$item" => Expr::Read(site.path(arg, Root::Item)?),
        "$index" if *arg == Value::Bool(true) => Expr::Index,
        "$index" => return Err(fault("expr_shape", &site.here, "$index takes true")),
        "$not" => Expr::Not(site.one(arg, budget)?),
        "$and" => Expr::And(site.list(arg, 1, 16, budget)?),
        "$or" => Expr::Or(site.list(arg, 1, 16, budget)?),
        "$if" => {
            let mut three = site.list(arg, 3, 3, budget)?.into_iter();
            let mut next = || Box::new(three.next().unwrap_or_default());
            let (c, t, e) = (next(), next(), next());
            Expr::If(c, t, e)
        }
        "$text" => Expr::Text(site.list(arg, 1, 32, budget)?),
        "$count" => Expr::Count(site.one(arg, budget)?),
        "$contains" => {
            let (l, r) = site.pair(arg, budget)?;
            Expr::Contains(l, r)
        }
        _ => {
            return Err(fault(
                "expr_op",
                &site.here,
                format!("unknown operator {op}"),
            ));
        }
    })
}

impl Default for Expr {
    fn default() -> Self {
        Self::Lit(Value::Null)
    }
}

/// What an expression reads when it runs.
#[derive(Debug, Clone, Copy)]
pub struct Env<'a> {
    pub state: &'a Value,
    pub item: &'a Value,
    pub index: usize,
}

/// JSON truth: null, false, 0, "" and [] are false; every other value is true.
pub fn truthy(v: &Value) -> bool {
    match v {
        Value::Null => false,
        Value::Bool(b) => *b,
        Value::Number(n) => n.as_f64().is_some_and(|x| x != 0.0 && !x.is_nan()),
        Value::String(s) => !s.is_empty(),
        Value::Array(a) => !a.is_empty(),
        Value::Object(_) => true,
    }
}

impl Expr {
    /// The value of this expression. Never fails: a missing path reads null.
    pub fn eval(&self, env: &Env<'_>) -> Value {
        match self {
            Self::Lit(v) => v.clone(),
            Self::Read(p) => p
                .read(if p.root == Root::State {
                    env.state
                } else {
                    env.item
                })
                .clone(),
            Self::Index => Value::from(env.index),
            Self::Not(e) => Value::Bool(!truthy(&e.eval(env))),
            Self::And(items) => Value::Bool(items.iter().all(|e| truthy(&e.eval(env)))),
            Self::Or(items) => Value::Bool(items.iter().any(|e| truthy(&e.eval(env)))),
            Self::Cmp(cmp, l, r) => Value::Bool(compare(*cmp, &l.eval(env), &r.eval(env))),
            Self::If(c, t, e) => {
                if truthy(&c.eval(env)) {
                    t.eval(env)
                } else {
                    e.eval(env)
                }
            }
            Self::Text(parts) => {
                let out: String = parts.iter().map(|part| text(&part.eval(env))).collect();
                Value::String(if out.chars().count() > limits::TEXT_CHARS {
                    out.chars().take(limits::TEXT_CHARS).collect()
                } else {
                    out
                })
            }
            Self::Count(e) => match e.eval(env) {
                Value::Array(a) => Value::from(a.len()),
                Value::String(s) => Value::from(s.chars().count()),
                Value::Object(m) => Value::from(m.len()),
                Value::Null | Value::Bool(_) | Value::Number(_) => Value::from(0),
            },
            Self::Contains(hay, needle) => Value::Bool(contains(&hay.eval(env), &needle.eval(env))),
        }
    }

    /// The paths this expression reads, for dependency tracking.
    pub fn reads(&self, out: &mut Vec<Path>) {
        match self {
            Self::Lit(_) | Self::Index => {}
            Self::Read(p) => out.push(p.clone()),
            Self::Not(e) | Self::Count(e) => e.reads(out),
            Self::And(v) | Self::Or(v) | Self::Text(v) => v.iter().for_each(|e| e.reads(out)),
            Self::Cmp(_, a, b) | Self::Contains(a, b) => {
                a.reads(out);
                b.reads(out);
            }
            Self::If(a, b, c) => {
                a.reads(out);
                b.reads(out);
                c.reads(out);
            }
        }
    }
}

fn compare(cmp: Cmp, l: &Value, r: &Value) -> bool {
    let ord = match (l, r) {
        (Value::Number(a), Value::Number(b)) => a
            .as_f64()
            .zip(b.as_f64())
            .and_then(|(a, b)| a.partial_cmp(&b)),
        (Value::String(a), Value::String(b)) => Some(utf16_cmp(a, b)),
        _ => None,
    };
    match cmp {
        Cmp::Eq => ord.map_or_else(|| same(l, r), std::cmp::Ordering::is_eq),
        Cmp::Ne => !ord.map_or_else(|| same(l, r), std::cmp::Ordering::is_eq),
        Cmp::Lt => ord.is_some_and(std::cmp::Ordering::is_lt),
        Cmp::Lte => ord.is_some_and(std::cmp::Ordering::is_le),
        Cmp::Gt => ord.is_some_and(std::cmp::Ordering::is_gt),
        Cmp::Gte => ord.is_some_and(std::cmp::Ordering::is_ge),
    }
}

/// Deep JSON equality where numbers compare by value, so `[1]` equals `[1.0]`.
fn same(l: &Value, r: &Value) -> bool {
    match (l, r) {
        (Value::Number(a), Value::Number(b)) => a.as_f64() == b.as_f64(),
        (Value::Array(a), Value::Array(b)) => {
            a.len() == b.len() && a.iter().zip(b).all(|(x, y)| same(x, y))
        }
        (Value::Object(a), Value::Object(b)) => {
            a.len() == b.len() && a.iter().all(|(k, x)| b.get(k).is_some_and(|y| same(x, y)))
        }
        _ => l == r,
    }
}

/// Compare strings by UTF-16 code units, as JavaScript does.
pub fn utf16_cmp(a: &str, b: &str) -> std::cmp::Ordering {
    a.encode_utf16().cmp(b.encode_utf16())
}

fn contains(hay: &Value, needle: &Value) -> bool {
    match hay {
        Value::String(h) => match needle {
            Value::String(n) => h.to_lowercase().contains(&n.to_lowercase()),
            Value::Null
            | Value::Bool(_)
            | Value::Number(_)
            | Value::Array(_)
            | Value::Object(_) => false,
        },
        Value::Array(items) => items.iter().any(|v| compare(Cmp::Eq, v, needle)),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::Object(_) => false,
    }
}

/// The text of a value: strings as is, numbers as JavaScript prints them, null as "".
pub fn text(v: &Value) -> String {
    match v {
        Value::Bool(b) => b.to_string(),
        Value::String(s) => s.clone(),
        Value::Number(n) => n.as_f64().map_or_else(|| n.to_string(), js_number),
        Value::Null | Value::Array(_) | Value::Object(_) => String::new(),
    }
}

/// Format `x` like JavaScript `Number.prototype.toString()`.
pub fn js_number(x: f64) -> String {
    if x.is_nan() {
        return "NaN".into();
    }
    if x == 0.0 {
        return "0".into();
    }
    if x.is_infinite() {
        return if x > 0.0 {
            "Infinity".into()
        } else {
            "-Infinity".into()
        };
    }
    let sign = if x < 0.0 { "-" } else { "" };
    // Shortest round-trip digits and exponent, such as "1.25e2".
    let sci = format!("{:e}", x.abs());
    let (mantissa, exp) = sci.split_once('e').unwrap_or((&sci, "0"));
    let digits: String = mantissa.chars().filter(char::is_ascii_digit).collect();
    let k = i64::try_from(digits.len()).unwrap_or(i64::MAX);
    let n = exp.parse::<i64>().unwrap_or(0).saturating_add(1);
    let zeros = |count: i64| "0".repeat(usize::try_from(count).unwrap_or(0));
    let body = if k <= n && n <= 21 {
        format!("{digits}{}", zeros(n.saturating_sub(k)))
    } else if 0 < n && n <= 21 {
        let (whole, part) = digits.split_at(usize::try_from(n).unwrap_or(0));
        format!("{whole}.{part}")
    } else if -6 < n && n <= 0 {
        format!("0.{}{digits}", zeros(n.saturating_neg()))
    } else {
        let e = n.saturating_sub(1);
        let sign_e = if e >= 0 { "+" } else { "-" };
        if k == 1 {
            format!("{digits}e{sign_e}{}", e.abs())
        } else {
            let (first, rest) = digits.split_at(1);
            format!("{first}.{rest}e{sign_e}{}", e.abs())
        }
    };
    format!("{sign}{body}")
}

/// A local action: what a press or an input does to the client state.
#[derive(Debug, Clone, PartialEq)]
pub enum Action {
    Set(Path, Expr),
    Toggle(Path),
    /// Sort a slot by a key, or flip its direction when it already sorts by that key.
    Sort(Path, String),
}

/// Check the `on` list of a node: `{"$set": [path, expr]}`, `{"$toggle": path}` or
/// `{"$sort": [path, key]}`.
pub fn compile_actions(value: &Value, scope: Scope, at: &str) -> Result<Vec<Action>, ExprError> {
    let Value::Array(items) = value else {
        return Err(fault("expr_shape", at, "on takes an array of actions"));
    };
    if items.is_empty() || items.len() > 8 {
        return Err(fault("expr_shape", at, "on takes 1 to 8 actions"));
    }
    items
        .iter()
        .enumerate()
        .map(|(i, item)| action(item, scope, &format!("{at}/{i}")))
        .collect()
}

fn target(v: &Value, here: &str) -> Result<Path, ExprError> {
    let Value::String(s) = v else {
        return Err(fault("expr_shape", here, "an action writes a state path"));
    };
    let p = Path::parse(Root::State, s, here)?;
    if p.segments.is_empty() {
        return Err(fault(
            "expr_path",
            here,
            "an action cannot replace the whole state",
        ));
    }
    Ok(p)
}

fn action(item: &Value, scope: Scope, here: &str) -> Result<Action, ExprError> {
    let Some((op, arg)) = item
        .as_object()
        .filter(|m| m.len() == 1)
        .and_then(|m| m.iter().next())
    else {
        return Err(fault(
            "expr_shape",
            here,
            "an action object has exactly one key",
        ));
    };
    match op.as_str() {
        "$set" => {
            let Some([path, value]) = arg
                .as_array()
                .map(Vec::as_slice)
                .and_then(|a| <&[Value; 2]>::try_from(a).ok())
            else {
                return Err(fault("expr_shape", here, "$set takes [path, value]"));
            };
            Ok(Action::Set(
                target(path, here)?,
                compile(value, scope, &format!("{here}/$set/1"))?,
            ))
        }
        "$toggle" => Ok(Action::Toggle(target(arg, here)?)),
        "$sort" => {
            let Some([path, Value::String(key)]) = arg
                .as_array()
                .map(Vec::as_slice)
                .and_then(|a| <&[Value; 2]>::try_from(a).ok())
            else {
                return Err(fault("expr_shape", here, "$sort takes [path, key]"));
            };
            if key.is_empty() || key.chars().count() > 40 {
                return Err(fault(
                    "expr_shape",
                    here,
                    "a sort key has 1 to 40 characters",
                ));
            }
            Ok(Action::Sort(target(path, here)?, key.clone()))
        }
        _ => Err(fault("expr_op", here, format!("unknown action {op}"))),
    }
}

/// The value that an expression gives as it is: `[...]` of `{"$lit": [...]}`.
pub fn literal(source: &Value) -> Option<&Value> {
    let mut keys = source.as_object()?.iter();
    keys.find_map(|(op, value)| (op == "$lit").then_some(value))
}

/// How a list is sorted, as its slot of the state keeps it.
#[derive(Deserialize, PartialEq, Serialize)]
struct SortSlot<'a> {
    by: &'a str,
    dir: Direction,
}

#[derive(Clone, Copy, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
enum Direction {
    Asc,
    Desc,
}

impl Action {
    /// The path this action writes.
    pub fn target(&self) -> &Path {
        match self {
            Self::Set(p, _) | Self::Toggle(p) | Self::Sort(p, _) => p,
        }
    }

    /// The value this action writes, read against `env`.
    fn value(&self, env: &Env<'_>) -> Value {
        match self {
            Self::Set(_, e) => e.eval(env),
            Self::Toggle(p) => Value::Bool(!truthy(p.read(env.state))),
            Self::Sort(p, key) => {
                let ascending = SortSlot {
                    by: key,
                    dir: Direction::Asc,
                };
                let before = SortSlot::deserialize(p.read(env.state)).ok();
                let dir = if before.as_ref() == Some(&ascending) {
                    Direction::Desc
                } else {
                    Direction::Asc
                };
                serde_json::json!(SortSlot { by: key, dir })
            }
        }
    }
}

/// Run a batch of actions in order on a copy of `state`. Each action reads the state the
/// earlier ones left. `None` when an action writes below a value that is not a map, or the
/// result is over [`limits::STATE_BYTES`] or deeper than [`limits::DEPTH`]: the batch then
/// changes nothing.
pub fn run(actions: &[Action], state: &Value, item: &Value, index: usize) -> Option<Value> {
    let mut next = state.clone();
    for action in actions {
        let value = action.value(&Env {
            state: &next,
            item,
            index,
        });
        write(&mut next, &action.target().segments, value)?;
    }
    let fits = depth(&next) <= limits::DEPTH
        && serde_json::to_vec(&next).is_ok_and(|b| b.len() <= limits::STATE_BYTES);
    fits.then_some(next)
}

/// Levels of maps and lists in a value; a scalar has depth 0.
pub fn depth(v: &Value) -> usize {
    match v {
        Value::Array(a) => a.iter().map(depth).max().unwrap_or(0).saturating_add(1),
        Value::Object(m) => m.values().map(depth).max().unwrap_or(0).saturating_add(1),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => 0,
    }
}

/// Write `value` at `segments`. A missing key on the way becomes a map; any other value
/// that is not a map refuses the write.
fn write(state: &mut Value, segments: &[String], value: Value) -> Option<()> {
    let (last, parents) = segments.split_last()?;
    let mut at = state.as_object_mut()?;
    for seg in parents {
        at = at
            .entry(seg.clone())
            .or_insert_with(|| Value::Object(Map::new()))
            .as_object_mut()?;
    }
    at.insert(last.clone(), value);
    Some(())
}

/// Check that a state path names a key of the declared initial state.
pub fn declared(state: &Value, path: &Path, at: &str) -> Result<(), ExprError> {
    if path.root != Root::State {
        return Ok(());
    }
    let mut node = state;
    for seg in &path.segments {
        match node {
            Value::Object(m) => match m.get(seg) {
                Some(next) => node = next,
                None => {
                    return Err(ExprError::new(
                        "expr_state",
                        at,
                        format!("the state declares no {}", path.pointer()),
                    ));
                }
            },
            // Below a list or a value, any index or key is allowed: it reads null when absent.
            Value::Null
            | Value::Bool(_)
            | Value::Number(_)
            | Value::String(_)
            | Value::Array(_) => {
                return Ok(());
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests;
