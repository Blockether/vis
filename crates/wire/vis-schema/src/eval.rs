use crate::{
    Problem, formats, number,
    refs::{self, Entry, Index},
    uri,
};
use serde_json::{Map, Value};
use std::collections::BTreeSet;

const ERRORS: usize = 10;
const DRAFT: &str = "https://json-schema.org/draft/2020-12/vocab/";

#[derive(Default)]
struct Outcome {
    errors: Vec<Problem>,
    seen: BTreeSet<usize>,
}

impl Outcome {
    fn ok(&self) -> bool {
        self.errors.is_empty()
    }
    fn push(&mut self, p: Problem) {
        if self.errors.len() < ERRORS {
            self.errors.push(p);
        }
    }
    fn merge(&mut self, mut other: Self) {
        other.errors.truncate(ERRORS - self.errors.len());
        self.errors.append(&mut other.errors);
        self.seen.append(&mut other.seen);
    }
    fn child(&mut self, mut other: Self) {
        other.seen.clear();
        self.merge(other);
    }
}

type Checked = Result<Outcome, Problem>;

#[derive(Clone, Copy)]
struct Policy {
    format: bool,
    validation: bool,
    draft: u8,
}

struct Eval<'a, 'i> {
    index: &'i Index<'a>,
    scope: Vec<String>,
    assertion: bool,
    depth: usize,
    instance: String,
    path: String,
    keyword: Option<&'static str>,
    /// The parameters of the next error.
    params: Value,
}

pub(crate) fn validate(
    index: &Index<'_>,
    root: &Entry<'_>,
    input: &Value,
    assertion: bool,
) -> Result<(), Vec<Problem>> {
    let mut ev = Eval {
        index,
        scope: vec![root.base.clone()],
        assertion,
        depth: 0,
        instance: String::new(),
        path: String::new(),
        keyword: None,
        params: Value::Null,
    };
    let policy = Policy {
        format: assertion,
        validation: true,
        draft: 20,
    };
    match ev.run(root.schema, input, policy, true) {
        Ok(result) if result.ok() => Ok(()),
        Ok(result) => Err(result.errors),
        Err(problem) => Err(vec![problem]),
    }
}

impl<'a> Eval<'a, '_> {
    fn problem(&self, key: &str, message: impl Into<String>) -> Problem {
        Problem {
            instance_path: self.instance.clone(),
            schema_path: self.path.clone(),
            keyword: key.to_owned(),
            message: message.into(),
            params: Box::default(),
        }
    }

    fn error(
        &mut self,
        out: &mut Outcome,
        key: &str,
        suffix: Option<&str>,
        message: impl Into<String>,
    ) {
        let params = std::mem::take(&mut self.params);
        if out.errors.len() < ERRORS {
            let len = self.path.len();
            uri::push(&mut self.path, key);
            if let Some(s) = suffix {
                uri::push(&mut self.path, s);
            }
            out.push(Problem {
                params: Box::new(params),
                ..self.problem(key, message)
            });
            self.path.truncate(len);
        }
    }

    fn at(&mut self, path: At<'_>, schema: &Value, input: &Value, policy: Policy) -> Checked {
        let len = self.path.len();
        let inst = self.instance.len();
        let parent = self.keyword.replace(path.key);
        uri::push(&mut self.path, path.key);
        if let Some(s) = path.suffix {
            uri::push(&mut self.path, s);
        }
        if let Some(s) = path.member {
            uri::push(&mut self.instance, s);
        }
        let result = if schema == &Value::Bool(false) {
            let mut out = Outcome::default();
            out.push(self.problem(path.key, "the false schema rejects every instance"));
            Ok(out)
        } else {
            self.run(schema, input, policy, false)
        };
        self.path.truncate(len);
        self.instance.truncate(inst);
        self.keyword = parent;
        result
    }

    fn run(&mut self, schema: &Value, input: &Value, mut policy: Policy, entered: bool) -> Checked {
        if self.depth >= refs::DEPTH {
            return Err(self.problem("", "schema recursion did not terminate"));
        }
        if let Some(flag) = schema.as_bool() {
            let mut out = Outcome::default();
            if !flag {
                out.push(self.problem("falseSchema", "the false schema rejects every instance"));
            }
            return Ok(out);
        }
        if !schema.is_object() {
            return Err(self.problem("", "a JSON Schema must be an object or a boolean"));
        }
        let scope = self.scope.len();
        if !entered && schema.get("$id").is_some_and(Value::is_string) {
            let base = refs::base_of(self.base(), schema);
            self.scope.push(base);
        }
        if let Some(meta) = schema.get("$schema").and_then(Value::as_str) {
            let meta = uri::fragment(meta).0;
            let vocab = self
                .index
                .lookup(meta)
                .and_then(|e| e.schema.get("$vocabulary")?.as_object());
            policy = Policy {
                format: self.assertion
                    || vocab.is_some_and(|v| {
                        v.contains_key(concat!(
                            "https://json-schema.org/draft/2020-12/vocab/",
                            "format-assertion"
                        ))
                    }),
                validation: meta == refs::META
                    || vocab.is_none_or(|v| v.contains_key(&[DRAFT, "validation"].concat())),
                draft: match meta {
                    "https://json-schema.org/draft/2019-09/schema" => 19,
                    "http://json-schema.org/draft-07/schema" => 7,
                    "http://json-schema.org/draft-06/schema" => 6,
                    "http://json-schema.org/draft-04/schema" => 4,
                    _ => 20,
                },
            };
        }
        self.depth += 1;
        let res = self.object_schema(schema, input, policy);
        self.depth -= 1;
        self.scope.truncate(scope);
        res
    }

    fn base(&self) -> &str {
        self.scope.last().map(String::as_str).unwrap_or_default()
    }

    fn reference(&mut self, key: &str, r: &str, input: &Value, policy: Policy) -> Checked {
        let target = self.index.target(
            &uri::resolve(self.base(), r),
            key == "$dynamicRef",
            &self.scope,
        );
        let Some(target) = target else {
            return Err(self.problem(key, format!("cannot resolve {key} {}", quoted(r))));
        };
        let len = self.path.len();
        uri::push(&mut self.path, key);
        let push = self.base() != target.base;
        if push {
            self.scope.push(target.base);
        }
        // Skjema keeps the parent's keyword when a reference lands on false.
        let result = if target.schema == &Value::Bool(false) {
            let mut out = Outcome::default();
            out.push(self.problem(
                self.keyword.unwrap_or("falseSchema"),
                "the false schema rejects every instance",
            ));
            Ok(out)
        } else {
            self.run(target.schema, input, policy, true)
        };
        if push {
            self.scope.pop();
        }
        self.path.truncate(len);
        result
    }

    fn object_schema(&mut self, schema: &Value, input: &Value, policy: Policy) -> Checked {
        let mut out = Outcome::default();
        for key in ["$ref", "$dynamicRef"] {
            if (key == "$ref" || policy.draft == 20)
                && let Some(r) = schema.get(key).and_then(Value::as_str)
            {
                out.merge(self.reference(key, r, input, policy)?);
            }
        }
        for key in ["allOf", "anyOf", "oneOf"] {
            if let Some(branches) = schema.get(key).and_then(Value::as_array) {
                self.branches(&mut out, key, branches, input, policy)?;
            }
        }
        if let Some(sub) = schema.get("not")
            && self.at(At::new("not"), sub, input, policy)?.ok()
        {
            self.error(
                &mut out,
                "not",
                None,
                "the instance matches the not subschema",
            );
        }
        if policy.draft >= 7
            && let Some(sub) = schema.get("if")
        {
            let test = self.at(At::new("if"), sub, input, policy)?;
            let arm = if test.ok() {
                out.merge(test);
                "then"
            } else {
                "else"
            };
            if let Some(sub) = schema.get(arm) {
                out.merge(self.at(At::new(arm), sub, input, policy)?);
            }
        }
        if let Some(obj) = input.as_object() {
            self.object(&mut out, schema, input, obj, policy)?;
        }
        if let Some(a) = input.as_array() {
            self.array(&mut out, schema, a, policy)?;
        }
        if policy.validation {
            self.assertions(&mut out, schema, input, policy.draft);
        }
        if policy.format
            && let Some(f) = schema.get("format").and_then(Value::as_str)
            && let Some(s) = input.as_str()
            && !formats::valid(f, s)
        {
            self.params = serde_json::json!({"format": f});
            self.error(
                &mut out,
                "format",
                None,
                format!("the string is not a valid {f}"),
            );
        }
        if policy.draft >= 19 {
            self.unevaluated(&mut out, schema, input, policy)?;
        }
        Ok(out)
    }

    fn branches(
        &mut self,
        into: &mut Outcome,
        key: &'static str,
        schemas: &[Value],
        input: &Value,
        policy: Policy,
    ) -> Result<(), Problem> {
        let mut bad = Outcome::default();
        let mut good = Outcome::default();
        let mut count = 0;
        for (i, schema) in schemas.iter().enumerate() {
            let out = self.at(At::new(key).suffix(&i.to_string()), schema, input, policy)?;
            if key == "allOf" {
                into.merge(out);
            } else if out.ok() {
                count += 1;
                good.merge(out);
            } else {
                bad.merge(out);
            }
        }
        if key == "allOf" {
            return Ok(());
        }
        if count == 0 {
            self.error(
                into,
                key,
                None,
                format!("the instance matches none of the {key} subschemas"),
            );
            into.merge(bad);
        } else if key == "oneOf" && count != 1 {
            self.error(
                into,
                key,
                None,
                format!("the instance matches {count} oneOf subschemas, exactly one is allowed"),
            );
        } else {
            into.merge(good);
        }
        Ok(())
    }

    fn object(
        &mut self,
        out: &mut Outcome,
        schema: &Value,
        input: &Value,
        obj: &Map<String, Value>,
        policy: Policy,
    ) -> Result<(), Problem> {
        for (key, active) in [
            ("dependentSchemas", policy.draft >= 19),
            ("dependencies", true),
        ] {
            if active {
                for (member, s) in members(schema, key).filter(|(k, _)| obj.contains_key(*k)) {
                    if key == "dependencies"
                        && let Some(a) = s.as_array()
                    {
                        self.required(out, key, Some(member), a, obj);
                    } else {
                        out.merge(self.at(At::new(key).suffix(member), s, input, policy)?);
                    }
                }
            }
        }
        let props = schema.get("properties").and_then(Value::as_object);
        let additional = schema.get("additionalProperties");
        let patterns = members(schema, "patternProperties").collect::<Vec<_>>();
        for (i, (key, value)) in ordered(obj).enumerate() {
            let mut covered = false;
            if let Some(s) = props.and_then(|m| m.get(key)) {
                covered = true;
                out.child(self.at(
                    At::new("properties").suffix(key).member(key),
                    s,
                    value,
                    policy,
                )?);
            }
            for &(p, s) in &patterns {
                if self.index.matches(p, key) {
                    covered = true;
                    out.child(self.at(
                        At::new("patternProperties").suffix(p).member(key),
                        s,
                        value,
                        policy,
                    )?);
                }
            }
            if !covered && let Some(s) = additional {
                if s == &Value::Bool(false) {
                    self.params = serde_json::json!({"additionalProperty": key});
                    self.error(
                        out,
                        "additionalProperties",
                        None,
                        format!("additional property {} is not allowed", quoted(key)),
                    );
                } else {
                    out.child(self.at(
                        At::new("additionalProperties").member(key),
                        s,
                        value,
                        policy,
                    )?);
                }
                covered = true;
            }
            if covered && self.index.annotate {
                out.seen.insert(i);
            }
        }
        if policy.draft >= 6
            && let Some(s) = schema.get("propertyNames")
        {
            for (key, _) in ordered(obj) {
                out.child(self.at(
                    At::new("propertyNames").member(key),
                    s,
                    &Value::String(key.clone()),
                    policy,
                )?);
            }
        }
        Ok(())
    }

    fn array(
        &mut self,
        out: &mut Outcome,
        schema: &Value,
        input: &[Value],
        policy: Policy,
    ) -> Result<(), Problem> {
        let (prefix, items) = if policy.draft < 20 {
            if let Some(tuple) = schema.get("items").and_then(Value::as_array) {
                (Some(tuple), schema.get("additionalItems"))
            } else {
                (None, schema.get("items"))
            }
        } else {
            (
                schema.get("prefixItems").and_then(Value::as_array),
                schema.get("items"),
            )
        };
        for (i, value) in input.iter().enumerate() {
            if let Some(s) = prefix.and_then(|a| a.get(i)) {
                let name = i.to_string();
                out.child(self.at(
                    At::new("prefixItems").suffix(&name).member(&name),
                    s,
                    value,
                    policy,
                )?);
            } else if let Some(s) = items {
                out.child(self.at(At::new("items").member(&i.to_string()), s, value, policy)?);
            } else {
                break;
            }
            if self.index.annotate {
                out.seen.insert(i);
            }
        }
        if policy.draft >= 6
            && let Some(s) = schema.get("contains")
        {
            let mut hits = 0;
            for (i, value) in input.iter().enumerate() {
                if self
                    .at(At::new("contains").member(&i.to_string()), s, value, policy)?
                    .ok()
                {
                    hits += 1;
                    if self.index.annotate {
                        out.seen.insert(i);
                    }
                }
            }
            let mut min = 1;
            if policy.validation && policy.draft >= 19 {
                min = schema.get("minContains").and_then(bound).unwrap_or(1);
            }
            if hits < min {
                self.error(
                    out,
                    "contains",
                    None,
                    format!(
                        "only {hits} of {} items match contains, at least {min} must",
                        input.len()
                    ),
                );
            }
            if policy.validation
                && policy.draft >= 19
                && let Some(max) = schema.get("maxContains").and_then(bound)
                && hits > max
            {
                self.error(
                    out,
                    "maxContains",
                    None,
                    format!("{hits} items match contains, at most {max} may"),
                );
            }
        }
        Ok(())
    }

    fn unevaluated(
        &mut self,
        out: &mut Outcome,
        schema: &Value,
        input: &Value,
        policy: Policy,
    ) -> Result<(), Problem> {
        if let (Some(s), Some(obj)) = (schema.get("unevaluatedProperties"), input.as_object()) {
            for (i, (key, value)) in ordered(obj).enumerate() {
                if out.seen.insert(i) {
                    out.child(self.at(
                        At::new("unevaluatedProperties").member(key),
                        s,
                        value,
                        policy,
                    )?);
                }
            }
        }
        if let Some(s) = schema.get("unevaluatedItems") {
            for (i, value) in input.as_array().into_iter().flatten().enumerate() {
                if out.seen.insert(i) {
                    out.child(self.at(
                        At::new("unevaluatedItems").member(&i.to_string()),
                        s,
                        value,
                        policy,
                    )?);
                }
            }
        }
        Ok(())
    }

    fn required(
        &mut self,
        out: &mut Outcome,
        key: &str,
        property: Option<&str>,
        names: &[Value],
        obj: &Map<String, Value>,
    ) {
        for missing in names
            .iter()
            .filter_map(Value::as_str)
            .filter(|n| !obj.contains_key(*n))
        {
            self.params = serde_json::json!({"missingProperty": missing});
            let text = if let Some(p) = property {
                format!("property {} requires {}", quoted(p), quoted(missing))
            } else {
                format!("missing required property {}", quoted(missing))
            };
            self.error(
                out,
                key,
                if key == "dependencies" {
                    property
                } else {
                    None
                },
                text,
            );
        }
    }

    fn assertions(&mut self, out: &mut Outcome, schema: &Value, input: &Value, draft: u8) {
        if let Some(t) = schema.get("type") {
            let actual = kind(input);
            let accepts = |t: &Value| {
                t.as_str()
                    .is_some_and(|t| t == actual || t == "number" && input.is_number())
            };
            if !accepts(t) && !t.as_array().is_some_and(|a| a.iter().any(accepts)) {
                let want = if let Some(a) = t.as_array() {
                    a.iter()
                        .filter_map(Value::as_str)
                        .collect::<Vec<_>>()
                        .join(" or ")
                } else {
                    t.as_str().unwrap_or_default().to_owned()
                };
                self.params = serde_json::json!({"type": t});
                self.error(out, "type", None, format!("expected {want}, got {actual}"));
            }
        }
        if let Some(a) = schema.get("enum").and_then(Value::as_array)
            && !a.iter().any(|v| number::equal(v, input))
        {
            self.params = serde_json::json!({"allowedValues": a});
            self.error(
                out,
                "enum",
                None,
                "the instance is not one of the enumerated values",
            );
        }
        if draft >= 6
            && let Some(v) = schema.get("const")
            && !number::equal(v, input)
        {
            self.params = serde_json::json!({"allowedValue": v});
            self.error(
                out,
                "const",
                None,
                format!("the instance is not the constant {v}"),
            );
        }
        if let Some(n) = input.as_number() {
            for (key, desc) in [
                ("multipleOf", "is not a multiple of"),
                ("maximum", "is greater than the maximum"),
                ("exclusiveMaximum", "is not below the exclusive maximum"),
                ("minimum", "is less than the minimum"),
                ("exclusiveMinimum", "is not above the exclusive minimum"),
            ] {
                let flag = |name: &str| schema.get(name).and_then(Value::as_bool) == Some(true);
                let target = if draft == 4 && flag("exclusiveMaximum") && key == "maximum"
                    || draft == 4 && flag("exclusiveMinimum") && key == "minimum"
                {
                    None
                } else if draft == 4 && flag(key) && key.starts_with("exclusive") {
                    schema
                        .get(if key.ends_with("Maximum") {
                            "maximum"
                        } else {
                            "minimum"
                        })
                        .and_then(Value::as_number)
                } else {
                    schema.get(key).and_then(Value::as_number)
                };
                let Some(t) = target else {
                    continue;
                };
                let invalid = if key == "multipleOf" {
                    !number::multiple(n, t)
                } else {
                    let cmp = number::cmp(n, t);
                    match key {
                        "maximum" => cmp.is_gt(),
                        "exclusiveMaximum" => cmp.is_ge(),
                        "minimum" => cmp.is_lt(),
                        _ => cmp.is_le(),
                    }
                };
                if invalid {
                    self.params = serde_json::json!({"limit": t});
                    self.error(
                        out,
                        key,
                        None,
                        format!("{} {desc} {}", number::wording(n), number::wording(t)),
                    );
                }
            }
        }
        if let Some(s) = input.as_str() {
            self.length(out, schema, Length::String, s.chars().count());
            if let Some(p) = schema.get("pattern").and_then(Value::as_str)
                && !self.index.matches(p, s)
            {
                self.params = serde_json::json!({"pattern": p});
                self.error(
                    out,
                    "pattern",
                    None,
                    format!("the string does not match the pattern {}", quoted(p)),
                );
            }
        }
        if let Some(a) = input.as_array() {
            self.length(out, schema, Length::Array, a.len());
            if schema.get("uniqueItems").and_then(Value::as_bool) == Some(true) {
                'outer: for (i, v) in a.iter().enumerate() {
                    if let Some(j) = a[..i].iter().position(|u| number::equal(v, u)) {
                        self.error(
                            out,
                            "uniqueItems",
                            None,
                            format!("items {i} and {j} are duplicates"),
                        );
                        break 'outer;
                    }
                }
            }
        }
        if let Some(o) = input.as_object() {
            self.length(out, schema, Length::Object, o.len());
            if let Some(names) = schema.get("required").and_then(Value::as_array) {
                self.required(out, "required", None, names, o);
            }
            if draft >= 19 {
                for (member, required) in members(schema, "dependentRequired") {
                    if o.contains_key(member)
                        && let Some(names) = required.as_array()
                    {
                        self.required(out, "dependentRequired", Some(member), names, o);
                    }
                }
            }
        }
    }

    fn length(&mut self, out: &mut Outcome, schema: &Value, kind: Length, count: usize) {
        let (min, max, noun, unit) = match kind {
            Length::String => ("minLength", "maxLength", "string is", "characters long"),
            Length::Array => ("minItems", "maxItems", "array has", "items"),
            Length::Object => ("minProperties", "maxProperties", "object has", "properties"),
        };
        for (key, how, high) in [(max, "maximum", true), (min, "minimum", false)] {
            if let Some(limit) = schema.get(key)
                && let Some(n) = bound(limit)
                && if high { count > n } else { count < n }
            {
                self.params = serde_json::json!({"limit": limit, "actual": count});
                self.error(
                    out,
                    key,
                    None,
                    format!("the {noun} {count} {unit}, the {how} is {limit}"),
                );
            }
        }
    }
}

fn bound(v: &Value) -> Option<usize> {
    v.as_u64()
        .map(|n| usize::try_from(n).unwrap_or(usize::MAX))
        .or_else(|| v.as_f64().map(|n| n as usize))
}

fn kind(v: &Value) -> &'static str {
    match v {
        Value::Null => "null",
        Value::Bool(_) => "boolean",
        Value::Array(_) => "array",
        Value::Object(_) => "object",
        Value::String(_) => "string",
        Value::Number(n) => {
            if number::integer(n) {
                "integer"
            } else {
                "number"
            }
        }
    }
}

fn members<'a>(s: &'a Value, key: &str) -> impl Iterator<Item = (&'a String, &'a Value)> {
    s.get(key)
        .and_then(Value::as_object)
        .into_iter()
        .flat_map(ordered)
}

// The schema reader keeps objects in a hash trie and walks its entries
// in trie order. Reproduce that order before applying the ten-error limit.
fn ordered(obj: &Map<String, Value>) -> impl Iterator<Item = (&String, &Value)> {
    let mut entries: Vec<_> = obj
        .iter()
        .enumerate()
        .map(|(i, (key, value))| ((key_rank(key), i), (key, value)))
        .collect();
    entries.sort_unstable_by_key(|e| e.0);
    entries.into_iter().map(|(_, entry)| entry)
}

fn key_rank(key: &str) -> u32 {
    let u = key
        .encode_utf16()
        .fold(0_u32, |h, c| h.wrapping_mul(31).wrapping_add(u32::from(c)));
    if u == 0 {
        return 0;
    }
    let k = u
        .wrapping_mul(0xcc9e2d51)
        .rotate_left(15)
        .wrapping_mul(0x1b873593);
    let h = k.rotate_left(13).wrapping_mul(5).wrapping_add(0xe6546b64) ^ 4;
    let h = (h ^ (h >> 16)).wrapping_mul(0x85ebca6b);
    let h = (h ^ (h >> 13)).wrapping_mul(0xc2b2ae35);
    let mut h = h ^ (h >> 16);
    let mut rank = 0;
    for _ in 0..6 {
        rank = (rank << 5) | (h & 31);
        h >>= 5;
    }
    (rank << 2) | h
}

pub(crate) fn quoted(text: &str) -> String {
    Value::String(text.to_owned()).to_string()
}

struct At<'a> {
    key: &'static str,
    suffix: Option<&'a str>,
    member: Option<&'a str>,
}
impl<'a> At<'a> {
    fn new(key: &'static str) -> Self {
        Self {
            key,
            suffix: None,
            member: None,
        }
    }
    fn suffix(mut self, token: &'a str) -> Self {
        self.suffix = Some(token);
        self
    }
    fn member(mut self, token: &'a str) -> Self {
        self.member = Some(token);
        self
    }
}

enum Length {
    String,
    Array,
    Object,
}
