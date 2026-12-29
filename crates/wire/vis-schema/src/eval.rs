use crate::{
    Params, Problem, formats, number,
    refs::{self, Entry, Index},
    uri,
};
use serde_json::{Map, Number, Value};
use std::{collections::BTreeSet, sync::Arc};

const ERRORS: usize = 10;
const DRAFT: &str = "https://json-schema.org/draft/2020-12/vocab/";

#[derive(Default)]
struct Outcome {
    failed: bool,
    /// Empty for a test, which only asks if the schema accepts the instance.
    errors: Vec<Problem>,
    seen: BTreeSet<usize>,
}

impl Outcome {
    fn ok(&self) -> bool {
        !self.failed
    }
    fn push(&mut self, p: Problem) {
        self.failed = true;
        if self.errors.len() < ERRORS {
            self.errors.push(p);
        }
    }
    fn merge(&mut self, mut other: Self) {
        self.failed |= other.failed;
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
    scope: Vec<Arc<str>>,
    assertion: bool,
    depth: usize,
    instance: String,
    path: String,
    keyword: Option<&'static str>,
    /// Only the answer counts, so no error is described.
    is_test: bool,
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
        is_test: false,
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
            params: Params::None,
        }
    }

    fn error(
        &mut self,
        out: &mut Outcome,
        key: &str,
        suffix: Option<&str>,
        what: impl FnOnce() -> (String, Params),
    ) {
        out.failed = true;
        if !self.is_test && out.errors.len() < ERRORS {
            let (message, params) = what();
            let len = self.path.len();
            uri::push(&mut self.path, key);
            if let Some(s) = suffix {
                uri::push(&mut self.path, s);
            }
            out.push(Problem {
                params,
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
            s.push(&mut self.path);
        }
        if let Some(s) = path.member {
            s.push(&mut self.instance);
        }
        let result = if schema == &Value::Bool(false) {
            Ok(self.never(path.key))
        } else {
            self.run(schema, input, policy, false)
        };
        self.path.truncate(len);
        self.instance.truncate(inst);
        self.keyword = parent;
        result
    }

    /// Whether `schema` accepts `input`, and what it covered.
    fn test(&mut self, path: At<'_>, schema: &Value, input: &Value, policy: Policy) -> Checked {
        let outer = std::mem::replace(&mut self.is_test, true);
        let result = self.at(path, schema, input, policy);
        self.is_test = outer;
        result
    }

    /// The answer of the schema `false`.
    fn never(&self, key: &str) -> Outcome {
        let mut out = Outcome {
            failed: true,
            ..Outcome::default()
        };
        if !self.is_test {
            out.push(self.problem(key, "the false schema rejects every instance"));
        }
        out
    }

    fn run(&mut self, schema: &Value, input: &Value, mut policy: Policy, entered: bool) -> Checked {
        if self.depth >= refs::DEPTH {
            return Err(self.problem("", "schema recursion did not terminate"));
        }
        if let Some(flag) = schema.as_bool() {
            return Ok(if flag {
                Outcome::default()
            } else {
                self.never("falseSchema")
            });
        }
        if !schema.is_object() {
            return Err(self.problem("", "a JSON Schema must be an object or a boolean"));
        }
        let scope = self.scope.len();
        if !entered && schema.get("$id").is_some_and(Value::is_string) {
            let base = self.scope.last().map(|base| refs::base_of(base, schema));
            self.scope.extend(base);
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
        self.scope.last().map_or("", |base| base)
    }

    fn reference(&mut self, key: &str, r: &str, input: &Value, policy: Policy) -> Checked {
        let known = self.index.linked(r).filter(|_| key == "$ref").cloned();
        let target = known.or_else(|| {
            let uri = uri::resolve(self.base(), r);
            self.index.target(&uri, key == "$dynamicRef", &self.scope)
        });
        let Some(target) = target else {
            return Err(self.problem(key, format!("cannot resolve {key} {}", quoted(r))));
        };
        let len = self.path.len();
        uri::push(&mut self.path, key);
        let push = *self.base() != *target.base;
        if push {
            self.scope.push(target.base);
        }
        // Skjema keeps the parent's keyword when a reference lands on false.
        let result = if target.schema == &Value::Bool(false) {
            Ok(self.never(self.keyword.unwrap_or("falseSchema")))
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
            && self.test(At::new("not"), sub, input, policy)?.ok()
        {
            self.error(&mut out, "not", None, || {
                plain("the instance matches the not subschema")
            });
        }
        if policy.draft >= 7
            && let Some(sub) = schema.get("if")
        {
            let test = self.test(At::new("if"), sub, input, policy)?;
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
            self.error(&mut out, "format", None, || {
                let text = format!("the string is not a valid {f}");
                (text, Params::Format(f.into()))
            });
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
        if key == "allOf" {
            for (i, schema) in schemas.iter().enumerate() {
                into.merge(self.at(At::new(key).suffix(Token::Index(i)), schema, input, policy)?);
            }
            return Ok(());
        }
        let mut good = Outcome::default();
        let mut count = 0;
        for (i, schema) in schemas.iter().enumerate() {
            let out = self.test(At::new(key).suffix(Token::Index(i)), schema, input, policy)?;
            if out.ok() {
                count += 1;
                good.merge(out);
            }
        }
        if count == 0 {
            self.error(into, key, None, || {
                plain(format!("the instance matches none of the {key} subschemas"))
            });
            // The faults of the branches matter only now.
            if !self.is_test {
                for (i, schema) in schemas.iter().enumerate() {
                    let at = At::new(key).suffix(Token::Index(i));
                    into.merge(self.at(at, schema, input, policy)?);
                }
            }
        } else if key == "oneOf" && count != 1 {
            self.error(into, key, None, || {
                plain(format!(
                    "the instance matches {count} oneOf subschemas, exactly one is allowed"
                ))
            });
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
                        out.merge(self.at(
                            At::new(key).suffix(Token::Name(member)),
                            s,
                            input,
                            policy,
                        )?);
                    }
                }
            }
        }
        let props = schema.get("properties").and_then(Value::as_object);
        let additional = schema.get("additionalProperties");
        let patterns = members(schema, "patternProperties").collect::<Vec<_>>();
        for (i, (key, value)) in obj.iter().enumerate() {
            let mut covered = false;
            if let Some(s) = props.and_then(|m| m.get(key)) {
                covered = true;
                out.child(
                    self.at(
                        At::new("properties")
                            .suffix(Token::Name(key))
                            .member(Token::Name(key)),
                        s,
                        value,
                        policy,
                    )?,
                );
            }
            for &(p, s) in &patterns {
                if self.index.matches(p, key) {
                    covered = true;
                    out.child(
                        self.at(
                            At::new("patternProperties")
                                .suffix(Token::Name(p))
                                .member(Token::Name(key)),
                            s,
                            value,
                            policy,
                        )?,
                    );
                }
            }
            if !covered && let Some(s) = additional {
                if s == &Value::Bool(false) {
                    self.error(out, "additionalProperties", None, || {
                        let text = format!("additional property {} is not allowed", quoted(key));
                        (text, Params::AdditionalProperty(key.as_str().into()))
                    });
                } else {
                    out.child(self.at(
                        At::new("additionalProperties").member(Token::Name(key)),
                        s,
                        value,
                        policy,
                    )?);
                }
                covered = true;
            }
            if covered && self.index.annotate() {
                out.seen.insert(i);
            }
        }
        if policy.draft >= 6
            && let Some(s) = schema.get("propertyNames")
        {
            for key in obj.keys() {
                out.child(self.at(
                    At::new("propertyNames").member(Token::Name(key)),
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
                out.child(
                    self.at(
                        At::new("prefixItems")
                            .suffix(Token::Index(i))
                            .member(Token::Index(i)),
                        s,
                        value,
                        policy,
                    )?,
                );
            } else if let Some(s) = items {
                out.child(self.at(At::new("items").member(Token::Index(i)), s, value, policy)?);
            } else {
                break;
            }
            if self.index.annotate() {
                out.seen.insert(i);
            }
        }
        if policy.draft >= 6
            && let Some(s) = schema.get("contains")
        {
            self.contains(out, schema, s, input, policy)?;
        }
        Ok(())
    }

    fn contains(
        &mut self,
        out: &mut Outcome,
        schema: &Value,
        s: &Value,
        input: &[Value],
        policy: Policy,
    ) -> Result<(), Problem> {
        let mut hits = 0;
        for (i, value) in input.iter().enumerate() {
            if self
                .test(
                    At::new("contains").member(Token::Index(i)),
                    s,
                    value,
                    policy,
                )?
                .ok()
            {
                hits += 1;
                if self.index.annotate() {
                    out.seen.insert(i);
                }
            }
        }
        let mut min = 1;
        if policy.validation && policy.draft >= 19 {
            min = schema.get("minContains").and_then(bound).unwrap_or(1);
        }
        if hits < min {
            self.error(out, "contains", None, || {
                plain(format!(
                    "only {hits} of {} items match contains, at least {min} must",
                    input.len()
                ))
            });
        }
        if policy.validation
            && policy.draft >= 19
            && let Some(max) = schema.get("maxContains").and_then(bound)
            && hits > max
        {
            self.error(out, "maxContains", None, || {
                plain(format!("{hits} items match contains, at most {max} may"))
            });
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
            for (i, (key, value)) in obj.iter().enumerate() {
                if out.seen.insert(i) {
                    out.child(self.at(
                        At::new("unevaluatedProperties").member(Token::Name(key)),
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
                        At::new("unevaluatedItems").member(Token::Index(i)),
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
            let suffix = property.filter(|_| key == "dependencies");
            self.error(out, key, suffix, || {
                let text = if let Some(p) = property {
                    format!("property {} requires {}", quoted(p), quoted(missing))
                } else {
                    format!("missing required property {}", quoted(missing))
                };
                (text, Params::MissingProperty(missing.into()))
            });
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
                self.error(out, "type", None, || {
                    let want = if let Some(a) = t.as_array() {
                        a.iter()
                            .filter_map(Value::as_str)
                            .collect::<Vec<_>>()
                            .join(" or ")
                    } else {
                        t.as_str().unwrap_or_default().to_owned()
                    };
                    let text = format!("expected {want}, got {actual}");
                    (text, Params::Type(t.clone().into()))
                });
            }
        }
        if let Some(a) = schema.get("enum").and_then(Value::as_array)
            && !a.iter().any(|v| number::equal(v, input))
        {
            self.error(out, "enum", None, || {
                let text = "the instance is not one of the enumerated values";
                (text.to_owned(), Params::AllowedValues(a.as_slice().into()))
            });
        }
        if draft >= 6
            && let Some(v) = schema.get("const")
            && !number::equal(v, input)
        {
            self.error(out, "const", None, || {
                let text = format!("the instance is not the constant {v}");
                (text, Params::AllowedValue(v.clone().into()))
            });
        }
        match input {
            Value::Number(n) => self.bounds(out, schema, n, draft),
            Value::String(s) => self.text(out, schema, s),
            Value::Array(a) => self.list(out, schema, a),
            Value::Object(o) => self.fields(out, schema, o, draft),
            Value::Null | Value::Bool(_) => {}
        }
    }

    fn bounds(&mut self, out: &mut Outcome, schema: &Value, n: &Number, draft: u8) {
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
                self.error(out, key, None, || {
                    let text = format!("{} {desc} {}", number::wording(n), number::wording(t));
                    (text, Params::Limit(Value::Number(t.clone()).into()))
                });
            }
        }
    }

    fn text(&mut self, out: &mut Outcome, schema: &Value, s: &str) {
        self.length(out, schema, Length::String, s.chars().count());
        if let Some(p) = schema.get("pattern").and_then(Value::as_str)
            && !self.index.matches(p, s)
        {
            self.error(out, "pattern", None, || {
                let text = format!("the string does not match the pattern {}", quoted(p));
                (text, Params::Pattern(p.into()))
            });
        }
    }

    fn list(&mut self, out: &mut Outcome, schema: &Value, a: &[Value]) {
        self.length(out, schema, Length::Array, a.len());
        if schema.get("uniqueItems").and_then(Value::as_bool) == Some(true) {
            'outer: for (i, v) in a.iter().enumerate() {
                if let Some(j) = a[..i].iter().position(|u| number::equal(v, u)) {
                    self.error(out, "uniqueItems", None, || {
                        plain(format!("items {i} and {j} are duplicates"))
                    });
                    break 'outer;
                }
            }
        }
    }

    fn fields(&mut self, out: &mut Outcome, schema: &Value, o: &Map<String, Value>, draft: u8) {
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
                self.error(out, key, None, || {
                    let text = format!("the {noun} {count} {unit}, the {how} is {limit}");
                    (text, Params::Limit(limit.clone().into()))
                });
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
    s.get(key).and_then(Value::as_object).into_iter().flatten()
}

pub(crate) fn quoted(text: &str) -> String {
    Value::String(text.to_owned()).to_string()
}

/// The text of an error without parameters.
fn plain(text: impl Into<String>) -> (String, Params) {
    (text.into(), Params::None)
}

/// One step of a path.
#[derive(Clone, Copy)]
enum Token<'a> {
    Name(&'a str),
    Index(usize),
}

impl Token<'_> {
    fn push(self, path: &mut String) {
        match self {
            Self::Name(name) => uri::push(path, name),
            Self::Index(index) => {
                use std::fmt::Write as _;
                write!(path, "/{index}").ok();
            }
        }
    }
}

struct At<'a> {
    key: &'static str,
    suffix: Option<Token<'a>>,
    member: Option<Token<'a>>,
}
impl<'a> At<'a> {
    fn new(key: &'static str) -> Self {
        Self {
            key,
            suffix: None,
            member: None,
        }
    }
    fn suffix(mut self, token: Token<'a>) -> Self {
        self.suffix = Some(token);
        self
    }
    fn member(mut self, token: Token<'a>) -> Self {
        self.member = Some(token);
        self
    }
}

enum Length {
    String,
    Array,
    Object,
}
