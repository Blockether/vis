//! Generate a declaration on the developer's machine, never at install time.

use schemars::{JsonSchema, generate::SchemaSettings};
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::{Map, Value};
use std::{
    collections::{BTreeMap, BTreeSet},
    ffi::OsStr,
    fs,
    path::Path,
};

use crate::{Error, Extension, Result};
use vis_contract::foreign;

/// The argument schema used by manifest generation. Derive `ExtensionArgs` on a
/// named struct; nested field types implement `schemars::JsonSchema`.
pub trait ExtensionArgs {
    fn schema() -> Value;
}

#[doc(hidden)]
pub fn schema<T: JsonSchema>() -> Value {
    settings()
        .for_deserialize()
        .into_generator()
        .into_root_schema_for::<T>()
        .to_value()
}

fn settings() -> SchemaSettings {
    SchemaSettings::draft2020_12().with(|settings| {
        settings.inline_subschemas = true;
    })
}

#[doc(hidden)]
pub fn tool_declaration<A: ExtensionArgs, T: JsonSchema>(id: &str, doc: &str) -> Result<Value> {
    let mut result = SchemaSettings::draft2020_12()
        .with(|settings| settings.meta_schema = None)
        .for_serialize()
        .into_generator()
        .into_root_schema_for::<T>();
    result.remove("title");
    let arguments = Arguments::deserialize(A::schema())
        .map_err(|error| Error::Declaration(format!("Check the arguments of {id}: {error}")))?;
    let is_object = arguments.kind == Some(JsonTypes::One(JsonType::Object));
    if arguments.properties.is_none() && !is_object {
        return Err(Error::Declaration(format!(
            "Use object arguments for {id}."
        )));
    }
    let required = &arguments.required;
    let fields = arguments.properties.unwrap_or_default().into_iter();
    let parameters = fields.map(|(name, field)| {
        let is_required = required.contains(&name);
        parameter(name, field, is_required)
    });
    crate::encode_result(ToolRow {
        id,
        doc,
        parameters: parameters.collect::<Result<_>>()?,
        result: result.to_value(),
    })
}

/// A tool of a declaration.
#[derive(Serialize)]
struct ToolRow<'a> {
    id: &'a str,
    doc: &'a str,
    parameters: Vec<Parameter>,
    result: Value,
}

/// An argument of a tool. The last three come from its JSON Schema as they are.
#[derive(Serialize)]
struct Parameter {
    name: String,
    required: bool,
    #[serde(rename = "type")]
    kind: JsonTypes,
    #[serde(skip_serializing_if = "Option::is_none")]
    doc: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    aliases: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    default: Option<Value>,
}

/// The types of JSON Schema, in the order of a declaration.
#[derive(Clone, Copy, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(rename_all = "lowercase")]
enum JsonType {
    Array,
    Boolean,
    Integer,
    Null,
    Number,
    Object,
    String,
}

impl JsonType {
    const ALL: [Self; 7] = [
        Self::Array,
        Self::Boolean,
        Self::Integer,
        Self::Null,
        Self::Number,
        Self::Object,
        Self::String,
    ];
}

/// One JSON type, or a list of them.
#[derive(Deserialize, Eq, PartialEq, Serialize)]
#[serde(untagged)]
enum JsonTypes {
    One(JsonType),
    Many(BTreeSet<JsonType>),
}

/// The JSON Schema of all arguments of a tool.
#[derive(Deserialize)]
struct Arguments {
    #[serde(rename = "type")]
    kind: Option<JsonTypes>,
    properties: Option<BTreeMap<String, Schema>>,
    #[serde(default)]
    required: BTreeSet<String>,
}

/// The JSON Schema of one argument. `true` allows each value.
#[derive(Deserialize)]
#[serde(untagged)]
enum Schema {
    Always(bool),
    Fields(Box<Field>),
}

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Field {
    #[serde(rename = "type")]
    kind: Option<JsonTypes>,
    any_of: Option<Vec<Schema>>,
    one_of: Option<Vec<Schema>>,
    description: Option<String>,
    #[serde(rename = "x-vis-aliases")]
    aliases: Option<Vec<String>>,
    /// The default can be null.
    #[serde(deserialize_with = "foreign::given")]
    default: Option<Value>,
    /// The words that restrict the values in another way.
    #[serde(flatten)]
    rest: Map<String, Value>,
}

impl Schema {
    fn types(&self, types: &mut BTreeSet<JsonType>) {
        let field = match self {
            Self::Always(true) => return types.extend(JsonType::ALL),
            Self::Always(false) => return,
            Self::Fields(field) => field,
        };
        match (&field.kind, field.any_of.as_ref().or(field.one_of.as_ref())) {
            (Some(JsonTypes::One(kind)), _) => types.extend([*kind]),
            (Some(JsonTypes::Many(kinds)), _) => types.extend(kinds),
            (None, Some(choices)) => choices.iter().for_each(|choice| choice.types(types)),
            (None, None) if field.rest.is_empty() => types.extend(JsonType::ALL),
            (None, None) => {}
        }
    }
}

fn parameter(name: String, schema: Schema, required: bool) -> Result<Parameter> {
    if let Some(problem) = vis_contract::naming::duration_parameter(&name) {
        return Err(Error::Declaration(problem));
    }
    let mut types = BTreeSet::new();
    schema.types(&mut types);
    let kind = match types.first() {
        None => {
            return Err(Error::Declaration(format!(
                "Cannot lower parameter {name} to JSON types."
            )));
        }
        Some(kind) if types.len() == 1 => JsonTypes::One(*kind),
        Some(_) => JsonTypes::Many(types),
    };
    let field = match schema {
        Schema::Always(_) => Box::default(),
        Schema::Fields(field) => field,
    };
    Ok(Parameter {
        name,
        required,
        kind,
        doc: field.description,
        aliases: field.aliases,
        default: field.default.filter(|_| !required),
    })
}

/// The metadata of a package, as its author gives it. `others` has the keys without a use here.
#[derive(Deserialize)]
struct Metadata {
    tools: Option<IgnoredAny>,
    groups: Option<IgnoredAny>,
    prompt: Option<String>,
    context: Option<ContextRow>,
    #[serde(rename = "$defs", default)]
    definitions: Map<String, Value>,
    #[serde(flatten)]
    others: Map<String, Value>,
}

/// The manifest of a package: its metadata and what the SDK adds.
#[derive(Serialize)]
struct Manifest {
    tools: Vec<DeclaredTool>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    groups: Vec<GroupRow>,
    #[serde(rename = "$defs", skip_serializing_if = "Map::is_empty")]
    definitions: Map<String, Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    prompt: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    context: Option<ContextRow>,
    #[serde(flatten)]
    others: Map<String, Value>,
}

/// A tool as [`crate::Tool::declaration`] gives it. Only its result changes here.
#[derive(Deserialize, Serialize)]
struct DeclaredTool {
    result: Value,
    #[serde(flatten)]
    others: Map<String, Value>,
}

#[derive(Serialize)]
struct GroupRow {
    namespace: &'static str,
    methods: Vec<DeclaredTool>,
}

/// The callback that answers the context of a turn.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct ContextRow {
    handler: String,
}

/// Merge tool rows, the prompt and the context callback into caller-supplied
/// package metadata. Implementation selection belongs to the package contract.
pub fn declaration(extension: &Extension, metadata: Value) -> Result<Value> {
    extension.validate()?;
    let metadata = Metadata::deserialize(metadata)
        .map_err(|error| Error::Declaration(format!("Check the manifest metadata: {error}")))?;
    if metadata.tools.is_some()
        || metadata.groups.is_some()
        || (extension.prompt.is_some() && metadata.prompt.is_some())
        || (extension.context.is_some() && metadata.context.is_some())
    {
        return Err(Error::Declaration(
            "The SDK supplies tools, the prompt and the context callback.".into(),
        ));
    }
    let mut definitions = metadata.definitions;
    let (tools, groups) = tool_rows(extension, &mut definitions)?;
    if definitions.len() > 128 {
        return Err(Error::Declaration(
            "Use no more than 128 result definitions.".into(),
        ));
    }
    let prompt = extension.prompt.clone().or(metadata.prompt);
    if prompt.is_none() && !extension.tools.is_empty() {
        return Err(Error::Declaration(
            "An extension with tools needs a prompt.".into(),
        ));
    }
    let context = extension.context.is_some().then(|| ContextRow {
        handler: "context".into(),
    });
    let mut manifest = crate::encode_result(Manifest {
        tools,
        groups,
        definitions,
        prompt,
        context: context.or(metadata.context),
        others: metadata.others,
    })?;
    manifest.sort_all_objects();
    Ok(manifest)
}

/// The tools without and with a namespace. The definitions of their results move to the package.
fn tool_rows(
    extension: &Extension,
    definitions: &mut Map<String, Value>,
) -> Result<(Vec<DeclaredTool>, Vec<GroupRow>)> {
    let mut tools = Vec::new();
    let mut groups = BTreeMap::<_, Vec<_>>::new();
    for (index, tool) in extension.tools.values().enumerate() {
        let mut row = DeclaredTool::deserialize(tool.declaration()?).map_err(|error| {
            Error::Declaration(format!("Check the tool {}: {error}", tool.id()))
        })?;
        row.result = collect_definitions(index, row.result, definitions)?;
        if let Some(namespace) = tool.namespace() {
            groups.entry(namespace).or_default().push(row);
        } else {
            tools.push(row);
        }
    }
    let groups = groups
        .into_iter()
        .map(|(namespace, methods)| GroupRow { namespace, methods })
        .collect();
    Ok((tools, groups))
}

/// The JSON Schema of a result, apart from its own definitions.
#[derive(Deserialize)]
struct ResultSchema {
    #[serde(rename = "$defs", default)]
    definitions: BTreeMap<String, Value>,
    #[serde(flatten)]
    schema: Map<String, Value>,
}

// A result is embedded in an extension document, so its local definitions become
// package definitions. Use short per-tool keys to avoid name collisions.
fn collect_definitions(
    index: usize,
    result: Value,
    definitions: &mut Map<String, Value>,
) -> Result<Value> {
    // `true` allows each result.
    if !result.is_object() {
        return Ok(result);
    }
    let result = ResultSchema::deserialize(result)
        .map_err(|error| Error::Declaration(format!("Check a result schema: {error}")))?;
    let names: BTreeMap<_, _> = result
        .definitions
        .keys()
        .enumerate()
        .map(|(item, key)| {
            let pointer = key.replace('~', "~0").replace('/', "~1");
            (pointer, format!("sdk_{index}_{item}"))
        })
        .collect();
    for (item, mut schema) in result.definitions.into_values().enumerate() {
        relocate_refs(&mut schema, &names);
        let name = format!("sdk_{index}_{item}");
        if definitions.insert(name, schema).is_some() {
            return Err(Error::Declaration(
                "Result definition name collides with SDK output.".into(),
            ));
        }
    }
    let mut schema = Value::Object(result.schema);
    relocate_refs(&mut schema, &names);
    Ok(schema)
}

// A schema can hold a reference at any depth, so this walks the JSON itself.
fn relocate_refs(value: &mut Value, names: &BTreeMap<String, String>) {
    match value {
        Value::Object(row) => {
            if let Some(reference) = row.get_mut("$ref")
                && let Some(local) = reference
                    .as_str()
                    .and_then(|text| text.strip_prefix("#/$defs/"))
            {
                let (name, tail) = local.split_at(local.find('/').unwrap_or(local.len()));
                if let Some(key) = names.get(name) {
                    *reference = format!("#/$defs/{key}{tail}").into();
                }
            }
            for child in row.values_mut() {
                relocate_refs(child, names);
            }
        }
        Value::Array(rows) => rows
            .iter_mut()
            .for_each(|child| relocate_refs(child, names)),
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => (),
    }
}

/// Handle `manifest [--check]`. Return false if the first argument is not
/// `manifest`. Compare exact bytes in check mode; never rewrite them.
pub fn command(extension: &Extension, metadata: Value, path: impl AsRef<Path>) -> Result<bool> {
    let mut args = std::env::args_os().skip(1);
    if args.next().as_deref() != Some(OsStr::new("manifest")) {
        return Ok(false);
    }
    let check = match (args.next(), args.next()) {
        (None, None) => false,
        (Some(flag), None) if flag == "--check" => true,
        _ => return Err(Error::Declaration("Use manifest [--check].".into())),
    };
    emit(extension, metadata, path, check)?;
    Ok(true)
}

pub fn emit(
    extension: &Extension,
    metadata: Value,
    path: impl AsRef<Path>,
    check: bool,
) -> Result<()> {
    let mut content = serde_json::to_vec_pretty(&declaration(extension, metadata)?)
        .map_err(|_| Error::InvalidResult)?;
    content.push(b'\n');
    if !check {
        fs::write(path, content)?;
    } else if fs::read(path)? != content {
        return Err(Error::Declaration(
            "The manifest differs. Run the manifest command to update it.".into(),
        ));
    }
    Ok(())
}
