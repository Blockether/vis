//! Prints one enum with the payload of each session event, from `session_event_type`.
use serde_json::{Map, Value};

use super::{
    model::{At, Documents, GATEWAY, Result, title},
    types::{Form, Item, plain},
};

/// The module of the events in `vis-contract`.
const MODULE: &str = "event";
const KINDS: &str = "/$defs/session_event_type/oneOf";

struct Event {
    variant: String,
    /// The type of the payload, as the module of the events names it.
    payload: String,
    /// How to read the turn that the payload names.
    turn: Option<&'static str>,
    is_turn_stream: bool,
    is_terminal: bool,
}

/// Add the enum to the module of the events.
pub(super) fn add(
    documents: &Documents,
    items: &[Item],
    files: &mut [(String, String)],
) -> Result<()> {
    let name = format!("{MODULE}_gen.rs");
    let Some((_, source)) = files.iter_mut().find(|(file, _)| *file == name) else {
        return Ok(());
    };
    source.push_str(&print(&read(documents, items)?));
    Ok(())
}

/// One row of `session_event_type`.
pub(super) struct Row<'a> {
    pub at: At,
    /// The word of the event on the wire.
    pub wire: &'a str,
    pub payload: At,
    pub schema: &'a Map<String, Value>,
}

pub(super) fn rows(documents: &Documents) -> Result<Vec<Row<'_>>> {
    let kinds = At::new(GATEWAY, KINDS);
    let count = documents.value(&kinds)?.as_array().map_or(0, Vec::len);
    let mut rows = Vec::with_capacity(count);
    for index in 0..count {
        let at = kinds.child(&index.to_string());
        let schema = documents.object(&at)?;
        let text = |key: &str| schema.get(key).and_then(Value::as_str);
        let (Some(wire), Some(payload)) = (text("const"), text("x-vis-payload")) else {
            return at.refuse("an event needs a word and a payload");
        };
        let payload = documents.resolved(&At::new(GATEWAY, "/$defs").child(payload))?;
        rows.push(Row {
            at,
            wire,
            payload,
            schema,
        });
    }
    Ok(rows)
}

fn read(documents: &Documents, items: &[Item]) -> Result<Vec<Event>> {
    let rows = rows(documents)?;
    let mut events = Vec::with_capacity(rows.len());
    for Row {
        at,
        wire,
        payload,
        schema,
    } in rows
    {
        let flag = |key: &str| schema.get(key) == Some(&Value::Bool(true));
        let Some(item) = items.iter().find(|item| item.place == payload) else {
            return at.refuse(format_args!("name the shape {payload} in the list"));
        };
        events.push(Event {
            variant: title(&plain(wire)),
            payload: if item.module == MODULE {
                item.name.clone()
            } else {
                format!("crate::{}::{}", item.module, item.name)
            },
            turn: turn(item),
            is_turn_stream: flag("x-vis-turn-stream"),
            is_terminal: flag("x-vis-turn-terminal"),
        });
    }
    Ok(events)
}

fn turn(item: &Item) -> Option<&'static str> {
    let Form::Structure { fields, .. } = &item.form else {
        return None;
    };
    let turn = fields.iter().find(|field| field.name == "turn_id")?;
    Some(if turn.is_required() && !turn.is_nullable {
        "Some(&event.turn_id)"
    } else {
        "event.turn_id.as_ref()"
    })
}

/// The longest line of `rustfmt`.
const LINE: usize = 100;
/// The payloads that would make each event much larger. The enum holds them in a box.
const LARGE: &[&str] = &[
    "BlockUpdated",
    "SessionAttached",
    "SessionDetail",
    "StepUpdated",
    "TurnProgress",
    "TurnStarted",
    "ViewClosed",
    "ViewOpened",
];

fn print(events: &[Event]) -> String {
    let mut out = String::from(
        "\n/// What a session event carries. The envelope of the stream has its kind.\n\
         #[derive(Clone, Debug, PartialEq, serde::Serialize)]\n\
         #[serde(untagged)]\n\
         pub enum Payload {\n",
    );
    out.extend(events.iter().map(
        |Event {
             variant, payload, ..
         }| {
            if LARGE.contains(&payload.as_str()) {
                format!("    {variant}(Box<{payload}>),\n")
            } else {
                format!("    {variant}({payload}),\n")
            }
        },
    ));
    out.push_str("}\n\nimpl Payload {\n    #[must_use]\n    pub const fn kind(&self) -> Kind {\n");
    out.push_str("        match self {\n");
    out.extend(events.iter().map(|Event { variant, .. }| {
        format!("            Self::{variant}(_) => Kind::{variant},\n")
    }));
    out.push_str(
        "        }\n    }\n\n    /// The payload of an event of this kind. `frame` may have its envelope \
         too.\n    ///\n    /// # Errors\n    /// The payload does not fit the contract.\n    #[expect(clippy::too_many_lines, reason = \"One line for each event\")]\n    pub fn \
         read(kind: Kind, frame: &serde_json::Value) -> serde_json::Result<Self> {\n        use \
         serde::Deserialize;\n        Ok(match kind {\n",
    );
    out.extend(events.iter().map(|Event { variant, .. }| {
        let read = format!("Self::{variant}(Deserialize::deserialize(frame)?)");
        let line = format!("            Kind::{variant} => {read},\n");
        // The line ends with a line break.
        if line.len() <= LINE + 1 {
            line
        } else {
            format!("            Kind::{variant} => {{\n                {read}\n            }}\n")
        }
    }));
    out.push_str("        })\n    }\n\n");
    out.push_str(&turns(events));
    out.push_str("}\n\nimpl Kind {\n");
    out.push_str(
        "    /// Part of a running turn. A client can lose it and read the turn instead.\n",
    );
    out.push_str(&test("is_turn_stream", events, |event| {
        event.is_turn_stream
    }));
    out.push_str("\n    /// The end of a turn.\n");
    out.push_str(&test("is_terminal", events, |event| event.is_terminal));
    out.push_str("}\n");
    out
}

/// The turn that an event names.
fn turns(events: &[Event]) -> String {
    let mut arms: Vec<(&str, &str, Vec<String>)> = Vec::new();
    for event in events {
        let (payload, read, bound) = event.turn.map_or(("", "None", "_"), |read| {
            (event.payload.as_str(), read, "event")
        });
        let pattern = format!("Self::{}({bound})", event.variant);
        match arms.iter_mut().find(|(held, ..)| *held == payload) {
            Some((.., patterns)) => patterns.push(pattern),
            None => arms.push((payload, read, vec![pattern])),
        }
    }
    let mut out = String::from(
        "    /// The turn that the event names.\n    #[must_use]\n    pub const fn turn_id(&self) \
         -> Option<&crate::ids::TurnId> {\n        match self {\n",
    );
    for (_, read, patterns) in arms {
        let line = format!("            {} => {read},\n", patterns.join(" | "));
        if line.len() <= LINE + 1 {
            out.push_str(&line);
        } else {
            let patterns = patterns.join("\n            | ");
            out.push_str(&format!("            {patterns} => {read},\n"));
        }
    }
    out.push_str("        }\n    }\n");
    out
}

/// A function that is true for the events that `has` picks.
fn test(name: &str, events: &[Event], has: impl Fn(&Event) -> bool) -> String {
    const WIDTH: usize = 88;
    let picked = events.iter().filter(|event| has(event));
    let words: Vec<_> = picked
        .map(|event| format!("Self::{}", event.variant))
        .collect();
    let line = words.join(" | ");
    let words = if line.len() <= WIDTH {
        line
    } else {
        words.join("\n                | ")
    };
    format!(
        "    #[must_use]\n    pub const fn {name}(self) -> bool {{\n        matches!(\n            \
         self,\n            {words}\n        )\n    }}\n",
    )
}
