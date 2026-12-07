//! Static declarations of the guest verbs and their docs.
//! Language SDK builders and installed extensions add their own rows.

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Place {
    Host,
    Internal,
    Local,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Argument {
    pub name: &'static str,
    pub schema: &'static str,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Verb {
    pub name: &'static str,
    pub dispatch: &'static str,
    pub place: Place,
    pub required: &'static [Argument],
    pub optional: &'static [Argument],
    pub rest: Option<Argument>,
    pub result: &'static str,
    pub window_default: Option<u32>,
}

macro_rules! verb {
    ($name:literal $place:ident [$($req:literal : $req_ty:literal),*]
        [$($opt:literal : $opt_ty:literal),*] -> $result:literal $(@ $dispatch:literal)?) => {
        Verb {
            name: $name, dispatch: verb!(@id $name $($dispatch)?), place: Place::$place,
            required: &[$(Argument { name: $req, schema: $req_ty }),*],
            optional: &[$(Argument { name: $opt, schema: $opt_ty }),*],
            result: $result, rest: None, window_default: None,
        }
    };
    (@id $name:literal $dispatch:literal) => { $dispatch };
    (@id $name:literal) => { $name };
}

pub const VERBS: &[Verb] = &[
    verb!("guest_media" Internal ["rule": "object", "request": "object"] [] -> "object"),
    verb!("__vis_page_call__" Internal ["request": "runtime.json#/$defs/page_next | page_all_request | page_pages_request"] [] -> "runtime.json#/$defs/guest_value"),
    verb!("tools" Host [] [] -> "string[]"),
    verb!("apropos" Host [] ["pattern": "string"] -> "string"),
    verb!("doc" Host [] ["target": "string"] -> "string"),
    verb!("contract" Host ["target": "string"] [] -> "symbol.json#/$defs/callable"),
    verb!("show" Host ["path": "string"] ["start": "positive_integer", "end": "positive_integer", "limit": "positive_integer"] -> "runtime.json#/$defs/page_envelope"),
    verb!("edit" Host ["path": "string", "old": "string | [string, string][]"] ["new": "string"] -> "string"),
    Verb {
        rest: Some(Argument {
            name: "thunk",
            schema: "callable",
        }),
        ..verb!("gather" Local [] [] -> "array")
    },
    verb!("next_page" Local ["page": "runtime.json#/$defs/page_envelope"] [] -> "runtime.json#/$defs/page_envelope | null"),
    verb!("pages" Local ["page": "runtime.json#/$defs/page_envelope"] ["max_pages": "positive_integer | null"] -> "runtime.json#/$defs/page_pages_result"),
    verb!("all" Local ["page": "runtime.json#/$defs/page_envelope"] ["max_pages": "positive_integer | null"] -> "string"),
    verb!("defs" Local [] ["target": "string"] -> "any"),
    verb!("ls" Host [] ["paths": "string | array", "options": "object"] -> "runtime.json#/$defs/page_envelope | string[]"),
    Verb {
        window_default: Some(10),
        ..verb!("grep" Host ["spec": "object"] [] -> "runtime.json#/$defs/page_envelope")
    },
    verb!("snapshot" Host ["handle": "runtime.json#/$defs/task_reference"] [] -> "object"),
    verb!("cancel" Host ["handle": "runtime.json#/$defs/task_reference"] [] -> "object"),
    verb!("send" Host ["handle": "runtime.json#/$defs/task_reference", "options": "object"] [] -> "shell-result.json#/$defs/shell_result"),
    verb!("logs" Host ["handle": "runtime.json#/$defs/task_reference"] ["options": "object"] -> "runtime.json#/$defs/page_envelope"),
    verb!("wait" Host ["handle": "runtime.json#/$defs/task_reference"] ["millis": "nonnegative_integer"] -> "object"),
    verb!("result" Host ["handle": "runtime.json#/$defs/task_reference"] ["millis": "nonnegative_integer"] -> "runtime.json#/$defs/guest_value"),
    verb!("wait_first" Local ["handles": "array"] ["millis": "nonnegative_integer"] -> "object"),
    verb!("attach" Host ["source": "any"] ["options": "object"] -> "object"),
    verb!("attachments" Host [] ["filename": "string"] -> "object[]"),
    verb!("attachment" Host ["target": "string | object"] ["version": "positive_integer | string"] -> "object"),
    verb!("read_attachment" Host ["target": "string | object"] ["version": "positive_integer | string"] -> "runtime.json#/$defs/bytes_envelope"),
    verb!("show_attachment" Host ["target": "string | object"] ["version": "positive_integer | string"] -> "object"),
    verb!("mcp_bind" Host ["server": "string"] [] -> "runtime.json#/$defs/bind_envelope"),
    verb!("mcp_call" Host ["server": "string", "tool": "string"] ["args": "object"] -> "runtime.json#/$defs/host_task_envelope"),
    verb!("mcp_prompts" Host ["server": "string"] ["options": "object"] -> "runtime.json#/$defs/host_task_envelope"),
    verb!("mcp_prompt" Host ["server": "string", "prompt": "string"] ["args": "object"] -> "runtime.json#/$defs/host_task_envelope"),
    verb!("ui.state" Host ["app": "object"] [] -> "object" @"__vis_ui_state__"),
    verb!("ui.events" Host ["app": "object"] ["options": "object"] -> "object" @"__vis_ui_events__"),
    verb!("ui.changed" Host ["app": "object"] ["options": "object"] -> "runtime.json#/$defs/host_task_envelope" @"__vis_ui_changed__"),
    verb!("ui.patch" Host ["app": "object", "patch": "array"] [] -> "object" @"__vis_ui_patch__"),
    verb!("ui.close" Host ["app": "object"] ["ending": "object"] -> "object" @"__vis_ui_close__"),
    verb!("vis.ui.node" Local ["type": "string", "id": "string"] ["options": "object"] -> "object"),
    verb!("vis.ui.limit.bound" Local ["node_type": "string", "field": "string"] [] -> "any"),
    verb!("vis.ui.limit.fit" Local ["items": "array", "node_type": "string", "field": "string"] [] -> "object"),
];

pub fn lookup(name: &str) -> Option<&'static Verb> {
    VERBS
        .iter()
        .find(|row| row.name == name || row.dispatch == name)
}
