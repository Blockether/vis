//! Shared guest contract frames. The Babashka protocol is not the Python ABI.

use crate::{CallId, FrameId, Namespace};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::collections::BTreeMap;

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Request {
    pub id: FrameId,
    pub session: Namespace,
    #[serde(flatten)]
    pub op: Op,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(tag = "op", rename_all = "snake_case", deny_unknown_fields)]
pub enum Op {
    InstallRuntime {
        code: Null,
    },
    InstallSdk {
        code: Source,
    },
    BindTools {
        code: BindingDelta,
    },
    BindData {
        code: BindingData,
    },
    Capture {
        code: Null,
    },
    Restore {
        code: Checkpoint,
    },
    RunBlock {
        code: String,
        call: CallId,
        context: BlockContext,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        stream_stdout: Option<bool>,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Serialize)]
pub struct Null;

impl<'de> Deserialize<'de> for Null {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        if Value::deserialize(d)?.is_null() {
            Ok(Self)
        } else {
            Err(serde::de::Error::custom("expected null"))
        }
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Source {
    pub source: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct BindingData {
    pub name: String,
    pub value: Value,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct BindingDelta {
    pub tools: Vec<BindingRow>,
    pub remove: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct BindingRow {
    pub id: String,
    pub name: String,
    pub local: bool,
    pub body: Option<String>,
    pub doc: Option<String>,
    pub contract: Value,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub prefix: Option<[String; 3]>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub keywords: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub keyword_result: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub keyword_items: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub symbol_items: Option<bool>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Context {
    pub session: Value,
    pub roots: BTreeMap<String, String>,
    pub typed_handles: bool,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(untagged)]
pub enum BlockContext {
    WithBindings {
        #[serde(rename = "__vis_bind__")]
        bindings: BindingDelta,
        value: Context,
    },
    Plain(Context),
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Checkpoint {
    pub source: String,
    pub values: Map<String, Value>,
}

#[derive(Clone, Copy, Debug, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Definition {
    Helper,
    Value,
}

#[derive(Clone, Copy, Debug, PartialEq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Omission {
    NotSerializable,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Capture {
    #[serde(flatten)]
    pub checkpoint: Checkpoint,
    pub inventory: BTreeMap<String, Definition>,
    pub omissions: BTreeMap<String, Omission>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct BlockReply {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub stdout: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error: Option<Message>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct Message {
    pub message: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(tag = "op", rename_all = "snake_case")]
pub enum Callback<T> {
    HostCall {
        id: FrameId,
        session: Namespace,
        call: CallId,
        tool: String,
        payload: T,
    },
}

pub type CallbackV2 = Callback<String>;

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
#[serde(tag = "event", rename_all = "snake_case")]
pub enum Event {
    BlockStdout {
        session: Namespace,
        call: CallId,
        data: String,
    },
}
