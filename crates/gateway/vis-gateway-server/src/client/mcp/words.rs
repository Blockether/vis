//! Parse MCP options before `--`. Pass the words after `--` unchanged.
use crate::argument;
use serde::Serialize;
use serde_json::{Map, Value, json};
use std::{collections::BTreeMap, io};
use vis_contract::gateway::McpTransportKind;

/// A server that the gateway starts.
#[derive(Serialize)]
struct Stdio<'a> {
    transport: McpTransportKind,
    command: &'a str,
    #[serde(skip_serializing_if = "<[_]>::is_empty")]
    args: &'a [&'a str],
    #[serde(skip_serializing_if = "Map::is_empty")]
    env: Map<String, Value>,
}

/// A server at a URL.
#[derive(Serialize)]
struct Remote<'a> {
    transport: McpTransportKind,
    url: &'a str,
    #[serde(skip_serializing_if = "Map::is_empty")]
    headers: Map<String, Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    auth: Option<Client<'a>>,
}

/// The OAuth client of a server at a URL.
#[derive(Serialize)]
struct Client<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    client_id: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    callback_port: Option<u16>,
}

#[derive(Default)]
pub(super) struct Words<'a> {
    values: BTreeMap<&'a str, Vec<&'a str>>,
    pub(crate) positional: Vec<&'a str>,
}

impl<'a> Words<'a> {
    pub(super) fn parse(raw: &'a [String], allowed: &[&str]) -> io::Result<Self> {
        let mut words = raw.iter().map(String::as_str).peekable();
        let mut out = Self::default();
        while let Some(word) = words.next() {
            if word == "--" {
                out.positional.extend(words);
                break;
            }
            if !word.starts_with('-') || word == "-" {
                out.positional.push(word);
                continue;
            }
            let (spelling, inline) = if word.starts_with("--") {
                word.split_once('=')
                    .map_or((word, None), |(key, value)| (key, Some(value)))
            } else {
                (word, None)
            };
            let key = match spelling {
                "-s" => "scope",
                "-t" => "transport",
                "-e" => "env",
                "-H" => "header",
                _ => spelling.strip_prefix("--").unwrap_or(""),
            };
            if !allowed.contains(&key) {
                return Err(argument(&format!(
                    "Unknown option '{spelling}'. Put the server command and its arguments after --, for example: vis-agent mcp add NAME -- npx -y PACKAGE"
                )));
            }
            if key == "client-secret" {
                return Err(argument(
                    "Use the gateway host to set the OAuth client secret. This CLI does not store it.",
                ));
            }
            let value = inline
                .or_else(|| words.next())
                .ok_or_else(|| argument(&format!("Option '{spelling}' needs a value.")))?;
            if matches!(key, "env" | "header") {
                let values = out.values.entry(key).or_default();
                values.push(value);
                while let Some(word) = words.next_if(|word| repeated_value(key, word)) {
                    values.push(word);
                }
            } else {
                out.values.insert(key, vec![value]);
            }
        }
        Ok(out)
    }

    pub(super) fn get(&self, key: &str) -> Option<&'a str> {
        self.values.get(key)?.last().copied()
    }

    pub(super) fn name(&self) -> io::Result<&'a str> {
        self.positional
            .first()
            .copied()
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| argument("Missing required argument 'name'."))
    }

    pub(super) fn no_more(&self, first: usize) -> io::Result<()> {
        if self.positional.len() > first {
            return Err(argument(&format!(
                "Unexpected arguments: {}",
                self.positional.get(first..).unwrap_or_default().join(" ")
            )));
        }
        Ok(())
    }

    pub(super) fn spec(&self) -> io::Result<Value> {
        let name = self.name()?;
        if !name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
        {
            return Err(argument(&format!(
                "Invalid name {name}. Names can only contain letters, numbers, hyphens, and underscores."
            )));
        }
        let target = self
            .positional
            .get(1)
            .filter(|s| !s.trim().is_empty())
            .ok_or_else(|| argument("Missing required argument 'commandOrUrl'."))?;
        let args = self.positional.get(2..).unwrap_or_default();
        let env = self.pairs("env", '=')?;
        let headers = self.pairs("header", ':')?;
        let word = self.get("transport");
        let port = self
            .get("callback-port")
            .map(|word| {
                word.parse::<u16>()
                    .ok()
                    .filter(|n| *n != 0 && word.bytes().all(|b| b.is_ascii_digit()))
                    .ok_or_else(|| {
                        argument(&format!(
                            "Invalid callback port: {word}. Must be a number from 1 to 65535."
                        ))
                    })
            })
            .transpose()?;
        let transport = match word.unwrap_or("stdio") {
            "stdio" => McpTransportKind::Stdio,
            "http" => McpTransportKind::StreamableHttp,
            "sse" => McpTransportKind::Sse,
            other => {
                return Err(argument(&format!(
                    "Invalid transport type: {other}. Must be one of: stdio, sse, http"
                )));
            }
        };
        match transport {
            McpTransportKind::Stdio => {
                if !headers.is_empty() {
                    return Err(argument("Headers apply only to --transport http or sse."));
                }
                for key in ["client-id", "callback-port"] {
                    if self.get(key).is_some() {
                        return Err(argument(&format!(
                            "--{key} applies only to --transport http or sse."
                        )));
                    }
                }
                Ok(json!(Stdio {
                    transport,
                    command: target,
                    args,
                    env,
                }))
            }
            McpTransportKind::StreamableHttp | McpTransportKind::Sse => {
                if !args.is_empty() {
                    return Err(argument(&format!(
                        "Unexpected arguments after the URL: {}",
                        args.join(" ")
                    )));
                }
                if !env.is_empty() {
                    return Err(argument("--env applies only to stdio servers."));
                }
                let auth = Client {
                    client_id: self.get("client-id"),
                    callback_port: port,
                };
                let has_client = auth.client_id.is_some() || port.is_some();
                Ok(json!(Remote {
                    transport,
                    url: target,
                    headers,
                    auth: has_client.then_some(auth),
                }))
            }
        }
    }

    fn pairs(&self, key: &str, sep: char) -> io::Result<Map<String, Value>> {
        self.values
            .get(key)
            .into_iter()
            .flatten()
            .map(|value| {
                let (name, value) = value
                    .split_once(sep)
                    .filter(|(name, _)| !name.trim().is_empty())
                    .ok_or_else(|| {
                        argument(if key == "env" {
                            "Expected -e KEY=value"
                        } else {
                            "Expected -H 'Header-Name: value'"
                        })
                    })?;
                let (name, value) = if key == "header" {
                    (name.trim(), value.trim())
                } else {
                    (name, value)
                };
                Ok((name.into(), json!(value)))
            })
            .collect()
    }
}

fn repeated_value(key: &str, word: &str) -> bool {
    if key == "env" {
        word.split_once('=').is_some_and(|(prefix, _)| {
            prefix
                .bytes()
                .next()
                .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
                && prefix
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'_')
        })
    } else {
        word.split_once(':').is_some_and(|(prefix, value)| {
            !prefix.is_empty()
                && prefix
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
                && !value.starts_with("//")
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stdio_arguments_and_repeated_values_keep_their_word_bounds() {
        let args = [
            "Demo",
            "-e",
            "A=1",
            "B=x=y",
            "--",
            "program",
            "-x",
            "two words",
        ]
        .map(str::to_owned);
        let parsed = Words::parse(&args, &["env"]).unwrap();
        assert_eq!(parsed.name().unwrap(), "Demo");
        assert_eq!(
            parsed.spec().unwrap(),
            json!({
                "transport":"stdio", "command":"program", "args":["-x","two words"], "env":{"A":"1","B":"x=y"}
            })
        );
    }

    #[test]
    fn http_url_is_not_an_extra_header_and_port_is_bounded() {
        let args = [
            "-t",
            "http",
            "--callback-port=1234",
            "demo",
            "-H",
            "First: one",
            "Second: two",
            "http://127.0.0.1/mcp",
        ]
        .map(str::to_owned);
        let parsed = Words::parse(&args, &["header", "transport", "callback-port"]).unwrap();
        assert_eq!(
            parsed.spec().unwrap(),
            json!({
                "transport":"streamable_http", "url":"http://127.0.0.1/mcp", "headers":{"First":"one","Second":"two"}, "auth":{"callback_port":1234}
            })
        );
    }
}
