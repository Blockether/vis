//! Parse MCP options before `--`. Pass the words after `--` unchanged.
use crate::argument;
use std::{collections::BTreeMap, io};
use vis_cli::Name;
use vis_contract::{
    config::{McpAuth, McpRemote, McpServer, McpStdio, McpTransport},
    mcp::McpTransportKind,
};

#[derive(Default)]
pub(super) struct Words<'a> {
    values: BTreeMap<Name, Vec<&'a str>>,
    pub(crate) positional: Vec<&'a str>,
}

impl<'a> Words<'a> {
    pub(super) fn parse(raw: &'a [String], allowed: &[Name]) -> io::Result<Self> {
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
                "-s" => Some(Name::Scope),
                "-t" => Some(Name::Transport),
                "-e" => Some(Name::Env),
                "-H" => Some(Name::Header),
                _ => spelling.strip_prefix("--").and_then(Name::read),
            };
            let Some(key) = key.filter(|key| allowed.contains(key)) else {
                return Err(argument(&format!(
                    "Unknown option '{spelling}'. Put the server command and its arguments after --, for example: vis-agent mcp add NAME -- npx -y PACKAGE"
                )));
            };
            if key == Name::ClientSecret {
                return Err(argument(
                    "Use the gateway host to set the OAuth client secret. This CLI does not store it.",
                ));
            }
            let value = inline
                .or_else(|| words.next())
                .ok_or_else(|| argument(&format!("Option '{spelling}' needs a value.")))?;
            if matches!(key, Name::Env | Name::Header) {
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

    pub(super) fn get(&self, key: Name) -> Option<&'a str> {
        self.values.get(&key)?.last().copied()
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

    pub(super) fn server(&self) -> io::Result<McpServer> {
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
        let env = self.pairs(Name::Env, '=')?;
        let headers = self.pairs(Name::Header, ':')?;
        let word = self.get(Name::Transport);
        let port = self
            .get(Name::CallbackPort)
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
        let transport = match transport {
            McpTransportKind::Stdio => {
                if !headers.is_empty() {
                    return Err(argument("Headers apply only to --transport http or sse."));
                }
                for key in [Name::ClientId, Name::CallbackPort] {
                    if self.get(key).is_some() {
                        return Err(argument(&format!(
                            "--{key} applies only to --transport http or sse."
                        )));
                    }
                }
                let args = args.iter().map(|word| (*word).to_owned()).collect();
                McpTransport::Stdio(McpStdio {
                    command: (*target).to_owned(),
                    args: Some(args).filter(|args: &Vec<_>| !args.is_empty()),
                    cwd: None,
                    env: Some(env).filter(|env| !env.is_empty()),
                })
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
                let client_id = self.get(Name::ClientId).map(str::to_owned);
                let has_client = client_id.is_some() || port.is_some();
                let remote = McpRemote {
                    url: (*target).to_owned(),
                    headers: Some(headers).filter(|headers| !headers.is_empty()),
                    listen: None,
                    auth: has_client.then(|| McpAuth {
                        client_id,
                        callback_port: port.map(u64::from),
                        ..McpAuth::default()
                    }),
                };
                if transport == McpTransportKind::Sse {
                    McpTransport::Sse(remote)
                } else {
                    McpTransport::StreamableHttp(remote)
                }
            }
        };
        Ok(McpServer {
            transport,
            enabled: None,
            timeout_ms: None,
            roots: None,
            sampling: None,
        })
    }

    fn pairs(&self, key: Name, sep: char) -> io::Result<BTreeMap<String, String>> {
        self.values
            .get(&key)
            .into_iter()
            .flatten()
            .map(|value| {
                let (name, value) = value
                    .split_once(sep)
                    .filter(|(name, _)| !name.trim().is_empty())
                    .ok_or_else(|| {
                        argument(if key == Name::Env {
                            "Expected -e KEY=value"
                        } else {
                            "Expected -H 'Header-Name: value'"
                        })
                    })?;
                let (name, value) = if key == Name::Header {
                    (name.trim(), value.trim())
                } else {
                    (name, value)
                };
                Ok((name.to_owned(), value.to_owned()))
            })
            .collect()
    }
}

fn repeated_value(key: Name, word: &str) -> bool {
    if key == Name::Env {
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
    use serde_json::json;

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
        let parsed = Words::parse(&args, &[Name::Env]).unwrap();
        assert_eq!(parsed.name().unwrap(), "Demo");
        assert_eq!(
            json!(parsed.server().unwrap()),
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
        let parsed =
            Words::parse(&args, &[Name::Header, Name::Transport, Name::CallbackPort]).unwrap();
        assert_eq!(
            json!(parsed.server().unwrap()),
            json!({
                "transport":"streamable_http", "url":"http://127.0.0.1/mcp", "headers":{"First":"one","Second":"two"}, "auth":{"callback_port":1234}
            })
        );
    }
}
