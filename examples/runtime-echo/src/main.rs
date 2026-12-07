//! A minimal `vis-runtime/1` session worker. It copies text, or sends it to a bound host tool.
//!
//! The host sends validated JSON. The worker splits each frame into tokens and reads only the
//! fields that it uses, so it needs no dependencies.

use std::collections::HashSet;
use std::io::{self, BufRead, BufReader, Write};
use std::os::unix::net::UnixStream;

/// Split one JSON frame into strings, bare words, and punctuation.
fn tokens(json: &str) -> Vec<String> {
    let chars: Vec<char> = json.chars().collect();
    let mut out = Vec::new();
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i];
        if c.is_whitespace() {
            i += 1;
        } else if c == '"' {
            let start = i;
            i += 1;
            while i < chars.len() && chars[i] != '"' {
                i += if chars[i] == '\\' { 2 } else { 1 };
            }
            i += 1;
            out.push(chars[start..i.min(chars.len())].iter().collect());
        } else if "{}[]:,".contains(c) {
            out.push(c.to_string());
            i += 1;
        } else {
            let start = i;
            while i < chars.len() && !chars[i].is_whitespace() && !"\",:{}[]".contains(chars[i]) {
                i += 1;
            }
            out.push(chars[start..i].iter().collect());
        }
    }
    out
}

/// The index after the value that starts at `first`.
fn end(parts: &[String], first: usize) -> usize {
    let mut depth = 0i32;
    let mut i = first;
    loop {
        match parts[i].as_str() {
            "{" | "[" => depth += 1,
            "}" | "]" => depth -= 1,
            _ => {}
        }
        i += 1;
        if depth <= 0 {
            return i;
        }
    }
}

/// The index of the value of field `name` in the object that starts at `object`.
fn field(parts: &[String], object: usize, name: &str) -> Option<usize> {
    let key = quote(name);
    let mut i = object + 1;
    while parts.get(i).is_some_and(|part| part != "}") {
        if parts[i] == key {
            return Some(i + 2);
        }
        let next = end(parts, i + 2);
        if parts.get(next).is_none_or(|part| part == "}") {
            return None;
        }
        i = next + 1;
    }
    None
}

fn quote(text: &str) -> String {
    let mut out = String::from("\"");
    for c in text.chars() {
        match c {
            '"' | '\\' => {
                out.push('\\');
                out.push(c);
            }
            c if (c as u32) < 32 => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

fn text(token: &str) -> String {
    let inner: Vec<char> = token.chars().skip(1).take(token.chars().count().saturating_sub(2)).collect();
    let mut out = String::new();
    let mut i = 0;
    while i < inner.len() {
        let mut c = inner[i];
        if c == '\\' && i + 1 < inner.len() {
            i += 1;
            c = match inner[i] {
                'b' => '\u{8}',
                'f' => '\u{c}',
                'n' => '\n',
                'r' => '\r',
                't' => '\t',
                'u' if i + 4 < inner.len() => {
                    let hex: String = inner[i + 1..i + 5].iter().collect();
                    i += 4;
                    u32::from_str_radix(&hex, 16).ok().and_then(char::from_u32).unwrap_or('\u{fffd}')
                }
                other => other,
            };
        }
        out.push(c);
        i += 1;
    }
    out
}

fn send(out: &mut impl Write, frame: &str) -> io::Result<()> {
    out.write_all(frame.as_bytes())?;
    out.write_all(b"\n")?;
    out.flush()
}

fn reply(out: &mut impl Write, id: &str, value: &str) -> io::Result<()> {
    send(out, &format!("{{\"id\":{id},\"value\":{value}}}"))
}

fn fault(out: &mut impl Write, id: &str, code: &str, message: &str) -> io::Result<()> {
    send(
        out,
        &format!("{{\"id\":{id},\"error\":{{\"code\":{},\"message\":{}}}}}", quote(code), quote(message)),
    )
}

fn bind_tools(tools: &mut HashSet<String>, frame: &[String]) {
    if let Some(start) = field(frame, 0, "remove") {
        let mut i = start + 1;
        while frame[i] != "]" {
            if frame[i] != "," {
                tools.remove(&text(&frame[i]));
            }
            i += 1;
        }
    }
    if let Some(start) = field(frame, 0, "add") {
        let mut i = start + 1;
        while frame[i] != "]" {
            if frame[i] == "," {
                i += 1;
                continue;
            }
            if let Some(tool) = field(frame, i, "tool") {
                tools.insert(text(&frame[tool]));
            }
            i = end(frame, i);
        }
    }
}

fn main() -> io::Result<()> {
    let path = std::env::args().nth(1).ok_or_else(|| io::Error::other("Give the control socket path."))?;
    let socket = UnixStream::connect(path)?;
    let mut input = BufReader::new(socket.try_clone()?);
    let mut out = socket;
    let mut tools = HashSet::new();
    let mut reverse_id: u64 = 0;
    let mut line = String::new();
    loop {
        line.clear();
        if input.read_line(&mut line)? == 0 {
            return Ok(());
        }
        let frame = tokens(&line);
        let Some(id) = field(&frame, 0, "id").map(|i| frame[i].clone()) else {
            continue;
        };
        let op = field(&frame, 0, "op").map(|i| text(&frame[i])).unwrap_or_default();
        match op.as_str() {
            "hello" => reply(&mut out, &id, "{\"protocol_version\":1,\"capabilities\":[]}")?,
            "bind_tools" => {
                bind_tools(&mut tools, &frame);
                reply(&mut out, &id, "null")?;
            }
            // Echo has no variables.
            "bind_data" => reply(&mut out, &id, "null")?,
            "stop" | "cancel" => return Ok(()),
            "eval" => {
                let source = field(&frame, 0, "source").map(|i| text(&frame[i])).unwrap_or_default();
                let block = field(&frame, 0, "block").map(|i| frame[i].clone()).unwrap_or_default();
                let command: Vec<&str> = source.splitn(3, ' ').collect();
                let tool_call = command.len() == 3 && command[0] == "tool";
                if tool_call && !tools.contains(command[1]) {
                    fault(&mut out, &id, "tool_not_bound", "Use a bound tool.")?;
                    continue;
                }
                let stdout = quote(if tool_call { command[2] } else { &source });
                send(
                    &mut out,
                    &format!("{{\"event\":\"output\",\"block\":{block},\"stream\":\"stdout\",\"data\":{stdout}}}"),
                )?;
                if source == "wait" {
                    // Read the next control frame in the outer loop.
                    continue;
                }
                let mut value = stdout.clone();
                if tool_call {
                    reverse_id += 1;
                    send(
                        &mut out,
                        &format!(
                            "{{\"id\":{reverse_id},\"op\":\"host_call\",\"call\":{block},\"service\":{},\"payload\":{stdout}}}",
                            quote(command[1])
                        ),
                    )?;
                    let mut response = String::new();
                    if input.read_line(&mut response)? == 0 {
                        return Ok(());
                    }
                    let answer = tokens(&response);
                    // A cancel or stop replaces the reply.
                    if field(&answer, 0, "op").is_some() {
                        return Ok(());
                    }
                    let same = field(&answer, 0, "id").is_some_and(|i| answer[i] == reverse_id.to_string());
                    match field(&answer, 0, "value") {
                        Some(start) if same => value = answer[start..end(&answer, start)].concat(),
                        _ => {
                            fault(&mut out, &id, "tool_failed", "The tool did not return a value.")?;
                            continue;
                        }
                    }
                }
                reply(&mut out, &id, &format!("{{\"stdout\":{stdout},\"value\":{value},\"settled\":true}}"))?;
            }
            _ => fault(&mut out, &id, "unknown_operation", "Use an operation that Echo supports.")?,
        }
    }
}
