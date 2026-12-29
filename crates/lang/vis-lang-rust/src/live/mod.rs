//! Persistent driver for trusted Rust code. Each session owns a child process.
mod connect;
pub use connect::connect;
mod diagnostics;
use crate::{
    cargo_json::{self, Event, Message},
    wire::{Reply, Request},
};
use diagnostics::{Locations, Section};
use ra_ap_rustc_lexer::{FrontmatterAllowed, TokenKind, tokenize};
use std::{
    collections::{BTreeMap, BTreeSet, VecDeque},
    fs,
    io::{self, Read, Seek, Write},
    net::TcpStream,
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
        mpsc,
    },
    thread,
    time::Duration,
};
use vis_lang::Var;
type Names = BTreeMap<String, bool>;
#[derive(Default)]
struct Cell {
    items: Section,
    imports: Section,
    statements: Section,
    tail: Section,
    names: Names,
    closures: BTreeMap<String, (usize, &'static str)>,
}
// A closure has a distinct anonymous type in every compilation. Store its
// original instance behind the strongest callable interface rustc accepts.
fn closure_arity(words: &[&str]) -> Option<usize> {
    let args = match words {
        ["let", "mut", _, "=", rest @ ..] | ["let", _, "=", rest @ ..] => rest,
        _ => return None,
    };
    let args = args
        .strip_prefix(&["move"])
        .unwrap_or(args)
        .strip_prefix(&["|"])?;
    let (mut depth, mut count, mut pending) = (0, 0, false);
    for &word in args {
        match word {
            "|" if depth == 0 => return Some(count + usize::from(pending)),
            "," if depth == 0 => {
                count += 1;
                pending = false;
                continue;
            }
            "(" | "[" | "{" | "<" => depth += 1,
            ")" | "]" | "}" | ">" if depth > 0 => depth -= 1,
            _ => {}
        }
        pending = true;
    }
    None
}

impl Cell {
    fn saved_closures(&self, skip: &BTreeSet<String>) -> String {
        let mut out = String::new();
        for (name, (arity, kind)) in &self.closures {
            if skip.contains(name) {
                continue;
            }
            let args = vec!["_"; *arity].join(",");
            let prefix = if self.names[name] { "mut " } else { "" };
            out += &format!("let {prefix}{name}=Box::new({name}) as Box<dyn {kind}({args})->_>;\n");
        }
        out
    }

    fn retry_closure(&mut self, name: &str) -> bool {
        let Some((_, kind)) = self.closures.get_mut(name) else {
            return false;
        };
        *kind = match *kind {
            "Fn" => "FnMut",
            "FnMut" => "FnOnce",
            _ => return false,
        };
        true
    }
}

// Only lift a decimal operand when a primitive binding fixes its type.
// Leave casts, overloads, constants and out-of-range literals to rustc.
fn operand(tail: &mut Section, types: &BTreeMap<String, String>) -> Option<u128> {
    let text = tail.text.trim_end();
    let end = text.trim_end_matches(|c: char| c.is_ascii_digit()).len();
    let value = text[end..].parse::<u128>().ok()?;
    let mut left = text[..end].trim_end().chars();
    if !matches!(left.next_back()?, '+' | '-' | '*' | '&' | '|' | '^') {
        return None;
    }
    let ty = types.get(left.as_str().trim())?;
    let bits = match ty.get(1..)? {
        "size" => usize::BITS,
        width => width.parse().ok()?,
    };
    if !matches!(ty.as_bytes()[0], b'i' | b'u') || !(8..=128).contains(&bits) {
        return None;
    }
    let max = u128::MAX >> (128 - bits + u32::from(ty.starts_with('i')));
    if value > max {
        return None;
    }
    tail.text.truncate(end);
    tail.text.push_str(&format!("(__vis_operand as {ty})"));
    Some(value)
}

fn parse(code: &str) -> Cell {
    let mut c = Cell::default();
    let mut offset = 0;
    let mut start = 0;
    let mut depth = 0;
    let mut words = vec![];
    for token in tokenize(code, FrontmatterAllowed::No) {
        let before = offset;
        offset += token.len as usize;
        if matches!(
            token.kind,
            TokenKind::Whitespace | TokenKind::LineComment { .. } | TokenKind::BlockComment { .. }
        ) {
            continue;
        }
        let word = &code[before..offset];
        words.push(word);
        match word {
            "(" | "[" | "{" => depth += 1,
            ")" | "]" | "}" => depth -= 1,
            _ => {}
        }
        if depth != 0 {
            continue;
        }
        let head = words[0];
        let item = matches!(
            head,
            "fn" | "struct" | "enum" | "impl" | "type" | "trait" | "mod" | "const" | "pub" | "#"
        );
        if word != ";" && !(word == "}" && item) {
            continue;
        }
        let chunk = &code[start..offset];
        if item {
            if !matches!(head, "impl" | "pub" | "#") {
                c.items.text.push_str("pub ");
            }
            // Each cell is a crate. Expose fields of structs declared at REPL scope.
            if head == "struct" && matches!(words.get(2), Some(&("(" | "{"))) {
                let mut at = 0;
                let mut nest = 0;
                let mut field = false;
                for &w in &words {
                    let pos = w.as_ptr() as usize - chunk.as_ptr() as usize;
                    if field && !matches!(w, ")" | "}" | "," | "#") {
                        if w != "pub" {
                            c.items.copy(&chunk[at..pos], start + at);
                            c.items.text.push_str("pub ");
                            at = pos;
                        }
                        field = false;
                    }
                    match w {
                        "(" | "{" | "[" | "<" => nest += 1,
                        ")" | "}" | "]" | ">" => nest -= 1,
                        _ => {}
                    }
                    if nest == 1 && matches!(w, "(" | "{" | ",") {
                        field = true;
                    }
                }
                c.items.copy(&chunk[at..], start + at);
            } else {
                c.items.copy(chunk, start);
            }
            c.items.text.push('\n');
        } else if head == "use" {
            c.imports.copy(chunk, start);
            c.imports.text.push('\n');
        } else {
            if head == "let" {
                let mut mutable = false;
                let mut braces = 0;
                for (i, &w) in words.iter().enumerate().skip(1) {
                    match w {
                        "{" => braces += 1,
                        "}" => braces -= 1,
                        ":" if braces > 0 => continue,
                        _ if braces > 0 && words.get(i + 1) == Some(&":") => continue,
                        _ => {}
                    }
                    if matches!(w, "=" | ":" | ";") {
                        break;
                    }
                    if w == "mut" {
                        mutable = true;
                        continue;
                    }
                    if w != "_"
                        && w != "ref"
                        && w.starts_with(|ch: char| ch.is_lowercase() || ch == '_')
                    {
                        c.closures.remove(w);
                        if let Some(arity) = closure_arity(&words) {
                            c.closures.insert(w.into(), (arity, "Fn"));
                        }
                        c.names.insert(w.into(), mutable);
                        mutable = false;
                    }
                }
            }
            c.statements.copy(chunk, start);
            c.statements.text.push('\n');
        }
        words.clear();
        start = offset;
    }
    if !words.is_empty() {
        c.tail.copy(&code[start..], start);
    }
    c
}
#[derive(Default)]
struct Engine {
    history: String,
    search: BTreeSet<PathBuf>,
    /// The files of the library with the dependencies, as Cargo names them.
    library: Vec<String>,
    dir: PathBuf,
    child: Option<Child>,
    types: BTreeMap<String, String>,
    mutable: Names,
    imports: String,
    items: Vec<String>,
    deps: BTreeMap<String, String>,
    seq: u64,
    compiled: VecDeque<(String, u64)>,
    definitions: BTreeMap<u64, diagnostics::Frame>,
    stdout: u64,
    stderr: u64,
    /// When the system last got a new file to load: the worker or a cell.
    #[cfg(target_os = "macos")]
    fresh: Option<std::time::Instant>,
}
impl Drop for Engine {
    fn drop(&mut self) {
        let _ = self.discard();
    }
}
impl Engine {
    /// End the worker and delete its directory.
    ///
    /// macOS reads each new program and library for a security check, also for
    /// some time after the start. When the file goes away too early, the system
    /// service `syspolicyd` crashes, and programs that start at that moment
    /// hang. The check takes less than half a second, so the files stay for one.
    fn discard(&mut self) -> io::Result<()> {
        self.halt();
        #[cfg(target_os = "macos")]
        if let Some(rest) = self
            .fresh
            .take()
            .and_then(|fresh| Duration::from_secs(1).checked_sub(fresh.elapsed()))
        {
            thread::sleep(rest);
        }
        fs::remove_dir_all(&self.dir)
    }
    fn halt(&mut self) {
        if let Some(mut c) = self.child.take() {
            let _ = c.kill();
            let _ = c.wait();
        }
        self.compiled.clear();
        self.types.clear();
        self.history.clear();
        self.mutable.clear();
        self.stdout = 0;
        self.stderr = 0;
    }
    fn compiler(&self) -> Command {
        let mut cmd = Command::new("rustc");
        cmd.current_dir(&self.dir).args([
            "--edition=2024",
            "-A",
            "warnings",
            "-Cprefer-dynamic",
            "-Crpath",
        ]);
        cmd
    }
    fn boot(&mut self) -> io::Result<()> {
        if self.child.is_some() {
            return Ok(());
        }
        let exe = self
            .dir
            .join(format!("worker{}", std::env::consts::EXE_SUFFIX));
        if !exe.exists() {
            fs::write(self.dir.join("worker.rs"), include_str!("worker.txt"))?;
            let out = self
                .compiler()
                .args(["worker.rs", "-o"])
                .arg(&exe)
                .output()?;
            if !out.status.success() {
                return Err(io::Error::other(
                    String::from_utf8_lossy(&out.stderr).into_owned(),
                ));
            }
        }
        let mut worker = Command::new(exe);
        // Windows has no rpath. Give this process the compiler's shared std.
        #[cfg(windows)]
        {
            let output = Command::new("rustc")
                .current_dir(&self.dir)
                .args(["--print", "target-libdir"])
                .output()?;
            if !output.status.success() {
                return Err(io::Error::other(
                    String::from_utf8_lossy(&output.stderr).into_owned(),
                ));
            }
            let lib = PathBuf::from(String::from_utf8_lossy(&output.stdout).trim());
            let path = std::env::var_os(Var::Path).unwrap_or_default();
            let paths = [lib, self.dir.clone()]
                .into_iter()
                .chain(std::env::split_paths(&path));
            worker.env(
                Var::Path,
                std::env::join_paths(paths).map_err(io::Error::other)?,
            );
        }
        self.child = Some(
            worker
                .arg(&self.dir)
                .stdin(Stdio::piped())
                .stdout(fs::File::create(self.dir.join("out"))?)
                .stderr(fs::File::create(self.dir.join("err"))?)
                .spawn()?,
        );
        #[cfg(target_os = "macos")]
        {
            self.fresh = Some(std::time::Instant::now());
        }
        Ok(())
    }
    fn dependency(&mut self, code: &str) -> io::Result<Reply> {
        let mut next = self.deps.clone();
        for line in code
            .lines()
            .map(str::trim)
            .filter(|s| !s.is_empty() && *s != "()")
        {
            let Some((name, def)) = line.strip_prefix(":dep ").and_then(|s| s.split_once('='))
            else {
                return Ok(Reply::failed("Expected :dep name = spec".into()));
            };
            let key = name.trim();
            if !key
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '-'))
            {
                return Ok(Reply::failed("Invalid crate name".into()));
            }
            let mut doc = match format!("dep={def}").parse::<toml::Table>() {
                Ok(v) => v,
                Err(e) => return Ok(Reply::failed(e.to_string())),
            };
            // Cargo defines the table. Only its `path` changes here.
            // ast-grep-ignore: json-read-by-name
            let (Some(mut dep), true) = (doc.remove("dep"), doc.is_empty()) else {
                return Ok(Reply::failed("Expected one dependency".into()));
            };
            // ast-grep-ignore: json-read-by-name
            if let Some(path) = dep.get_mut("path")
                && let Some(s) = path.as_str()
            {
                *path = toml::Value::String(
                    std::env::current_dir()?
                        .join(s)
                        .canonicalize()?
                        .to_string_lossy()
                        .to_string(),
                );
            }
            next.insert(key.to_string(), dep.to_string());
        }
        if next == self.deps {
            return Ok(Reply::default());
        }
        let deps = next
            .iter()
            .map(|(k, v)| format!("{k} = {v}\n"))
            .collect::<String>();
        let imports = next
            .keys()
            .map(|k| format!("pub extern crate {};\n", k.replace('-', "_")))
            .collect::<String>();
        fs::write(
            self.dir.join("Cargo.toml"),
            format!(
                "[workspace]\n[package]\nname='live_deps'\nversion='0.1.0'\nedition='2024'\n[lib]\npath='deps.rs'\n[dependencies]\n{deps}"
            ),
        )?;
        fs::write(self.dir.join("deps.rs"), imports)?;
        let out = Command::new("cargo")
            .current_dir(&self.dir)
            .args(["build", "--lib", "--message-format=json-render-diagnostics"])
            .env(Var::CargoTargetDir, self.dir.join("target"))
            .env_remove(Var::CargoBuildDir)
            .env_remove(Var::CargoEncodedRustFlags)
            .env(Var::RustFlags, "-Cprefer-dynamic")
            .output()?;
        if !out.status.success() {
            return Ok(Reply::failed(
                String::from_utf8_lossy(&out.stderr).into_owned(),
            ));
        }
        let mut search = BTreeSet::new();
        let mut library = Vec::new();
        for row in String::from_utf8_lossy(&out.stdout).lines() {
            let Ok(event) = cargo_json::line::<Event>(row) else {
                continue;
            };
            for file in &event.filenames {
                if let Some(dir) = Path::new(file).parent() {
                    search.insert(dir.to_path_buf());
                }
            }
            if event.target.name == "live_deps" {
                library = event.filenames;
            }
        }
        self.search = search;
        self.library = library;
        self.compiled.clear();
        self.deps = next;
        Ok(Reply::default())
    }
    fn source(
        &self,
        c: &Cell,
        skip: &BTreeSet<String>,
    ) -> (String, BTreeMap<usize, String>, Locations) {
        let mut locations = Locations::default();
        let mut code = String::from("extern crate alloc;\n");
        for name in &self.items {
            code += &format!("use {name}::*;\n");
        }
        if !self.deps.is_empty() {
            code += "use live_deps::*;\n";
        }
        code += &self.imports;
        locations.append(&mut code, &c.imports);
        locations.append(&mut code, &c.items);
        code += include_str!("support.txt");
        code += "\n#[unsafe(no_mangle)] pub fn vis_live_cell(__s:&mut __Store,__vis_operand:u128)->Result<String,String>{\n";
        // rustc infers even private types in a closure which is never called.
        // Match every dynamic value before taking ownership of any binding.
        if !self.types.is_empty() {
            let mut pattern = String::new();
            let mut tuple = String::new();
            let mut empty = String::new();
            for name in self.types.keys() {
                pattern += &format!("{name},");
                tuple += &format!("Some({name}),");
                empty += "None,";
            }
            code += &format!(
                "let ({pattern})=__hint(||{{\n{}\nOk(({tuple}))}},({empty}));\n",
                self.history
            );
            for name in self.types.keys() {
                code += &format!(
                    "if !__matches(__s,{name:?},&{name}){{return Err(String::from(\"incompatible binding: {name}\"))}}\n"
                );
            }
            for name in self.types.keys() {
                let prefix = if self.mutable.get(name) == Some(&true) {
                    "mut "
                } else {
                    ""
                };
                code += &format!("let {prefix}{name}=__get(__s,{name:?},{name});\n");
            }
        }
        code += "let __r=std::panic::catch_unwind(std::panic::AssertUnwindSafe(||->Result<String,Box<dyn std::error::Error>>{\n";
        locations.append(&mut code, &c.statements);
        if c.tail.text.is_empty() {
            code += "let __text=String::new();\n";
        } else {
            code += "let __v=&(";
            locations.append(&mut code, &c.tail);
            code += "\n);let __text=if std::any::type_name_of_val(__v)==\"()\"{String::new()}else{format!(\"{:?}\",__v)};\n";
        }
        // Map compiler spans to generated lines only. Never retry a move
        // or a failed cast in user code.
        let mut lines = BTreeMap::new();
        let mut line = code.lines().count() + 1;
        for name in c.closures.keys().filter(|n| !skip.contains(*n)) {
            lines.insert(line, name.clone());
            line += 1;
        }
        code += &c.saved_closures(skip);
        for name in c.names.keys().filter(|n| !skip.contains(*n)) {
            lines.insert(line, name.clone());
            line += 1;
            code += &format!("__check({name:?},&{name})?;\n");
        }
        for name in c.names.keys().filter(|n| !skip.contains(*n)) {
            lines.insert(line, name.clone());
            line += 1;
            code += &format!("__put(__s,{name:?},{name});\n");
        }
        code += "Ok(__text)}));\n";
        line += 1;
        for name in self
            .types
            .keys()
            .filter(|n| !skip.contains(*n) && !c.names.contains_key(*n))
        {
            lines.insert(line, name.clone());
            line += 1;
            code += &format!("__put(__s,{name:?},{name});\n");
        }
        code +=
            "match __r{Ok(r)=>r.map_err(|e|e.to_string()),Err(_)=>Err(String::from(\"panic\"))}}";
        (code, lines, locations)
    }
    fn eval(&mut self, code: &str, cancel: &AtomicU64, id: u64) -> io::Result<Reply> {
        if code.trim() == ":vars" {
            return Ok(Reply {
                value: self
                    .types
                    .iter()
                    .map(|(name, ty)| format!("{name}: {ty}"))
                    .collect::<Vec<_>>()
                    .join("\n"),
                ..Reply::default()
            });
        }
        if code.trim() == ":clear" {
            self.definitions.clear();
            self.search.clear();
            self.library.clear();
            // The directory belongs solely to this engine, including loaded
            // libraries. Terminate the process before deleting them on Windows.
            self.discard()?;
            fs::create_dir(&self.dir)?;
            self.imports.clear();
            self.items.clear();
            self.deps.clear();
            return Ok(Reply::default());
        }
        if code.trim_start().starts_with(":dep ") {
            return self.dependency(code);
        }
        self.seq += 1;
        let mut c = parse(code);
        let name = format!("cell_{}", self.seq);
        let file = format!("{name}.rs");
        let mut skip = BTreeSet::new();
        // Reuse code, never results. Match the entire generated environment.
        // Macro inputs and local statics may change between evaluations.
        let reusable = c.names.is_empty()
            && c.items.text.is_empty()
            && c.imports.text.is_empty()
            && !code.contains('!')
            && !code.contains("static");
        let input = if reusable
            // The keys are the names of the variables.
            // ast-grep-ignore: json-read-by-name
            && !self.types.contains_key("__vis_operand")
            && !code.contains("__vis_operand")
            && !c.statements.text.contains("let")
        {
            operand(&mut c.tail, &self.types).unwrap_or_default()
        } else {
            0
        };
        let (module, src, locations) = loop {
            let (src, lines, locations) = self.source(&c, &skip);
            if reusable && let Some((_, module)) = self.compiled.iter().find(|(old, _)| old == &src)
            {
                break (*module, src, locations);
            }
            fs::write(self.dir.join(&file), &src)?;
            let mut cmd = self.compiler();
            cmd.args([
                "--crate-type=dylib",
                "--crate-name",
                &name,
                &file,
                "--error-format=json",
                "-L",
                ".",
            ]);
            for n in &self.items {
                use std::env::consts::{DLL_PREFIX, DLL_SUFFIX};
                cmd.arg("--extern")
                    .arg(format!("{n}={DLL_PREFIX}{n}{DLL_SUFFIX}"));
            }
            for dir in &self.search {
                cmd.arg("-L").arg(format!("dependency={}", dir.display()));
            }
            for file in &self.library {
                cmd.arg("--extern").arg(format!("live_deps={file}"));
            }
            // The first cell and the private worker only share a directory.
            let out = if self.child.is_none() {
                thread::scope(|scope| {
                    let cell = scope.spawn(move || cmd.output());
                    self.boot()?;
                    cell.join()
                        .map_err(|_| io::Error::other("cell compiler thread failed"))?
                })?
            } else {
                cmd.output()?
            };
            fs::remove_file(self.dir.join(&file))?;
            if cancel.load(Ordering::Acquire) == id {
                return Ok(Reply::failed("interrupted".into()));
            }
            if out.status.success() {
                if reusable && src.len() <= 65536 {
                    if self.compiled.len() >= 16 {
                        self.compiled.pop_front();
                    }
                    self.compiled.push_back((src.clone(), self.seq));
                }
                break (self.seq, src, locations);
            }
            let stderr = String::from_utf8_lossy(&out.stderr);
            let mut retry = false;
            let mut text = String::new();
            for line in stderr.lines() {
                let Ok(msg) = cargo_json::line::<Message>(line) else {
                    continue;
                };
                text += &locations.explain(code, &file, &msg);
                let diagnostic = msg.code.code.as_deref().unwrap_or_default();
                for span in &msg.spans {
                    if span.file_name.as_ref() != Some(&file) {
                        continue;
                    }
                    if let Some(name) = span.line_start.and_then(|line| lines.get(&(line as usize)))
                    {
                        match diagnostic {
                            "E0525" => retry |= c.retry_closure(name),
                            "E0382" if span.is_primary => retry |= skip.insert(name.clone()),
                            _ => {}
                        }
                    }
                }
            }
            if !retry {
                return Ok(Reply::failed(if text.is_empty() {
                    stderr.into_owned()
                } else {
                    text
                }));
            }
        };
        let proc = self.child.as_mut().unwrap();
        writeln!(proc.stdin.as_mut().unwrap(), "{module} {input}")?;
        #[cfg(target_os = "macos")]
        {
            self.fresh = Some(std::time::Instant::now());
        }
        let path = self.dir.join("reply");
        // Direct engine tests bypass the gateway's interrupt deadline.
        #[cfg(test)]
        let waiting = std::time::Instant::now();
        while !path.exists() {
            #[cfg(test)]
            assert!(
                waiting.elapsed() < Duration::from_secs(90),
                "worker did not answer cell {module}: {code}"
            );
            if cancel.load(Ordering::Acquire) == id || proc.try_wait()?.is_some() {
                self.halt();
                return Ok(Reply::failed("worker stopped; live values dropped".into()));
            }
            thread::sleep(Duration::from_millis(2));
        }
        // Loaded images stay mapped while references, vtables or threads live.
        // On Unix only item crates need a path for future --extern arguments.
        // On macOS the file stays until `discard`.
        #[cfg(all(unix, not(target_os = "macos")))]
        if module == self.seq && c.items.text.is_empty() {
            use std::env::consts::{DLL_PREFIX, DLL_SUFFIX};
            let _ = fs::remove_file(self.dir.join(format!("{DLL_PREFIX}{name}{DLL_SUFFIX}")));
        }
        let result = fs::read_to_string(&path)?;
        fs::remove_file(path)?;
        self.types = fs::read_to_string(self.dir.join("types"))?
            .lines()
            .filter_map(|s| s.split_once('\t'))
            .map(|(k, v)| (k.to_owned(), v.to_owned()))
            .collect();
        if result.starts_with('+') && !c.names.is_empty() {
            self.history += &c.statements.text;
            // The first call can constrain otherwise unknown argument types.
            // Keep it only inside the inference closure, which never runs.
            if !c.closures.is_empty() && !c.tail.text.is_empty() {
                self.history += &format!("let _=&({}\n);\n", c.tail.text);
            }
            self.history += &c.saved_closures(&skip);
            self.mutable.extend(c.names);
        }
        if self.types.is_empty() {
            self.history.clear();
        }

        if !c.items.text.is_empty() || !c.closures.is_empty() {
            self.definitions.insert(module, locations.frame(code, &src));
        }
        if !c.items.text.is_empty() {
            self.items.push(name)
        }
        self.imports += &c.imports.text;
        let mut reply = Reply {
            out: read_new(&self.dir.join("out"), &mut self.stdout)?,
            err: read_new(&self.dir.join("err"), &mut self.stderr)?,
            ..Reply::default()
        };
        if let Some(value) = result.strip_prefix('+') {
            reply.value = value.into()
        } else {
            reply.error = result[1..].into();
            if reply.error == "panic"
                && let Some((origin, row, col, reason)) = diagnostics::panic_site(&reply.err)
            {
                let at = if origin == module {
                    locations.frame(code, &src).describe(row, col)
                } else {
                    self.definitions
                        .get(&origin)
                        .and_then(|frame| frame.describe(row, col))
                };
                if let Some(at) = at {
                    reply.error = format!("panic: {reason}\ncell {origin}, {at}");
                    if let Some((before, _)) = reply.err.rsplit_once("thread 'main'") {
                        reply.err = before.trim_end().into();
                    }
                }
            }
        }
        Ok(reply)
    }
}
fn read_new(path: &Path, pos: &mut u64) -> io::Result<String> {
    let mut file = fs::File::open(path)?;
    file.seek(io::SeekFrom::Start(*pos))?;
    let mut data = vec![];
    let end = file.metadata()?.len();
    let size = end.saturating_sub(*pos);
    let limit = 4 * 1024 * 1024;
    file.take(size.min(limit)).read_to_end(&mut data)?;
    if size > limit {
        data.extend_from_slice(b"\n[output truncated]\n");
    }
    *pos = end;
    Ok(String::from_utf8_lossy(&data).into_owned())
}
pub fn serve(stream: TcpStream) -> io::Result<()> {
    let base = Var::RustReplScratch
        .path()
        .unwrap_or_else(std::env::temp_dir);
    fs::create_dir_all(&base)?;
    let dir = base.join(format!("live-{}", std::process::id()));
    fs::create_dir(&dir)?;
    let mut engine = Engine::default();
    engine.dir = dir;
    let reader = stream.try_clone()?;
    let (tx, rx) = mpsc::sync_channel(8);
    let cancel = Arc::new(AtomicU64::new(u64::MAX));
    let signal = cancel.clone();
    thread::spawn(move || {
        let mut active = u64::MAX;
        while let Ok((id, op)) = Request::read(&reader) {
            if op == Request::Interrupt {
                signal.store(id, Ordering::Release)
            } else {
                active = id;
                if tx.send((id, op)).is_err() {
                    break;
                }
            }
        }
        signal.store(active, Ordering::Release);
    });
    // Background starts warm the worker before answering the first ping.
    // A cold eval can compile its first cell and the worker in parallel.
    if Var::RustReplPreheat.is_on() {
        engine.boot()?;
    }
    let idle = Var::LangIdleS
        .number::<f64>()
        .filter(|s| s.is_finite() && *s >= 0.0)
        .unwrap_or(900.0);
    loop {
        let request = if idle == 0.0 {
            rx.recv().ok()
        } else {
            rx.recv_timeout(Duration::from_secs_f64(idle.min(86400.0)))
                .ok()
        };
        let Some((id, op)) = request else { break };

        let reply = match op {
            Request::Eval(src) => engine
                .eval(&src, &cancel, id)
                .unwrap_or_else(|e| Reply::failed(e.to_string())),
            _ => Reply::default(),
        };
        reply.send(&stream, id)?;
    }
    if let Some(child) = engine.child.as_mut() {
        drop(child.stdin.take());
        for _ in 0..50 {
            if child.try_wait()?.is_some() {
                break;
            }
            thread::sleep(Duration::from_millis(5));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests;
