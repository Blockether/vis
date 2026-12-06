use crate::{
    Drawing, Source,
    canvas::{Row, Tone, clip, re, row, seg_clip, width},
};

#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Def,
    String,
    Id,
    Rep,
    Num,
    Sym,
}

#[derive(Clone, Copy)]
struct Token<'a>(Kind, &'a str);

fn tokens<'a>(body: &'a str, dialect: &str) -> Vec<Token<'a>> {
    let regex = match dialect {
        "abnf" => re!(
            r#"\s+|"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'|%[xdbXDB][0-9A-Fa-f]+(?:[-.][0-9A-Fa-f]+)*|<[^>\s]+>|::=|<-|=/|:=|\d*\*\d*|\d+|[A-Za-z_][\w-]*|."#
        ),
        "peg" => re!(
            r#"\s+|"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'|%[xdbXDB][0-9A-Fa-f]+(?:[-.][0-9A-Fa-f]+)*|<[^>\s]+>|::=|<-|=/|:=|\[(?:[^\]\\]|\\.)*\]|\d+|[A-Za-z_][\w-]*|."#
        ),
        _ => re!(
            r#"\s+|"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'|%[xdbXDB][0-9A-Fa-f]+(?:[-.][0-9A-Fa-f]+)*|<[^>\s]+>|::=|<-|=/|:=|\d+|[A-Za-z_][\w-]*|."#
        ),
    };
    regex
        .find_iter(body)
        .filter_map(|m| {
            use Kind::*;
            let t = m.as_str();
            Some(match t.as_bytes()[0] {
                _ if t.trim().is_empty() => return None,
                _ if matches!(t, "::=" | "<-" | "=/" | ":=" | "=") => Token(Def, t),
                b'"' | b'\'' if t.len() > 1 => Token(String, &t[1..t.len() - 1]),
                b'%' => Token(String, t),
                b'[' if dialect == "peg" && t.len() > 1 => Token(String, t),
                b'<' if t.len() > 2 => Token(Id, &t[1..t.len() - 1]),
                _ if dialect == "abnf" && re!(r"^(?:\d*\*\d*|\d+)$").is_match(t) => Token(Rep, t),
                b'0'..=b'9' => Token(Num, t),
                b'a'..=b'z' | b'A'..=b'Z' | b'_' => Token(Id, t),
                _ => Token(Sym, t),
            })
        })
        .collect()
}

#[derive(Debug)]
enum Tree {
    Text(String, Tone),
    Skip,
    Sequence(Vec<Tree>),
    Alt(Vec<Tree>),
    Opt(Box<Tree>),
    Some(Box<Tree>),
}

impl Tree {
    fn terminal(t: &str) -> Self {
        Self::Text(format!("\"{t}\""), Tone::Green)
    }
    fn reference(t: &str) -> Self {
        Self::Text(t.into(), Tone::Cyan)
    }
    fn mark(t: &str) -> Self {
        Self::Text(t.into(), Tone::Yellow)
    }
    fn opt(self) -> Self {
        Self::Opt(Box::new(self))
    }
    fn some(self) -> Self {
        Self::Some(Box::new(self))
    }
}

struct Parser<'s> {
    input: Vec<Token<'s>>,
    at: usize,
}

impl<'s> Parser<'s> {
    fn get(&self, n: usize) -> Option<Token<'s>> {
        self.input.get(self.at + n).copied()
    }
    fn sym(&self, n: usize) -> &'s str {
        self.get(n).filter(|t| t.0 == Kind::Sym).map_or("", |t| t.1)
    }
    fn text(&self) -> &'s str {
        self.get(0).map_or("end", |t| t.1)
    }
    fn expect(&mut self, sym: &str) -> Result<(), String> {
        if self.sym(0) == sym {
            self.at += 1;
            Ok(())
        } else {
            Err(format!("expected {sym} at {}", self.text()))
        }
    }
    fn rule_start(&self) -> bool {
        self.get(0).is_some_and(|t| t.0 == Kind::Id)
            && self.get(1).is_some_and(|t| t.0 == Kind::Def)
    }
    fn rules(&mut self) -> Result<Vec<(&'s str, Tree)>, String> {
        let mut rules = Vec::new();
        while self.get(0).is_some() {
            if self.sym(0) == ";" {
                self.at += 1;
            } else if self.rule_start() {
                let id = self.text();
                self.at += 2;
                rules.push((id, self.alt(false, 0)?));
            } else {
                return Err(format!("expected a rule at {}", self.text()));
            }
        }
        if rules.is_empty() {
            Err("no rules".into())
        } else {
            Ok(rules)
        }
    }
    fn alt(&mut self, call: bool, depth: usize) -> Result<Tree, String> {
        let mut branches = vec![self.sequence(call, depth)?];
        while matches!(self.sym(0), "|" | "/") {
            self.at += 1;
            branches.push(self.sequence(call, depth)?);
        }
        Ok(if branches.len() == 1 {
            branches.pop().unwrap()
        } else {
            Tree::Alt(branches)
        })
    }
    fn sequence(&mut self, call: bool, depth: usize) -> Result<Tree, String> {
        let mut items = Vec::new();
        while self.get(0).is_some()
            && !matches!(self.sym(0), "|" | "/" | ")" | "]" | "}" | ";")
            && !self.rule_start()
        {
            if self.sym(0) == "," {
                if call {
                    break;
                }
                self.at += 1;
            } else {
                items.push(self.postfix(depth)?);
            }
        }
        Ok(match items.len() {
            0 => Tree::Skip,
            1 => items.pop().unwrap(),
            _ => Tree::Sequence(items),
        })
    }
    fn postfix(&mut self, depth: usize) -> Result<Tree, String> {
        if depth >= 128 {
            return Err("railroad grammar is too deeply nested".into());
        }
        if let Some(Token(Kind::Rep, n)) = self.get(0) {
            self.at += 1;
            let item = self.postfix(depth + 1)?;
            let (low, star) = n.split_once('*').map_or((n, false), |(lo, _)| (lo, true));
            let low = if low.is_empty() {
                0
            } else {
                low.parse::<u64>().map_err(|_| "integer overflow")?
            };
            return Ok(match (low, star) {
                (1, false) => item,
                (0, true) => item.some().opt(),
                (1, true) => item.some(),
                (n, star) => Tree::Sequence(vec![
                    Tree::mark(&format!("{n}x")),
                    if star { item.some() } else { item },
                ]),
            });
        }
        if matches!(self.sym(0), "!" | "&") {
            let marker = Tree::mark(self.sym(0));
            self.at += 1;
            return Ok(Tree::Sequence(vec![marker, self.postfix(depth + 1)?]));
        }
        let mut tree = self.primary(depth)?;
        for _ in depth..128 {
            tree = match self.sym(0) {
                "?" => tree.opt(),
                "*" => tree.some().opt(),
                "+" => tree.some(),
                _ => return Ok(tree),
            };
            self.at += 1;
        }
        Err("railroad grammar is too deeply nested".into())
    }
    fn primary(&mut self, depth: usize) -> Result<Tree, String> {
        match self.get(0) {
            Some(Token(Kind::Id, id)) => {
                let lower = id.to_ascii_lowercase();
                if self.sym(1) == "("
                    && matches!(
                        lower.as_str(),
                        "sequence"
                            | "seq"
                            | "stack"
                            | "choice"
                            | "alt"
                            | "optional"
                            | "opt"
                            | "zeroormore"
                            | "oneormore"
                            | "terminal"
                            | "nonterminal"
                            | "skip"
                            | "comment"
                            | "group"
                            | "diagram"
                    )
                {
                    return self.call(&lower, depth + 1);
                }
                self.at += 1;
                Ok(Tree::reference(id))
            }
            Some(Token(Kind::String | Kind::Num, text)) => {
                self.at += 1;
                Ok(Tree::terminal(text))
            }
            Some(Token(Kind::Sym, open @ ("(" | "[" | "{"))) => {
                self.at += 1;
                let tree = self.alt(false, depth + 1)?;
                match open {
                    "(" => {
                        self.expect(")")?;
                        Ok(tree)
                    }
                    "[" => {
                        self.expect("]")?;
                        Ok(tree.opt())
                    }
                    _ => {
                        self.expect("}")?;
                        Ok(tree.some().opt())
                    }
                }
            }
            Some(Token(Kind::Sym, ".")) => {
                self.at += 1;
                Ok(Tree::terminal("any"))
            }
            _ => Err(format!("unexpected {}", self.text())),
        }
    }
    fn call(&mut self, name: &str, depth: usize) -> Result<Tree, String> {
        self.at += 2;
        let mut args = Vec::new();
        loop {
            if self.sym(0) == ")" {
                self.at += 1;
                break;
            }
            if self.sym(0) == "," {
                self.at += 1;
                continue;
            }
            let initial = self.at;
            if self.get(0).is_none() {
                return Err("expected )".into());
            }
            args.push(self.alt(true, depth)?);
            if self.at == initial {
                return Err("expected )".into());
            }
        }
        let text = match args.first() {
            Some(Tree::Text(t, Tone::Green)) => t
                .strip_prefix('"')
                .and_then(|t| t.strip_suffix('"'))
                .unwrap_or(t),
            Some(Tree::Text(t, Tone::Cyan)) => t,
            _ => "",
        };
        Ok(match name {
            "sequence" | "seq" | "stack" | "diagram" => Tree::Sequence(args),
            "choice" | "alt" => Tree::Alt(args),
            "optional" | "opt" => Tree::Sequence(args).opt(),
            "zeroormore" => args
                .into_iter()
                .next()
                .ok_or("No matching clause: ")?
                .some()
                .opt(),
            "oneormore" => args
                .into_iter()
                .next()
                .ok_or("No matching clause: ")?
                .some(),
            "terminal" => Tree::terminal(text),
            "nonterminal" => Tree::reference(text),
            "comment" => Tree::mark(text),
            "skip" => Tree::Skip,
            _ => args.into_iter().next().ok_or("No matching clause: ")?,
        })
    }
}

type Cell = (u16, Tone);
struct Block {
    rows: Vec<Vec<Cell>>,
    y: usize,
    w: usize,
}

fn cells(s: &str, tone: Tone) -> Vec<Cell> {
    s.encode_utf16().map(|ch| (ch, tone)).collect()
}
fn chrome(ch: char) -> Cell {
    (ch as u16, if ch == ' ' { Tone::None } else { Tone::Chrome })
}
fn blanks(n: usize) -> Vec<Cell> {
    vec![chrome(' '); n]
}
fn rails(n: usize) -> Vec<Cell> {
    vec![chrome('─'); n]
}
fn rule(t: &Tree) -> Result<Block, String> {
    use Tree::{Alt, Opt, Sequence, Skip, Text};
    match t {
        Text(text, tone) => Ok(Block {
            rows: vec![cells(text, *tone)],
            y: 0,
            w: width(text),
        }),
        Skip => Ok(Block {
            rows: vec![vec![]],
            y: 0,
            w: 0,
        }),
        Sequence(items) => {
            let blocks = items.iter().map(rule).collect::<Result<Vec<_>, _>>()?;
            let y = blocks
                .iter()
                .map(|b| b.y)
                .max()
                .ok_or("Wrong number of args (0) passed to: clojure.core/max")?;
            let h = blocks.iter().map(|b| y - b.y + b.rows.len()).max().unwrap();
            let w = blocks.iter().map(|b| b.w).sum::<usize>() + blocks.len() - 1;
            let mut rows = vec![Vec::new(); h];
            for (i, b) in blocks.into_iter().enumerate() {
                for (j, out) in rows.iter_mut().enumerate() {
                    if i > 0 {
                        out.push(chrome(if j == y { '─' } else { ' ' }));
                    }
                    if let Some(r) = j.checked_sub(y - b.y).and_then(|r| b.rows.get(r)) {
                        out.extend(r);
                    } else {
                        out.extend(blanks(b.w));
                    }
                }
            }
            Ok(Block { rows, y, w })
        }
        Alt(items) => choice(items.iter().map(rule).collect::<Result<Vec<_>, _>>()?),
        Opt(t) => choice(vec![rule(&Skip)?, rule(t)?]),
        Tree::Some(t) => {
            let Block { rows, y, w } = rule(t)?;
            let mut out: Vec<_> = rows
                .into_iter()
                .enumerate()
                .map(|(r, c)| {
                    let side = if r == y {
                        '┬'
                    } else if r > y {
                        '│'
                    } else {
                        ' '
                    };
                    join(c, w, side, side, r == y, r == y, false)
                })
                .collect();
            let n = (w + 2) / 2;
            let mut row = vec![chrome(' '), chrome('╰')];
            row.extend(rails(n));
            row.push(chrome('←'));
            row.extend(rails(w + 1 - n));
            row.extend([chrome('╯'), chrome(' ')]);
            out.push(row);
            Ok(Block {
                rows: out,
                y,
                w: w + 6,
            })
        }
    }
}

fn join(
    mut cells: Vec<Cell>,
    w: usize,
    left: char,
    right: char,
    entry: bool,
    main: bool,
    fit: bool,
) -> Vec<Cell> {
    let out = if main { '─' } else { ' ' };
    let inner = if entry { '─' } else { ' ' };
    if fit && cells.len() < w {
        cells.resize(w, chrome(inner));
    }
    let mut row = vec![chrome(out), chrome(left), chrome(inner)];
    row.extend(cells);
    row.extend([chrome(inner), chrome(right), chrome(out)]);
    row
}

fn choice(blocks: Vec<Block>) -> Result<Block, String> {
    let w = blocks
        .iter()
        .map(|b| b.w)
        .max()
        .ok_or("Wrong number of args (0) passed to: clojure.core/max")?;
    let y = blocks[0].y;
    let last = blocks.len() - 1;
    let rows = blocks
        .into_iter()
        .enumerate()
        .flat_map(|(i, b)| {
            b.rows.into_iter().enumerate().map(move |(j, c)| {
                let entry = j == b.y;
                let (l, r) = if entry {
                    if i == 0 {
                        ('┬', '┬')
                    } else if i == last {
                        ('╰', '╯')
                    } else {
                        ('├', '┤')
                    }
                } else if (i == 0 && j < b.y) || (i == last && j > b.y) {
                    (' ', ' ')
                } else {
                    ('│', '│')
                };
                join(c, w, l, r, entry, i == 0 && entry, true)
            })
        })
        .collect();
    Ok(Block { rows, y, w: w + 6 })
}

fn grammar(t: &Tree, nested: bool, out: &mut Row) {
    match t {
        Tree::Text(t, tone) => out.push((t.clone(), *tone)),
        Tree::Skip => out.push(("·".into(), Tone::Chrome)),
        Tree::Sequence(items) | Tree::Alt(items) => {
            if nested {
                out.push(("(".into(), Tone::Chrome));
            }
            for (i, t_) in items.iter().enumerate() {
                if i > 0 {
                    out.push(if matches!(t, Tree::Alt(_)) {
                        (" | ".into(), Tone::Chrome)
                    } else {
                        (" ".into(), Tone::None)
                    });
                }
                grammar(t_, true, out);
            }
            if nested {
                out.push((")".into(), Tone::Chrome));
            }
        }
        Tree::Opt(t) => {
            let mark = if let Tree::Some(t) = t.as_ref() {
                grammar(t, true, out);
                "*"
            } else {
                grammar(t, true, out);
                "?"
            };
            out.push((mark.into(), Tone::Chrome));
        }
        Tree::Some(t) => {
            grammar(t, true, out);
            out.push(("+".into(), Tone::Chrome));
        }
    }
}

fn rule_rows(name: &str, t: &Tree, cols: usize) -> Result<Vec<Row>, String> {
    let mut rows = vec![vec![(clip(name, cols), Tone::Cyan)]];
    let Block {
        rows: pictures,
        y,
        w,
    } = rule(t)?;
    if w + 4 <= cols {
        for (r, picture) in pictures.into_iter().enumerate() {
            let mut c = if r == y {
                cells("├─", Tone::Chrome)
            } else {
                blanks(2)
            };
            c.extend(picture);
            c.extend(if r == y {
                cells("─┤", Tone::Chrome)
            } else {
                blanks(2)
            });
            let spans = c
                .chunk_by(|x, y| x.1 == y.1)
                .map(|s| {
                    (
                        String::from_utf16_lossy(&s.iter().map(|c| c.0).collect::<Vec<_>>()),
                        s[0].1,
                    )
                })
                .collect();
            rows.push(row(spans));
        }
    } else {
        let mut text = vec![("  ::= ".into(), Tone::Chrome)];
        grammar(t, false, &mut text);
        let mut line = Vec::new();
        let mut used = 0;
        for (mut text, tone) in text {
            if text.starts_with(' ') && used + width(&text) > cols && used > 6 {
                rows.push(row(seg_clip(std::mem::take(&mut line), cols)));
                line.push(("      ".into(), Tone::None));
                used = 6;
                text = text.trim_start().into();
            }
            used += width(&text);
            line.push((text, tone));
        }
        rows.push(row(seg_clip(line, cols)));
    }
    Ok(rows)
}

pub(crate) fn draw(src: &Source<'_>, cols: usize) -> Drawing {
    let dialect = if src.kind.contains("abnf") {
        "abnf"
    } else if src.kind.contains("peg") {
        "peg"
    } else {
        "ebnf"
    };
    let is_title = |s: &str| re!(r"^\s*title\b").is_match(s);
    let title = src
        .lines
        .iter()
        .find(|line| is_title(line))
        .and_then(|line| re!(r"^\s*title\s+(.*)$").captures(line))
        .map(|p| {
            let title = p[1].trim();
            title
                .strip_prefix('"')
                .and_then(|s| s.strip_suffix('"'))
                .unwrap_or(title)
                .into()
        });
    let body = src
        .lines
        .iter()
        .copied()
        .filter(|s| !is_title(s) && (dialect == "abnf" || !re!(r"^\s*(?://|#).*$").is_match(s)))
        .collect::<Vec<_>>()
        .join("\n");
    let parse = || {
        let mut parser = Parser {
            input: tokens(&body, dialect),
            at: 0,
        };
        let mut rows = Vec::new();
        for (name, t) in parser.rules()? {
            if !rows.is_empty() {
                rows.push(vec![]);
            }
            rows.extend(rule_rows(name, &t, cols)?);
        }
        Ok((rows, title))
    };
    parse().map_err(|s: String| format!("cannot read: {}", clip(&s, 60)))
}
