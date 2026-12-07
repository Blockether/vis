use super::{
    COMMENT, CONSTANT, ESCAPE, FUNCTION, KEYWORD, NUMBER, PaintSpan, STRING, TYPE, Units,
    line_break, push_span, unicode,
};

pub(super) fn spans(s: &Units<'_>) -> Vec<PaintSpan> {
    let mut lexer = Lexer {
        s,
        out: Vec::new(),
        head: false,
        pending_name: 0,
    };
    let mut i = 0;
    while i < s.len() {
        i = lexer.token(i);
    }
    lexer.out
}

struct Lexer<'a, 's> {
    s: &'a Units<'s>,
    out: Vec<PaintSpan>,
    head: bool,
    pending_name: u8,
}

#[inline]
fn blank(c: u32) -> bool {
    c == 44 || unicode::whitespace(c)
}

#[inline]
fn terminator(c: u32) -> bool {
    matches!(
        c,
        40 | 41 | 91 | 93 | 123 | 125 | 34 | 59 | 64 | 94 | 96 | 126 | 92
    ) || blank(c)
}

impl Lexer<'_, '_> {
    fn emit(&mut self, sgr: u8, a: usize, b: usize) -> usize {
        push_span(&mut self.out, self.s, sgr, a, b, false);
        b
    }

    fn plain_state(&mut self, j: usize) -> usize {
        self.head = false;
        self.pending_name = 0;
        j
    }

    fn symbol_end(&self, mut i: usize) -> usize {
        while i < self.s.len() && !terminator(self.s.at(i)) {
            i += 1
        }
        i
    }

    fn token(&mut self, i: usize) -> usize {
        let c = self.s.at(i);
        if blank(c) {
            let mut j = i + 1;
            while j < self.s.len() && blank(self.s.at(j)) {
                j += 1
            }
            return j;
        }
        let j = match c {
            59 => {
                let mut j = i + 1;
                while j < self.s.len() && !line_break(self.s.at(j)) {
                    j += 1
                }
                self.emit(COMMENT, i, j)
            }
            34 => self.string(i),
            92 => self.character(i),
            58 => self.emit(CONSTANT, i, self.symbol_end(i + 1)),
            35 => return self.dispatch(i),
            94 => return self.metadata(i),
            40 => {
                self.head = true;
                return i + 1;
            }
            39 | 96 | 126 | 64 => return i + 1,
            c if terminator(c) => i + 1,
            _ => return self.symbol(i),
        };
        self.plain_state(j)
    }

    fn string(&mut self, i: usize) -> usize {
        let mut run = i;
        let mut j = i + 1;
        while j < self.s.len() {
            match self.s.at(j) {
                34 => return self.emit(STRING, run, j + 1),
                92 if j + 1 < self.s.len() => {
                    self.emit(STRING, run, j);
                    let mut k = j + 2;
                    if self.s.at(j + 1) == 117 {
                        while k < self.s.len() && k < j + 6 && unicode::hex_digit(self.s.at(k)) {
                            k += 1
                        }
                    }
                    self.emit(ESCAPE, j, k);
                    run = k;
                    j = k;
                }
                _ => j += 1,
            }
        }
        self.emit(STRING, run, j)
    }

    fn character(&mut self, i: usize) -> usize {
        if i + 1 >= self.s.len() {
            return self.emit(STRING, i, self.s.len());
        }
        let (_, width) = self.s.point(i + 1);
        let mut j = i + 1 + width;
        if unicode::letter(self.s.at(i + 1)) {
            while j < self.s.len()
                && (unicode::letter(self.s.at(j)) || unicode::digit(self.s.at(j)))
            {
                j += 1
            }
        }
        self.emit(STRING, i, j)
    }

    fn dispatch(&mut self, i: usize) -> usize {
        let j = match self.s.at(i + 1) {
            34 => {
                let mut j = i + 2;
                while j < self.s.len() && self.s.at(j) != 34 {
                    j += if self.s.at(j) == 92 { 2 } else { 1 }
                }
                self.emit(STRING, i, (j + 1).min(self.s.len()))
            }
            95 => self.emit(COMMENT, i, i + 2),
            35 | 58 => self.emit(CONSTANT, i, self.symbol_end(i + 2)),
            40 => {
                self.head = true;
                return i + 2;
            }
            c if unicode::letter(c) => self.emit(TYPE, i, self.symbol_end(i + 1)),
            _ => return i + 1,
        };
        self.plain_state(j)
    }

    fn metadata(&mut self, i: usize) -> usize {
        let c = self.s.at(i + 1);
        if c == 58 {
            self.emit(CONSTANT, i, self.symbol_end(i + 2))
        } else if i + 1 < self.s.len() && !terminator(c) {
            self.emit(TYPE, i, self.symbol_end(i + 1))
        } else {
            i + 1
        }
    }

    fn symbol(&mut self, i: usize) -> usize {
        let j = self.symbol_end(i);
        let c = self.s.at(i);
        if unicode::digit(c)
            || (matches!(c, 43 | 45) && j > i + 1 && unicode::digit(self.s.at(i + 1)))
        {
            self.emit(NUMBER, i, j);
            return self.plain_state(j);
        }
        let mut buf = [0; 20];
        let word = self.s.ascii(i, j, &mut buf).unwrap_or("");
        let is_def = j >= i + 3 && self.s.starts(i, "def");
        let color = if matches!(word, "nil" | "true" | "false") {
            CONSTANT
        } else if self.pending_name != 0 {
            self.pending_name
        } else if self.head && (special(word) || is_def) {
            KEYWORD
        } else {
            let slash = (i..j).find(|&k| self.s.at(k) == 47);
            if (!self.head || slash.is_none()) && self.is_class_name(i, j, slash) {
                TYPE
            } else if self.head {
                FUNCTION
            } else {
                0
            }
        };
        let definer = self.head && (is_def || matches!(word, "ns" | "in-ns"));
        self.emit(color, i, j);
        self.head = false;
        self.pending_name = if definer {
            if matches!(
                word,
                "ns" | "in-ns"
                    | "defprotocol"
                    | "defrecord"
                    | "deftype"
                    | "definterface"
                    | "defstruct"
            ) {
                TYPE
            } else {
                FUNCTION
            }
        } else {
            0
        };
        j
    }

    fn is_class_name(&self, i: usize, j: usize, slash: Option<usize>) -> bool {
        let mut end = slash.filter(|&k| k > i).unwrap_or(j);
        if self.s.at(end - 1) == 46 {
            end -= 1
        }
        let last = (i..end).rfind(|&k| self.s.at(k) == 46).map_or(i, |k| k + 1);
        last < end && unicode::upper(self.s.at(last))
    }
}

fn special(word: &str) -> bool {
    matches!(
        word,
        "def"
            | "if"
            | "do"
            | "let"
            | "quote"
            | "var"
            | "fn"
            | "loop"
            | "recur"
            | "throw"
            | "try"
            | "catch"
            | "finally"
            | "monitor-enter"
            | "monitor-exit"
            | "new"
            | "set!"
            | "."
            | "letfn"
            | "let*"
            | "fn*"
            | "loop*"
            | "case"
            | "cond"
            | "condp"
            | "cond->"
            | "cond->>"
            | "some->"
            | "some->>"
            | "->"
            | "->>"
            | "as->"
            | "when"
            | "when-not"
            | "when-let"
            | "when-some"
            | "when-first"
            | "if-let"
            | "if-not"
            | "if-some"
            | "and"
            | "or"
            | "not"
            | "doto"
            | "dotimes"
            | "doseq"
            | "for"
            | "while"
            | "binding"
            | "with-open"
            | "with-redefs"
            | "locking"
            | "delay"
            | "future"
            | "ns"
            | "in-ns"
            | "require"
            | "import"
            | "use"
            | "refer"
            | "reify"
            | "proxy"
            | "extend-type"
            | "extend-protocol"
            | "comment"
            | "assert"
    )
}
