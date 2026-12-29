//! JSON text from a type.
//!
//! The writer of `serde_json` is generic, so the compiler makes it anew in each crate that writes
//! a type, for size and not for speed. This one is a plain type: its loops exist once, in this
//! crate, and this crate is compiled for speed. The text is the same, byte for byte.

use serde::{
    Serialize, Serializer,
    ser::{
        Error as _, SerializeMap, SerializeSeq, SerializeStruct, SerializeStructVariant,
        SerializeTuple, SerializeTupleStruct, SerializeTupleVariant,
    },
};
use serde_json::{Error, Result};
use std::fmt::{self, Display, Write as _};

/// The JSON text of `value`, as `serde_json::to_string` writes it.
pub fn to_string(value: &(impl Serialize + ?Sized)) -> Result<String> {
    text(to_vec(value)?)
}

/// The same as bytes.
pub fn to_vec(value: &(impl Serialize + ?Sized)) -> Result<Vec<u8>> {
    let mut out = Vec::with_capacity(128);
    append(&mut out, value)?;
    Ok(out)
}

/// The same bytes, and how deep their lists and objects nest.
pub fn nested(value: &(impl Serialize + ?Sized)) -> Result<(Vec<u8>, usize)> {
    let mut out = Vec::with_capacity(128);
    let mut json = Json::new(Out::Text(&mut out), Style::Plain);
    value.serialize(&mut json)?;
    let deepest = json.deepest;
    Ok((out, deepest))
}

/// Write the text behind the bytes of `out`. After an error a part of it stays there.
pub fn append(out: &mut Vec<u8>, value: &(impl Serialize + ?Sized)) -> Result<()> {
    write(out, value, Style::Plain)
}

/// Give the text to `piece`, a few bytes at a time.
pub fn in_pieces(value: &(impl Serialize + ?Sized), piece: &mut dyn FnMut(&[u8])) -> Result<()> {
    value.serialize(&mut Json::new(Out::Pieces(piece), Style::Plain))
}

/// The UTF-16 units of the texts in `value`, without its keys. `None` when there are more than
/// `most`.
pub fn text_units(value: &(impl Serialize + ?Sized), most: usize) -> Option<usize> {
    let mut left = most;
    let read = value.serialize(&mut Json::new(Out::Units(&mut left), Style::Plain));
    read.is_ok().then(|| most.saturating_sub(left))
}

pub(crate) fn canonical(value: &(impl Serialize + ?Sized)) -> Result<String> {
    let mut out = Vec::with_capacity(128);
    write(&mut out, value, Style::Canonical)?;
    text(out)
}

fn text(bytes: Vec<u8>) -> Result<String> {
    String::from_utf8(bytes).map_err(Error::custom)
}

fn write(out: &mut Vec<u8>, value: &(impl Serialize + ?Sized), style: Style) -> Result<()> {
    value.serialize(&mut Json::new(Out::Text(out), style))
}

/// The bytes of the text, without the text itself. `usize::MAX` for a type that is no JSON.
pub(crate) fn length(value: &(impl Serialize + ?Sized), style: Style) -> usize {
    let mut length = 0;
    let written = value.serialize(&mut Json::new(Out::Length(&mut length), style));
    written.map_or(usize::MAX, |()| length)
}

#[derive(Clone, Copy, Eq, PartialEq)]
pub(crate) enum Style {
    Plain,
    /// The wire style: ASCII only, `/` with an escape, and floating values as `wire_double` has
    /// them.
    Canonical,
}

enum Out<'a> {
    Text(&'a mut Vec<u8>),
    Length(&'a mut usize),
    Pieces(&'a mut dyn FnMut(&[u8])),
    /// Only a count: how many more UTF-16 units the texts may have.
    Units(&'a mut usize),
}

/// What the next value is.
#[derive(Clone, Copy, Eq, PartialEq)]
enum Place {
    Value,
    /// The key of an object: a text, or a value in quotes.
    Key,
    /// The digits of a `serde_json::Number`.
    Digits,
}

struct Json<'a> {
    out: Out<'a>,
    style: Style,
    place: Place,
    /// The open lists and objects around the next value.
    level: usize,
    /// The most of them at one time.
    deepest: usize,
}

/// The name that `serde_json` gives the struct of a number with all of its digits.
const NUMBER: &str = "$serde_json::private::Number";

/// The bytes that one step reads. Plain arithmetic does all of them at once: the release build
/// links for size, and there the compiler makes no vector code from a loop over bytes.
const WORD: usize = 8;
/// The highest bit of each byte. A mask has it for each byte that it means.
const HIGH: u64 = each(0x80);

/// The byte at each place of a word.
const fn each(byte: u8) -> u64 {
    u64::from_le_bytes([byte; WORD])
}

/// The bytes below `limit`, which is at most 0x80. No byte changes its neighbour.
const fn below(word: u64, limit: u8) -> u64 {
    !((word & !HIGH).wrapping_add(each(0x80_u8.wrapping_sub(limit))) | word) & HIGH
}

const fn is(word: u64, byte: u8) -> u64 {
    below(word ^ each(byte), 1)
}

/// The bytes that need an escape.
const fn specials<const CANONICAL: bool>(word: u64) -> u64 {
    let plain = below(word, b' ') | is(word, b'"') | is(word, b'\\');
    if CANONICAL {
        plain | is(word, b'/') | (word & HIGH)
    } else {
        plain
    }
}

/// The bytes that the escapes of a word add to its eight, and the bytes that they save.
const fn extra<const CANONICAL: bool>(word: u64, special: u64) -> (u32, u32) {
    // `\b`, `\t`, `\n`, `\f` and `\r` take two bytes, each other control byte takes six.
    let short = below(word, 0x0e) & !below(word, 0x08) & !is(word, 0x0b);
    let long = below(word, b' ') & !short;
    let ascii = (special & !word)
        .count_ones()
        .saturating_add(long.count_ones().saturating_mul(4));
    if !CANONICAL {
        return (ascii, 0);
    }
    // The first byte of a letter pays for all of them: `\uXXXX`, and two of these for a letter
    // outside the basic plane. The other bytes take nothing.
    let first = word & (word << 1) & HIGH;
    let wide = first & (word << 2) & (word << 3);
    let units = first.count_ones().saturating_add(wide.count_ones());
    let more = ascii.saturating_add(units.saturating_mul(6));
    (more, (word & HIGH).count_ones())
}

fn text_length<const CANONICAL: bool>(text: &str) -> usize {
    let (words, tail) = text.as_bytes().as_chunks();
    // The sum never goes below zero: a letter pays with its first byte.
    let add = |sum: usize, word: [u8; WORD]| {
        let word = u64::from_le_bytes(word);
        let special = specials::<CANONICAL>(word);
        if special == 0 {
            return sum;
        }
        let (more, less) = extra::<CANONICAL>(word, special);
        sum.saturating_add(count(more)).saturating_sub(count(less))
    };
    let sum = words.iter().fold(text.len(), |sum, word| add(sum, *word));
    add(sum, padded(tail))
}

/// The bits of one word, so the number always fits.
fn count(bits: u32) -> usize {
    usize::try_from(bits).unwrap_or_default()
}

/// Less than a word, with blanks behind it.
fn padded(tail: &[u8]) -> [u8; WORD] {
    let mut word = [b' '; WORD];
    word.iter_mut().zip(tail).for_each(|(to, from)| *to = *from);
    word
}

/// The bytes before the first one that needs an escape.
fn clean<const CANONICAL: bool>(bytes: &[u8]) -> usize {
    let first = |word: [u8; WORD]| {
        let special = specials::<CANONICAL>(u64::from_le_bytes(word));
        (special != 0).then_some(count(special.trailing_zeros() / u8::BITS))
    };
    let (words, tail) = bytes.as_chunks();
    for (at, word) in words.iter().enumerate() {
        if let Some(inside) = first(*word) {
            return at.saturating_mul(WORD).saturating_add(inside);
        }
    }
    let start = bytes.len().saturating_sub(tail.len());
    first(padded(tail)).map_or(bytes.len(), |inside| start.saturating_add(inside))
}

fn put_text<const CANONICAL: bool>(text: &str, mut put: impl FnMut(&[u8])) {
    let mut rest = text.as_bytes();
    loop {
        let at = clean::<CANONICAL>(rest);
        let (run, special) = rest.split_at_checked(at).unwrap_or((rest, &[]));
        put(run);
        if special.is_empty() {
            return;
        }
        rest = put_escape(special, &mut put);
    }
}

/// Write the first letter with an escape. The rest of the text.
fn put_escape<'a>(text: &'a [u8], put: &mut impl FnMut(&[u8])) -> &'a [u8] {
    let Some((&byte, rest)) = text.split_first() else {
        return text;
    };
    let short = match byte {
        b'"' | b'\\' | b'/' => byte,
        0x08 => b'b',
        0x0c => b'f',
        b'\n' => b'n',
        b'\r' => b'r',
        b'\t' => b't',
        _ => {
            let size = match byte {
                0xf0.. => 4,
                0xe0.. => 3,
                0xc0.. => 2,
                _ => 1,
            };
            let (letter, rest) = text.split_at_checked(size).unwrap_or((text, &[]));
            let letter = str::from_utf8(letter).unwrap_or_default();
            for unit in letter.encode_utf16() {
                let [a, b, c, d] = [12, 8, 4, 0].map(|shift| hex(unit >> shift));
                put(&[b'\\', b'u', a, b, c, d]);
            }
            return rest;
        }
    };
    put(&[b'\\', short]);
    rest
}

/// The last hexadecimal digit.
fn hex(value: u16) -> u8 {
    let digit = usize::from(value & 0xf);
    b"0123456789abcdef".get(digit).copied().unwrap_or(b'0')
}

impl<'a> Json<'a> {
    fn new(out: Out<'a>, style: Style) -> Self {
        Self {
            out,
            style,
            place: Place::Value,
            level: 0,
            deepest: 0,
        }
    }

    const fn enter(&mut self, levels: usize) {
        self.level = self.level.saturating_add(levels);
        if self.deepest < self.level {
            self.deepest = self.level;
        }
    }

    const fn leave(&mut self, levels: usize) {
        self.level = self.level.saturating_sub(levels);
    }

    /// Text that needs no escape.
    fn raw(&mut self, text: &str) {
        match &mut self.out {
            Out::Text(out) => out.extend_from_slice(text.as_bytes()),
            Out::Length(length) => **length = length.saturating_add(text.len()),
            Out::Pieces(piece) => piece(text.as_bytes()),
            Out::Units(_) => {}
        }
    }

    /// The inner part of a text in quotes.
    fn escaped(&mut self, text: &str) {
        match (&mut self.out, self.style) {
            (Out::Text(out), Style::Plain) => {
                put_text::<false>(text, |bytes| out.extend_from_slice(bytes));
            }
            (Out::Text(out), Style::Canonical) => {
                put_text::<true>(text, |bytes| out.extend_from_slice(bytes));
            }
            (Out::Pieces(piece), Style::Plain) => put_text::<false>(text, piece),
            (Out::Pieces(piece), Style::Canonical) => put_text::<true>(text, piece),
            (Out::Length(length), style) => {
                let more = match style {
                    Style::Plain => text_length::<false>(text),
                    Style::Canonical => text_length::<true>(text),
                };
                **length = length.saturating_add(more);
            }
            (Out::Units(_), _) => {}
        }
    }

    fn text(&mut self, text: &str) {
        self.raw("\"");
        self.escaped(text);
        self.raw("\"");
    }

    /// A key and its colon.
    fn key(&mut self, key: &str, is_first: bool) {
        if !is_first {
            self.raw(",");
        }
        self.text(key);
        self.raw(":");
    }

    /// A value without letters outside ASCII. The key of an object has quotes around it.
    fn plain(&mut self, text: &str) {
        if self.place == Place::Key {
            self.raw("\"");
            self.raw(text);
            self.raw("\"");
        } else {
            self.raw(text);
        }
    }

    fn whole(&mut self, value: u128, is_negative: bool) {
        // The largest one has 39 digits.
        let mut digits = [b'0'; 40];
        let mut start = digits.len();
        let mut left = value;
        for (at, digit) in digits.iter_mut().enumerate().rev() {
            // Most numbers fit 64 bits, and a division of these is much faster.
            let last = if let Ok(small) = u64::try_from(left) {
                left = u128::from(small / 10);
                small % 10
            } else {
                let last = left % 10;
                left /= 10;
                last.try_into().unwrap_or_default()
            };
            *digit = b'0'.saturating_add(last.try_into().unwrap_or_default());
            start = at;
            if left == 0 {
                break;
            }
        }
        if is_negative {
            start = start.saturating_sub(1);
            if let Some(sign) = digits.get_mut(start) {
                *sign = b'-';
            }
        }
        let digits = digits.get(start..).unwrap_or_default();
        self.plain(str::from_utf8(digits).unwrap_or_default());
    }

    fn signed(&mut self, value: i128) {
        self.whole(value.unsigned_abs(), value.is_negative());
    }

    /// The digits of a number that keeps them.
    fn digits(&mut self, text: &str) {
        // The wire style writes a decimal that fits binary64 from its value, and leaves others.
        if self.style == Style::Canonical
            && text.contains(['.', 'e', 'E'])
            && let Some(value) = text.parse().ok().filter(|value: &f64| value.is_finite())
        {
            self.raw(&crate::wire::wire_double(value));
        } else {
            self.raw(text);
        }
    }

    fn float(&mut self, finite: Option<f64>, plain: impl FnOnce() -> Result<String>) -> Result<()> {
        let text = match (finite, self.style) {
            (None, _) if self.place == Place::Key => {
                return Err(Error::custom("float key must be finite"));
            }
            (None, _) => "null".to_owned(),
            (Some(value), Style::Canonical) => crate::wire::wire_double(value),
            (Some(_), Style::Plain) => plain()?,
        };
        self.plain(&text);
        Ok(())
    }

    /// A list, an object or `null` cannot be a key.
    fn needs_value(&self) -> Result<()> {
        if self.place == Place::Value {
            Ok(())
        } else {
            Err(Error::custom("key must be a string"))
        }
    }

    /// Open the object of an enum variant and write its key.
    fn variant(&mut self, name: &str) -> Result<()> {
        self.needs_value()?;
        self.raw("{");
        self.key(name, true);
        Ok(())
    }
}

/// A list or an object that is open.
struct Open<'a, 'o> {
    json: &'a mut Json<'o>,
    is_first: bool,
    /// One bracket for each level that it closes.
    end: &'static str,
}

impl<'a, 'o> Open<'a, 'o> {
    fn new(json: &'a mut Json<'o>, start: &str, end: &'static str) -> Self {
        json.raw(start);
        json.enter(end.len());
        Self {
            json,
            is_first: true,
            end,
        }
    }

    fn next(&mut self) -> &mut Json<'o> {
        if !std::mem::take(&mut self.is_first) {
            self.json.raw(",");
        }
        self.json
    }

    fn field(&mut self, key: &str) -> &mut Json<'o> {
        let is_first = std::mem::take(&mut self.is_first);
        self.json.key(key, is_first);
        self.json
    }

    fn close(self) {
        self.json.place = Place::Value;
        self.json.leave(self.end.len());
        self.json.raw(self.end);
    }
}

impl<'a, 'o> Serializer for &'a mut Json<'o> {
    type Ok = ();
    type Error = Error;
    type SerializeSeq = Open<'a, 'o>;
    type SerializeTuple = Open<'a, 'o>;
    type SerializeTupleStruct = Open<'a, 'o>;
    type SerializeTupleVariant = Open<'a, 'o>;
    type SerializeMap = Open<'a, 'o>;
    type SerializeStruct = Open<'a, 'o>;
    type SerializeStructVariant = Open<'a, 'o>;

    fn serialize_bool(self, value: bool) -> Result<()> {
        self.plain(if value { "true" } else { "false" });
        Ok(())
    }
    fn serialize_i8(self, value: i8) -> Result<()> {
        self.serialize_i128(value.into())
    }
    fn serialize_i16(self, value: i16) -> Result<()> {
        self.serialize_i128(value.into())
    }
    fn serialize_i32(self, value: i32) -> Result<()> {
        self.serialize_i128(value.into())
    }
    fn serialize_i64(self, value: i64) -> Result<()> {
        self.serialize_i128(value.into())
    }
    fn serialize_i128(self, value: i128) -> Result<()> {
        self.signed(value);
        Ok(())
    }
    fn serialize_u8(self, value: u8) -> Result<()> {
        self.serialize_u128(value.into())
    }
    fn serialize_u16(self, value: u16) -> Result<()> {
        self.serialize_u128(value.into())
    }
    fn serialize_u32(self, value: u32) -> Result<()> {
        self.serialize_u128(value.into())
    }
    fn serialize_u64(self, value: u64) -> Result<()> {
        self.serialize_u128(value.into())
    }
    fn serialize_u128(self, value: u128) -> Result<()> {
        self.whole(value, false);
        Ok(())
    }
    fn serialize_f32(self, value: f32) -> Result<()> {
        // The shortest text of the narrow value, not the digits of its binary64 form.
        let wide = || value.to_string().parse().unwrap_or(f64::from(value));
        self.float(value.is_finite().then(wide), || {
            serde_json::to_string(&value)
        })
    }
    fn serialize_f64(self, value: f64) -> Result<()> {
        self.float(Some(value).filter(|value| value.is_finite()), || {
            serde_json::to_string(&value)
        })
    }
    fn serialize_char(self, value: char) -> Result<()> {
        self.serialize_str(value.encode_utf8(&mut [0; 4]))
    }
    fn serialize_str(self, value: &str) -> Result<()> {
        match (self.place, &mut self.out) {
            (Place::Digits, _) => self.digits(value),
            (Place::Value, Out::Units(left)) => {
                let units = value.encode_utf16().take(left.saturating_add(1)).count();
                **left = left
                    .checked_sub(units)
                    .ok_or_else(|| Error::custom("more text than the limit"))?;
            }
            (Place::Value | Place::Key, _) => self.text(value),
        }
        Ok(())
    }
    fn serialize_bytes(self, value: &[u8]) -> Result<()> {
        self.needs_value()?;
        self.collect_seq(value)
    }
    fn serialize_unit(self) -> Result<()> {
        self.needs_value()?;
        self.raw("null");
        Ok(())
    }
    fn serialize_unit_struct(self, _: &'static str) -> Result<()> {
        self.serialize_unit()
    }
    fn serialize_unit_variant(self, _: &'static str, _: u32, name: &'static str) -> Result<()> {
        self.serialize_str(name)
    }
    fn serialize_newtype_struct<T: Serialize + ?Sized>(
        self,
        _: &'static str,
        value: &T,
    ) -> Result<()> {
        value.serialize(self)
    }
    fn serialize_newtype_variant<T: Serialize + ?Sized>(
        self,
        _: &'static str,
        _: u32,
        name: &'static str,
        value: &T,
    ) -> Result<()> {
        self.variant(name)?;
        self.enter(1);
        value.serialize(&mut *self)?;
        self.leave(1);
        self.raw("}");
        Ok(())
    }
    fn serialize_none(self) -> Result<()> {
        self.serialize_unit()
    }
    fn serialize_some<T: Serialize + ?Sized>(self, value: &T) -> Result<()> {
        value.serialize(self)
    }
    fn serialize_seq(self, _: Option<usize>) -> Result<Open<'a, 'o>> {
        self.needs_value()?;
        Ok(Open::new(self, "[", "]"))
    }
    fn serialize_tuple(self, length: usize) -> Result<Open<'a, 'o>> {
        self.serialize_seq(Some(length))
    }
    fn serialize_tuple_struct(self, _: &'static str, length: usize) -> Result<Open<'a, 'o>> {
        self.serialize_seq(Some(length))
    }
    fn serialize_tuple_variant(
        self,
        _: &'static str,
        _: u32,
        name: &'static str,
        _: usize,
    ) -> Result<Open<'a, 'o>> {
        self.variant(name)?;
        Ok(Open::new(self, "[", "]}"))
    }
    fn serialize_map(self, _: Option<usize>) -> Result<Open<'a, 'o>> {
        self.needs_value()?;
        Ok(Open::new(self, "{", "}"))
    }
    fn serialize_struct(self, name: &'static str, _: usize) -> Result<Open<'a, 'o>> {
        self.needs_value()?;
        if name == NUMBER {
            self.place = Place::Digits;
            return Ok(Open::new(self, "", ""));
        }
        Ok(Open::new(self, "{", "}"))
    }
    fn serialize_struct_variant(
        self,
        _: &'static str,
        _: u32,
        name: &'static str,
        _: usize,
    ) -> Result<Open<'a, 'o>> {
        self.variant(name)?;
        Ok(Open::new(self, "{", "}}"))
    }
    fn collect_str<T: Display + ?Sized>(self, value: &T) -> Result<()> {
        if self.place == Place::Digits {
            self.digits(&value.to_string());
            return Ok(());
        }
        if matches!(self.out, Out::Units(_)) {
            return self.serialize_str(&value.to_string());
        }
        self.raw("\"");
        let written = write!(Escaped(self), "{value}");
        self.raw("\"");
        written.map_err(|_| Error::custom("a value refused to be a text"))
    }
}

/// Takes the parts of a text.
struct Escaped<'a, 'o>(&'a mut Json<'o>);

impl fmt::Write for Escaped<'_, '_> {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        self.0.escaped(text);
        Ok(())
    }
}

impl SerializeSeq for Open<'_, '_> {
    type Ok = ();
    type Error = Error;
    fn serialize_element<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<()> {
        value.serialize(self.next())
    }
    fn end(self) -> Result<()> {
        self.close();
        Ok(())
    }
}

impl SerializeTuple for Open<'_, '_> {
    type Ok = ();
    type Error = Error;
    fn serialize_element<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<()> {
        value.serialize(self.next())
    }
    fn end(self) -> Result<()> {
        self.close();
        Ok(())
    }
}

impl SerializeTupleStruct for Open<'_, '_> {
    type Ok = ();
    type Error = Error;
    fn serialize_field<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<()> {
        value.serialize(self.next())
    }
    fn end(self) -> Result<()> {
        self.close();
        Ok(())
    }
}

impl SerializeTupleVariant for Open<'_, '_> {
    type Ok = ();
    type Error = Error;
    fn serialize_field<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<()> {
        value.serialize(self.next())
    }
    fn end(self) -> Result<()> {
        self.close();
        Ok(())
    }
}

impl SerializeMap for Open<'_, '_> {
    type Ok = ();
    type Error = Error;
    fn serialize_key<T: Serialize + ?Sized>(&mut self, key: &T) -> Result<()> {
        let json = self.next();
        json.place = Place::Key;
        key.serialize(&mut *json)?;
        json.place = Place::Value;
        Ok(())
    }
    fn serialize_value<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<()> {
        self.json.raw(":");
        value.serialize(&mut *self.json)
    }
    fn end(self) -> Result<()> {
        self.close();
        Ok(())
    }
}

impl SerializeStruct for Open<'_, '_> {
    type Ok = ();
    type Error = Error;
    fn serialize_field<T: Serialize + ?Sized>(
        &mut self,
        key: &'static str,
        value: &T,
    ) -> Result<()> {
        if self.json.place == Place::Digits {
            return value.serialize(&mut *self.json);
        }
        value.serialize(self.field(key))
    }
    fn end(self) -> Result<()> {
        self.close();
        Ok(())
    }
}

impl SerializeStructVariant for Open<'_, '_> {
    type Ok = ();
    type Error = Error;
    fn serialize_field<T: Serialize + ?Sized>(
        &mut self,
        key: &'static str,
        value: &T,
    ) -> Result<()> {
        value.serialize(self.field(key))
    }
    fn end(self) -> Result<()> {
        self.close();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::wire::{canonical_json_len, canonical_json_str, json_len};
    use serde_json::{Value, json};
    use std::collections::{BTreeMap, HashMap};

    fn levels(value: &Value) -> usize {
        let inner = |deepest: Option<usize>| deepest.unwrap_or_default() + 1;
        match value {
            Value::Array(items) => inner(items.iter().map(levels).max()),
            Value::Object(fields) => inner(fields.values().map(levels).max()),
            Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => 0,
        }
    }

    /// All forms of the writer against `serde_json`.
    fn check(value: &(impl Serialize + ?Sized)) {
        let plain = serde_json::to_string(value).unwrap();
        assert_eq!(to_string(value).unwrap(), plain);
        assert_eq!(json_len(value), plain.len());
        let mut behind = b"start ".to_vec();
        append(&mut behind, value).unwrap();
        assert_eq!(behind, format!("start {plain}").into_bytes());
        let deepest = levels(&serde_json::from_str(&plain).unwrap());
        assert_eq!(
            nested(value).unwrap(),
            (plain.clone().into_bytes(), deepest)
        );
        let mut pieces = Vec::new();
        in_pieces(value, &mut |piece| pieces.extend_from_slice(piece)).unwrap();
        assert_eq!(pieces, plain.into_bytes());

        let wire = canonical_json_str(value);
        assert_eq!(canonical_json_len(value), wire.len());
        assert!(wire.is_ascii());
    }

    #[test]
    fn each_kind_of_value_has_the_text_of_serde_json() {
        #[derive(Serialize)]
        struct Unit;
        #[derive(Serialize)]
        struct New(f32);
        #[derive(Serialize)]
        enum Kind {
            Unit,
            New(Option<char>),
            Tuple(i8, u128),
            Struct { x: i128, y: () },
            Empty {},
        }
        #[derive(Serialize)]
        #[serde(tag = "type")]
        enum Tagged {
            A { list: Vec<Kind> },
        }
        #[derive(Serialize)]
        struct All<'a> {
            whole: (i8, i16, i32, i64, u8, u16, u32, u64),
            float: [f64; 7],
            narrow: New,
            unit: Unit,
            tagged: Tagged,
            #[serde(skip_serializing_if = "Option::is_none")]
            absent: Option<u8>,
            by_number: BTreeMap<i64, bool>,
            by_bool: BTreeMap<bool, [u8; 0]>,
            by_char: BTreeMap<char, u128>,
            shown: std::net::IpAddr,
            #[serde(flatten)]
            tree: &'a Value,
        }
        let digits = "[1.50, -0.0, 1E+400, 123456789012345678901234567890, 0.1e-7]";
        let tree = json!({
            "digits": serde_json::from_str::<Value>(digits).unwrap(),
            "empty": [{}, [], ""], "a\"/\\\n": null
        });
        let list = vec![
            Kind::Unit,
            Kind::New(Some('/')),
            Kind::New(None),
            Kind::Tuple(-1, u128::MAX),
            Kind::Struct {
                x: i128::MIN,
                y: (),
            },
            Kind::Empty {},
        ];
        check(&All {
            whole: (i8::MIN, -1, 0, i64::MIN, u8::MAX, 10, 9, u64::MAX),
            float: [0.1, -0.0, 1e300, 1e-7, 3.0, f64::NAN, f64::INFINITY],
            narrow: New(0.1),
            unit: Unit,
            tagged: Tagged::A { list },
            absent: None,
            by_number: [(-7, true), (0, false)].into(),
            by_bool: [(true, [])].into(),
            by_char: [('"', 1), ('ł', 2)].into(),
            shown: "::1".parse().unwrap(),
            tree: &tree,
        });
    }

    #[test]
    fn each_letter_has_the_text_of_serde_json_at_each_place_of_a_word() {
        let ascii = (0..0x80).filter_map(char::from_u32);
        for mark in ascii.chain(['\u{80}', 'ł', '\u{2028}', '\u{ffff}', '😀']) {
            for before in 0..17 {
                check(&format!("{}{mark}{mark}ab{mark}", "x".repeat(before)));
            }
        }
    }

    #[test]
    fn a_key_that_is_no_text_is_an_error() {
        fn refused(value: &impl Serialize) {
            assert!(serde_json::to_string(value).is_err());
            assert!(to_string(value).is_err());
            assert_eq!(json_len(value), usize::MAX);
        }
        refused(&HashMap::from([(vec![1], 1)]));
        refused(&HashMap::from([(None::<u8>, 1)]));
        refused(&HashMap::from([(BTreeMap::from([(1, 2)]), 1)]));
        refused(&HashMap::from([((), 1)]));
    }

    /// JavaScript counts a character beyond U+FFFF twice. Keys and numbers are no text.
    #[test]
    fn the_units_of_the_texts_have_a_limit() {
        let value = json!({"key": "ab", "rows": ["ż", "𝄞", 12, true, null, {"other": ""}]});
        assert_eq!(text_units(&value, usize::MAX), Some(5));
        assert_eq!(text_units(&value, 5), Some(5));
        assert_eq!(text_units(&value, 4), None);
        assert_eq!(text_units(&json!([1, false]), 0), Some(0));
        // A map can have numbers as keys.
        assert_eq!(text_units(&BTreeMap::from([(7, "x")]), 1), Some(1));
    }
}
