//! Decimal arithmetic for JSON numbers. Do not round through a binary float.
use serde_json::{Number, Value};
use std::cmp::Ordering;

struct Decimal {
    digits: Vec<u8>,
    exp: i64,
    negative: bool,
}

impl Decimal {
    fn new(n: &Number) -> Self {
        let text = n.to_string();
        let negative = text.starts_with('-');
        let text = text.trim_start_matches('-');
        let (mantissa, exp) = text.split_once(['e', 'E']).unwrap_or((text, "0"));
        let exp_cap = i64::MAX / 2;
        let exp = exp.parse::<i64>().unwrap_or_else(|_| {
            if exp.starts_with('-') {
                -exp_cap
            } else {
                exp_cap
            }
        });
        let fraction = mantissa.split_once('.').map_or(0, |(_, f)| f.len() as i64);
        let mut digits: Vec<_> = mantissa
            .bytes()
            .filter(u8::is_ascii_digit)
            .skip_while(|b| *b == b'0')
            .map(|b| b - b'0')
            .collect();
        let mut exp = exp.saturating_sub(fraction);
        while digits.last() == Some(&0) {
            digits.pop();
            exp = exp.saturating_add(1);
        }
        if digits.is_empty() {
            return Self {
                digits,
                exp: 0,
                negative: false,
            };
        }
        Self {
            digits,
            exp,
            negative,
        }
    }

    fn cmp(&self, other: &Self) -> Ordering {
        let positive = self.negative.cmp(&other.negative).reverse().then_with(|| {
            self.digits
                .is_empty()
                .cmp(&other.digits.is_empty())
                .reverse()
        });
        if positive != Ordering::Equal || self.digits.is_empty() {
            return positive;
        }
        let magnitude = self
            .exp
            .saturating_add(self.digits.len() as i64)
            .cmp(&other.exp.saturating_add(other.digits.len() as i64))
            .then_with(|| self.digits.cmp(&other.digits));
        if self.negative {
            magnitude.reverse()
        } else {
            magnitude
        }
    }
}

pub(crate) fn cmp(a: &Number, b: &Number) -> Ordering {
    if let (Some(a), Some(b)) = (a.as_i64(), b.as_i64()) {
        return a.cmp(&b);
    }
    Decimal::new(a).cmp(&Decimal::new(b))
}

// The reader reads decimal and exponent tokens as doubles. Use the wire
// decimal-point and exponent conventions in messages, not in comparisons.
pub(crate) fn wording(n: &Number) -> String {
    let source = n.to_string();
    if !source.contains(['.', 'e', 'E']) {
        return source;
    }
    let Ok(value) = source.parse::<f64>() else {
        return source;
    };
    if !value.is_finite() {
        return if value.is_sign_negative() {
            "-Infinity"
        } else {
            "Infinity"
        }
        .to_owned();
    }
    let magnitude = value.abs();
    if magnitude == 0.0 || (0.001..10_000_000.0).contains(&magnitude) {
        let mut text = value.to_string();
        if !text.contains('.') {
            text.push_str(".0");
        }
        return text;
    }
    let text = format!("{value:e}");
    let Some((mantissa, exponent)) = text.split_once('e') else {
        return text;
    };
    let fraction = if mantissa.contains('.') { "" } else { ".0" };
    format!("{mantissa}{fraction}E{exponent}")
}

pub(crate) fn integer(n: &Number) -> bool {
    n.as_i64().is_some() || n.as_u64().is_some() || Decimal::new(n).exp >= 0
}

pub(crate) fn equal(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Number(a), Value::Number(b)) => cmp(a, b).is_eq(),
        (Value::Array(a), Value::Array(b)) => {
            a.len() == b.len() && a.iter().zip(b).all(|(a, b)| equal(a, b))
        }
        (Value::Object(a), Value::Object(b)) => {
            a.len() == b.len() && a.iter().all(|(k, a)| b.get(k).is_some_and(|b| equal(a, b)))
        }
        _ => a == b,
    }
}

fn divide_small(digits: &mut Vec<u8>, base: u8) {
    let mut rem = 0;
    for digit in &mut *digits {
        let x = rem * 10 + *digit;
        *digit = x / base;
        rem = x % base;
    }
    if digits.first() == Some(&0) {
        digits.remove(0);
    }
}

// A decimal digit enters the remainder at each step. The previous remainder
// is below the divisor, so at most nine subtractions are needed for a digit.
fn divides(n: Vec<u8>, d: &[u8]) -> bool {
    if d == [1] {
        return true;
    }
    let mut rest = Vec::new();
    for digit in n {
        if !rest.is_empty() || digit != 0 {
            rest.push(digit);
        }
        while rest
            .len()
            .cmp(&d.len())
            .then_with(|| rest.as_slice().cmp(d))
            .is_ge()
        {
            let mut carry = 0i8;
            for (i, n) in rest.iter_mut().rev().enumerate() {
                let a = *n as i8
                    - d.get(d.len().wrapping_sub(i + 1)).copied().unwrap_or(0) as i8
                    - carry;
                carry = i8::from(a < 0);
                *n = (a + 10 * carry) as u8;
            }
            let zeros = rest.iter().take_while(|d| **d == 0).count();
            rest.drain(..zeros);
        }
    }
    rest.is_empty()
}

pub(crate) fn multiple(n: &Number, d: &Number) -> bool {
    if let (Some(n), Some(d)) = (n.as_i64(), d.as_i64()) {
        return d > 0 && n % d == 0;
    }
    let n = Decimal::new(n);
    let mut d = Decimal::new(d);
    if d.negative || d.digits.is_empty() {
        return false;
    }
    if n.digits.is_empty() {
        return true;
    }
    if n.exp < d.exp {
        return false;
    }
    // The divisor has no trailing decimal zeros. Removing factors of two
    // and five spends the extra zeros without materializing the exponent.
    let zeros = n.exp.saturating_sub(d.exp);
    for base in [2, 5] {
        for _ in 0..zeros {
            if !d.digits.last().is_some_and(|last| last % base == 0) {
                break;
            }
            divide_small(&mut d.digits, base);
        }
    }
    divides(n.digits, &d.digits)
}
