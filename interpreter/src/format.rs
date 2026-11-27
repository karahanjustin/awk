// This file is part of the uutils awk package.
//
// For the full copyright and license information, please view the LICENSE
// files that was distributed with this source code.

//! `printf`-style formatting, as used by `sprintf`.
//!
//! Follows the gawk manual on
//! [control letters](https://www.gnu.org/software/gawk/manual/html_node/Control-Letters.html)
//! and [format modifiers](https://www.gnu.org/software/gawk/manual/html_node/Format-Modifiers.html),
//! which in turn follow ISO C `printf`. Strings are handled as bytes, like the
//! rest of the interpreter for now.

use crate::vm::types::Value;

/// An argument a format specification asked for is missing.
#[derive(Debug, PartialEq, Eq)]
pub struct NotEnoughArgs;

#[derive(Clone, Copy, Default)]
struct Spec {
    left: bool,
    plus: bool,
    space: bool,
    alt: bool,
    zero: bool,
    width: usize,
    precision: Option<usize>,
}

/// Formats `args` according to `fmt` and appends the result to `out`.
///
/// Unknown conversion letters and a lone trailing `%` are copied as they are.
///
/// # Errors
///
/// When the format needs more arguments than were given (gawk makes this
/// fatal).
pub fn format(fmt: &[u8], args: &[Value], out: &mut Vec<u8>) -> Result<(), NotEnoughArgs> {
    let mut next_arg = 0;
    let mut i = 0;

    while i < fmt.len() {
        let Some(pct) = fmt[i..].iter().position(|&b| b == b'%') else {
            out.extend_from_slice(&fmt[i..]);
            break;
        };
        out.extend_from_slice(&fmt[i..i + pct]);
        let start = i + pct;
        i = start + 1;

        if fmt.get(i) == Some(&b'%') {
            out.push(b'%');
            i += 1;
            continue;
        }

        let mut parser = SpecParser { fmt, pos: i, args, next_arg };
        let parsed = parser.parse()?;
        i = parser.pos;
        next_arg = parser.next_arg;

        let Some((spec, conv, arg)) = parsed else {
            // Unknown conversion or end of format: print the text as is.
            out.extend_from_slice(&fmt[start..i]);
            continue;
        };

        match conv {
            b'c' => format_char(spec, arg, out),
            b's' => format_str(spec, arg, out),
            b'd' | b'i' => format_int(spec, arg.to_num(), out),
            b'o' | b'u' | b'x' | b'X' => format_unsigned(spec, arg.to_num(), conv, out),
            b'e' | b'E' | b'f' | b'F' | b'g' | b'G' | b'a' | b'A' => {
                format_float(spec, arg.to_num(), conv, out);
            }
            _ => unreachable!("the parser only returns known conversions"),
        }
    }

    Ok(())
}

struct SpecParser<'f, 'v, 'a> {
    fmt: &'f [u8],
    pos: usize,
    args: &'v [Value<'a>],
    next_arg: usize,
}

impl<'v, 'a> SpecParser<'_, 'v, 'a> {
    /// Parses one specification after its `%`. Returns `None` when the
    /// conversion letter is unknown or missing.
    fn parse(&mut self) -> Result<Option<(Spec, u8, &'v Value<'a>)>, NotEnoughArgs> {
        let mut spec = Spec::default();
        let position = self.position();

        while let Some(&b) = self.fmt.get(self.pos) {
            match b {
                b'-' => spec.left = true,
                b'+' => spec.plus = true,
                b' ' => spec.space = true,
                b'#' => spec.alt = true,
                b'0' => spec.zero = true,
                // Thousands grouping; the C locale has none.
                b'\'' => {}
                _ => break,
            }
            self.pos += 1;
        }

        if self.fmt.get(self.pos) == Some(&b'*') {
            self.pos += 1;
            let width = self.star_arg()?.to_num().trunc();
            if width < 0. {
                spec.left = true;
            }
            spec.width = clamp_usize(width.abs());
        } else {
            spec.width = self.number().unwrap_or(0);
        }

        if self.fmt.get(self.pos) == Some(&b'.') {
            self.pos += 1;
            if self.fmt.get(self.pos) == Some(&b'*') {
                self.pos += 1;
                let precision = self.star_arg()?.to_num().trunc();
                // A negative precision is taken as if it were omitted.
                spec.precision = (precision >= 0.).then(|| clamp_usize(precision));
            } else {
                spec.precision = Some(self.number().unwrap_or(0));
            }
        }

        // Length modifiers mean nothing in awk.
        while matches!(self.fmt.get(self.pos), Some(b'h' | b'l' | b'L')) {
            self.pos += 1;
        }

        let Some(&conv) = self.fmt.get(self.pos) else {
            return Ok(None);
        };
        if !b"cdiouxXeEfFgGaAs".contains(&conv) {
            return Ok(None);
        }
        self.pos += 1;

        let arg = if let Some(n) = position {
            self.args.get(n - 1)
        } else {
            self.next_arg += 1;
            self.args.get(self.next_arg - 1)
        };
        arg.map(|arg| Some((spec, conv, arg))).ok_or(NotEnoughArgs)
    }

    /// A gawk `N$` argument position, if any.
    fn position(&mut self) -> Option<usize> {
        let save = self.pos;
        match self.number() {
            Some(n) if n > 0 && self.fmt.get(self.pos) == Some(&b'$') => {
                self.pos += 1;
                Some(n)
            }
            _ => {
                self.pos = save;
                None
            }
        }
    }

    /// The argument for a `*` width or precision, which may be `*N$`.
    fn star_arg(&mut self) -> Result<&'v Value<'a>, NotEnoughArgs> {
        let index = if let Some(n) = self.position() {
            n - 1
        } else {
            self.next_arg += 1;
            self.next_arg - 1
        };
        self.args.get(index).ok_or(NotEnoughArgs)
    }

    fn number(&mut self) -> Option<usize> {
        let digits = self.fmt[self.pos..]
            .iter()
            .take_while(|b| b.is_ascii_digit())
            .count();
        if digits == 0 {
            return None;
        }
        let n = self.fmt[self.pos..self.pos + digits]
            .iter()
            .fold(0usize, |n, &d| {
                n.saturating_mul(10).saturating_add(usize::from(d - b'0'))
            });
        self.pos += digits;
        Some(n)
    }
}

fn clamp_usize(n: f64) -> usize {
    if n >= usize::MAX as f64 {
        usize::MAX
    } else {
        n as usize
    }
}

/// Appends `body` padded to the spec width, on the left unless `-` was given.
fn pad(spec: Spec, body: &[u8], out: &mut Vec<u8>) {
    let fill = spec.width.saturating_sub(body.len());
    if !spec.left {
        out.resize(out.len() + fill, b' ');
    }
    out.extend_from_slice(body);
    if spec.left {
        out.resize(out.len() + fill, b' ');
    }
}

/// Appends `prefix` (sign, `0x`) and `digits`, padded to the spec width.
/// With the `0` flag the padding is zeros between the two.
fn pad_number(spec: Spec, zero_pad: bool, prefix: &[u8], digits: &[u8], out: &mut Vec<u8>) {
    let len = prefix.len() + digits.len();
    if zero_pad && !spec.left && spec.width > len {
        out.extend_from_slice(prefix);
        out.resize(out.len() + spec.width - len, b'0');
        out.extend_from_slice(digits);
    } else {
        pad(spec, &[prefix, digits].concat(), out);
    }
}

/// `%c`: a number is the character with that code, a string gives its first
/// character.
fn format_char(spec: Spec, arg: &Value, out: &mut Vec<u8>) {
    if arg.is_number() {
        // Byte-oriented like gawk in the C locale: the low byte of the code.
        let code = arg.to_num();
        let byte = if code.is_finite() {
            (code.trunc() as i64) as u8
        } else {
            0
        };
        pad(spec, &[byte], out);
    } else {
        let s = arg.to_bytes();
        pad(spec, s.get(..1).unwrap_or_default(), out);
    }
}

/// `%s`: the string value, truncated to the precision.
fn format_str(spec: Spec, arg: &Value, out: &mut Vec<u8>) {
    let s = arg.to_bytes();
    let end = spec.precision.map_or(s.len(), |p| p.min(s.len()));
    pad(spec, &s[..end], out);
}

const fn sign_prefix(spec: Spec, negative: bool) -> &'static [u8] {
    if negative {
        b"-"
    } else if spec.plus {
        b"+"
    } else if spec.space {
        b" "
    } else {
        b""
    }
}

/// Applies the integer precision (minimum digit count) to `digits`.
/// A zero precision with a zero value prints no digits at all.
fn int_digits(spec: Spec, digits: String) -> String {
    match spec.precision {
        Some(0) if digits == "0" => String::new(),
        Some(p) if p > digits.len() => format!("{}{digits}", "0".repeat(p - digits.len())),
        _ => digits,
    }
}

/// Decimal digits of the integral part of `n`, of any magnitude.
fn integral_digits(n: f64) -> String {
    let n = n.abs().trunc();
    if n < 1e18 {
        (n as u64).to_string()
    } else {
        format!("{n:.0}")
    }
}

/// `%d` and `%i`: the value truncated toward zero.
fn format_int(spec: Spec, n: f64, out: &mut Vec<u8>) {
    if !n.is_finite() {
        return format_float(spec, n, b'f', out);
    }
    let n = n.trunc();
    let digits = int_digits(spec, integral_digits(n));
    let prefix = sign_prefix(spec, n < 0.);
    pad_number(
        spec,
        spec.zero && spec.precision.is_none(),
        prefix,
        digits.as_bytes(),
        out,
    );
}

/// `%o`, `%u`, `%x` and `%X`: no sign; negative values wrap like C's
/// conversion to an unsigned 64-bit integer. Values that do not fit are
/// printed with `%g`.
fn format_unsigned(spec: Spec, n: f64, conv: u8, out: &mut Vec<u8>) {
    let n = n.trunc();
    if !n.is_finite() || n.abs() >= 18_446_744_073_709_551_616.0 {
        return format_float(spec, n, b'g', out);
    }
    let value = if n < 0. { (n as i64) as u64 } else { n as u64 };
    let digits = match conv {
        b'o' => format!("{value:o}"),
        b'u' => value.to_string(),
        b'x' => format!("{value:x}"),
        _ => format!("{value:X}"),
    };
    let mut digits = int_digits(spec, digits);
    let mut prefix: &[u8] = b"";
    if spec.alt {
        match conv {
            // `#` makes the first octal digit a zero.
            b'o' if !digits.starts_with('0') => digits.insert(0, '0'),
            b'x' if value != 0 => prefix = b"0x",
            b'X' if value != 0 => prefix = b"0X",
            _ => {}
        }
    }
    pad_number(
        spec,
        spec.zero && spec.precision.is_none(),
        prefix,
        digits.as_bytes(),
        out,
    );
}

/// `%e`, `%f`, `%g`, `%a` and their upper-case forms.
fn format_float(spec: Spec, n: f64, conv: u8, out: &mut Vec<u8>) {
    let upper = conv.is_ascii_uppercase();
    let prefix = sign_prefix(spec, n.is_sign_negative());

    if !n.is_finite() {
        let word: &[u8] = match (n.is_nan(), upper) {
            (true, false) => b"nan",
            (true, true) => b"NAN",
            (false, false) => b"inf",
            (false, true) => b"INF",
        };
        return pad(spec, &[prefix, word].concat(), out);
    }

    let n = n.abs();
    let (prefix, body) = match conv.to_ascii_lowercase() {
        b'f' => (prefix, fixed(n, spec.precision.unwrap_or(6), spec.alt)),
        b'e' => (prefix, exponent(n, spec.precision.unwrap_or(6), spec.alt)),
        b'g' => (prefix, general(n, spec.precision.unwrap_or(6), spec.alt)),
        _ => {
            let hex = hex_float(n, spec.precision, spec.alt);
            let prefix: &[u8] = match prefix {
                b"-" => b"-0x",
                b"+" => b"+0x",
                b" " => b" 0x",
                _ => b"0x",
            };
            (prefix, hex)
        }
    };
    let (prefix, body) = if upper {
        (prefix.to_ascii_uppercase(), body.to_ascii_uppercase())
    } else {
        (prefix.to_vec(), body)
    };
    pad_number(spec, spec.zero, &prefix, body.as_bytes(), out);
}

/// `%f` digits of a non-negative finite `n`.
fn fixed(n: f64, precision: usize, alt: bool) -> String {
    let mut s = format!("{n:.precision$}");
    if alt && precision == 0 {
        s.push('.');
    }
    s
}

/// `%e` digits of a non-negative finite `n`: `d.ddde+XX`.
fn exponent(n: f64, precision: usize, alt: bool) -> String {
    let s = format!("{n:.precision$e}");
    let (mantissa, exp) = s.split_once('e').expect("`{:e}` always has an exponent");
    let exp: i32 = exp.parse().expect("`{:e}` exponent is an integer");
    let dot = if alt && precision == 0 { "." } else { "" };
    let sign = if exp < 0 { '-' } else { '+' };
    format!("{mantissa}{dot}e{sign}{:02}", exp.unsigned_abs())
}

/// `%g` digits of a non-negative finite `n`: `%e` or `%f`, whichever C picks
/// for the precision, without trailing zeros unless `#` was given.
fn general(n: f64, precision: usize, alt: bool) -> String {
    let p = precision.max(1);
    // The exponent `n` has once rounded to `p` significant digits.
    let x: i64 = if n == 0. {
        0
    } else {
        let s = format!("{n:.prec$e}", prec = p - 1);
        s.split_once('e')
            .and_then(|(_, e)| e.parse().ok())
            .unwrap_or(0)
    };

    let mut s = if (p as i64) > x && x >= -4 {
        fixed(n, (p as i64 - 1 - x) as usize, alt)
    } else {
        exponent(n, p - 1, alt)
    };
    if !alt {
        let (mantissa, exp) = match s.find('e') {
            Some(at) => s.split_at(at),
            None => (s.as_str(), ""),
        };
        if mantissa.contains('.') {
            let mantissa = mantissa.trim_end_matches('0').trim_end_matches('.');
            s = format!("{mantissa}{exp}");
        }
    }
    s
}

/// `%a` digits of a non-negative finite `n` after the `0x`: `h.hhhp+d`.
/// Without a precision, as many hex digits as needed to be exact.
fn hex_float(n: f64, precision: Option<usize>, alt: bool) -> String {
    const FRAC_BITS: u32 = 52;
    let bits = n.to_bits();
    let raw_exp = ((bits >> FRAC_BITS) & 0x7ff) as i32;
    let mut frac = bits & ((1 << FRAC_BITS) - 1);

    let (mut lead, exp) = match (raw_exp, frac) {
        (0, 0) => (0u64, 0),
        (0, _) => (0, -1022),
        _ => (1, raw_exp - 1023),
    };

    // 13 hex digits hold the 52 fraction bits.
    let digits = match precision {
        Some(p) if p < 13 => p,
        _ => 13,
    };
    if digits < 13 {
        let p = digits;
        let drop = 4 * (13 - p as u32);
        let half = 1u64 << (drop - 1);
        let rest = frac & ((1u64 << drop) - 1);
        frac >>= drop;
        // Round half to even, on the last digit kept.
        let odd = if p == 0 { lead & 1 == 1 } else { frac & 1 == 1 };
        if rest > half || (rest == half && odd) {
            frac += 1;
            if frac >> (4 * p) != 0 {
                frac = 0;
                lead += 1;
            }
        }
    }

    let mut hex = if digits == 0 {
        String::new()
    } else {
        format!("{frac:0digits$x}")
    };
    match precision {
        Some(p) if p > 13 => hex.push_str(&"0".repeat(p - 13)),
        Some(_) => {}
        None => hex.truncate(hex.trim_end_matches('0').len()),
    }

    let dot = if hex.is_empty() && !alt { "" } else { "." };
    let sign = if exp < 0 { '-' } else { '+' };
    format!("{lead}{dot}{hex}p{sign}{}", exp.unsigned_abs())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fmt(f: &str, args: &[Value]) -> String {
        let mut out = Vec::new();
        format(f.as_bytes(), args, &mut out).unwrap();
        String::from_utf8(out).unwrap()
    }

    fn num(n: f64) -> Value<'static> {
        Value::new_num(n)
    }

    #[test]
    fn plain_text_and_percent() {
        assert_eq!(fmt("a%%b", &[]), "a%b");
        assert_eq!(fmt("100%", &[]), "100%");
        assert_eq!(fmt("%z", &[num(1.)]), "%z");
    }

    #[test]
    fn integers() {
        assert_eq!(fmt("%d|%i", &[num(3.9), num(-3.9)]), "3|-3");
        assert_eq!(
            fmt("%5d|%-5d|%05d", &[num(42.), num(42.), num(-42.)]),
            "   42|42   |-0042"
        );
        assert_eq!(fmt("%8.5d", &[num(100.)]), "   00100");
        assert_eq!(
            fmt(
                "%.0d|%5.0d|%+.d|% .d",
                &[num(0.), num(0.), num(0.), num(0.)]
            ),
            "|     |+| "
        );
        assert_eq!(fmt("%.3i", &[num(-1.)]), "-001");
        assert_eq!(fmt("%2.1d---%02.1d", &[num(2.), num(2.)]), " 2--- 2");
        assert_eq!(fmt("%d", &[num(1e30)]), "1000000000000000019884624838656");
    }

    #[test]
    fn unsigned() {
        assert_eq!(
            fmt("%o|%x|%X|%u", &[num(8.), num(255.), num(255.), num(7.)]),
            "10|ff|FF|7"
        );
        assert_eq!(
            fmt("%#o|%#.3o|%#x|%#.2x", &[num(0.), num(1.), num(0.), num(1.)]),
            "0|001|0|0x01"
        );
        assert_eq!(fmt("%.10x", &[num(14.)]), "000000000e");
        assert_eq!(fmt("%+.u|% 1.x", &[num(0.), num(0.)]), "| ");
        assert_eq!(fmt("%x", &[num(-1.)]), "ffffffffffffffff");
    }

    #[test]
    fn floats() {
        assert_eq!(
            fmt("%f|%.2f|%#.f", &[num(1.5), num(2.345), num(0.)]),
            "1.500000|2.35|0."
        );
        assert_eq!(
            fmt("%e|%.2E|%#.e", &[num(123.), num(0.000_123), num(0.)]),
            "1.230000e+02|1.23E-04|0.e+00"
        );
        assert_eq!(
            fmt(
                "%g|%g|%g|%g",
                &[num(100_000.), num(1e6), num(0.0001), num(1e-5)]
            ),
            "100000|1e+06|0.0001|1e-05"
        );
        assert_eq!(
            fmt("%.3g|%#g|%G", &[num(1.234_56), num(0.), num(1e-10)]),
            "1.23|0.00000|1E-10"
        );
        assert_eq!(
            fmt("%+f|% f|%010.3f", &[num(1.), num(1.), num(-1.234_56)]),
            "+1.000000| 1.000000|-00001.235"
        );
    }

    #[test]
    fn hex_floats() {
        assert_eq!(
            fmt("%a|%a|%A", &[num(1.), num(3.), num(-0.5)]),
            "0x1p+0|0x1.8p+1|-0X1P-1"
        );
        assert_eq!(
            fmt("%a|%.1a|%.0a", &[num(0.), num(1.03125), num(1.5)]),
            "0x0p+0|0x1.0p+0|0x2p+0"
        );
    }

    #[test]
    fn nan_and_inf() {
        assert_eq!(fmt("%e|%F", &[num(-f64::NAN), num(-f64::NAN)]), "-nan|-NAN");
        assert_eq!(
            fmt(
                "<%-6g>|<%6d>",
                &[num(f64::NEG_INFINITY), num(f64::INFINITY)]
            ),
            "<-inf  >|<   inf>"
        );
    }

    #[test]
    fn chars_and_strings() {
        assert_eq!(
            fmt("%c%c|%3c", &[num(65.), Value::new_str(b"BCD"), num(66.)]),
            "AB|  B"
        );
        assert_eq!(
            fmt(
                "%.2s|%-4s|%4s",
                &[
                    Value::new_str(b"abc"),
                    Value::new_str(b"a"),
                    Value::new_str(b"b")
                ]
            ),
            "ab|a   |   b"
        );
    }

    #[test]
    fn star_and_positions() {
        assert_eq!(
            fmt(
                "%*d|%-*d|%.*f",
                &[num(4.), num(1.), num(-3.), num(2.), num(1.), num(2.5)]
            ),
            "   1|2  |2.5"
        );
        assert_eq!(
            fmt("%3$*2$.*1$d", &[num(5.), num(8.), num(45.)]),
            "   00045"
        );
        assert_eq!(
            fmt("%2$s %1$s", &[Value::new_str(b"a"), Value::new_str(b"b")]),
            "b a"
        );
    }

    #[test]
    fn not_enough_args() {
        let mut out = Vec::new();
        assert_eq!(format(b"%d %d", &[num(1.)], &mut out), Err(NotEnoughArgs));
        assert_eq!(
            format(
                b"%3$*10$.*1$s",
                &[num(20.), num(10.), Value::new_str(b"x")],
                &mut out
            ),
            Err(NotEnoughArgs)
        );
    }
}
