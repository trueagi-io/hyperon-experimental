use hyperon_atom::*;
use crate::metta::*;
use crate::metta::text::Tokenizer;
use super::regex;
use hyperon_atom::gnd::number::*;
use hyperon_atom::gnd::bool::*;

use std::borrow::Cow;
use std::fmt::Display;
use std::sync::OnceLock;
use num_bigint::BigInt;

/// The value of a decimal digit of any script, for the digits that `\d` in the
/// number tokens accepts.
///
/// Unicode encodes every set of decimal digits as ten consecutive code points in
/// ascending order with zero first, and guarantees this for future versions. The
/// value is therefore the distance from the start of the run of digits, modulo ten.
fn decimal_value(c: char) -> Option<u8> {
    if c.is_ascii_digit() {
        return Some(c as u8 - b'0');
    }
    static DECIMAL: OnceLock<::regex::Regex> = OnceLock::new();
    let decimal = DECIMAL.get_or_init(|| regex(r"\A\d\z"));
    let is_decimal = |code: u32| char::from_u32(code)
        .map_or(false, |c| decimal.is_match(c.encode_utf8(&mut [0; 4])));
    let code = c as u32;
    if !is_decimal(code) {
        return None;
    }
    let mut start = code;
    while start > 0 && is_decimal(start - 1) {
        start -= 1;
    }
    Some(((code - start) % 10) as u8)
}

/// Spell the decimal digits of a number token in ASCII. Signs, separators and
/// every other character stay as written.
fn ascii_decimal_digits(text: &str) -> Cow<'_, str> {
    if text.is_ascii() {
        Cow::Borrowed(text)
    } else {
        Cow::Owned(text.chars().map(|c| decimal_value(c)
            .map_or(c, |value| (b'0' + value) as char)).collect())
    }
}

fn integer_token(token: &str) -> Result<Atom, String> {
    NumberValue::from_int_str(&ascii_decimal_digits(token)).map(Atom::from)
}

fn float_token(token: &str) -> Result<Atom, String> {
    let n = ascii_decimal_digits(token).parse::<f64>()
        .map_err(|e| format!("Could not parse float: '{token}', {e}"))?;
    Ok(Atom::gnd(Number::Float(n)))
}

// Stay inline for machine integers, promote only on overflow or a wide
// operand, and narrow the exact answer with NumberValue::from.
#[inline]
fn binary_arithmetic(
    a: NumberValue, b: NumberValue,
    small: impl FnOnce(i64, i64) -> Option<i64>,
    wide: impl FnOnce(&BigInt, &BigInt) -> BigInt,
    float: impl FnOnce(f64, f64) -> f64,
) -> Atom {
    match (&a, &b) {
        (NumberValue::Small(Number::Integer(a)), NumberValue::Small(Number::Integer(b))) => {
            if let Some(n) = small(*a, *b) {
                return Atom::gnd(Number::Integer(n));
            }
        },
        _ if a.is_float() || b.is_float() => {
            return Atom::gnd(Number::Float(float(a.into(), b.into())));
        },
        _ => {},
    }
    let result = wide(&a.as_bigint().expect("integer operand"), &b.as_bigint().expect("integer operand"));
    NumberValue::from(result).into()
}

// Comparisons keep the integer exact; arithmetic still uses numeric promotion.
macro_rules! binary_number_result {
    ($a:ident, $b:ident, $op:tt, Bool) => { Atom::gnd(Bool($a $op $b)) };
    ($a:ident, $b:ident, $op:tt, Number, $checked_op:ident) => {
        binary_arithmetic($a, $b, i64::$checked_op, |a, b| a $op b, |a, b| a $op b)
    };
}

macro_rules! def_binary_number_op {
    ($name:ident, $op:tt, $r:ident, $ret_type:ident $(, $checked_op:ident)?) => {
        #[derive(Clone, PartialEq, Debug)]
        pub struct $name{}

        impl Display for $name {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                write!(f, stringify!($op))
            }
        }

        impl Grounded for $name {
            fn type_(&self) -> Atom {
                Atom::expr([ARROW_SYMBOL, ATOM_TYPE_NUMBER, ATOM_TYPE_NUMBER, $r])
            }

            fn as_execute(&self) -> Option<&dyn CustomExecute> {
                Some(self)
            }
        }

        impl CustomExecute for $name {
            fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
                let arg_error = || ExecError::IncorrectArgument;
                let a = args.get(0).and_then(NumberValue::from_atom).ok_or_else(arg_error)?;
                let b = args.get(1).and_then(NumberValue::from_atom).ok_or_else(arg_error)?;

                let result = binary_number_result!(a, b, $op, $ret_type $(, $checked_op)?);

                Ok(vec![result])
            }
        }
    }
}

def_binary_number_op!(SumOp, +, ATOM_TYPE_NUMBER, Number, checked_add);
def_binary_number_op!(SubOp, -, ATOM_TYPE_NUMBER, Number, checked_sub);
def_binary_number_op!(MulOp, *, ATOM_TYPE_NUMBER, Number, checked_mul);
def_binary_number_op!(LessOp, <, ATOM_TYPE_BOOL, Bool);
def_binary_number_op!(GreaterOp, >, ATOM_TYPE_BOOL, Bool);
def_binary_number_op!(LessEqOp, <=, ATOM_TYPE_BOOL, Bool);
def_binary_number_op!(GreaterEqOp, >=, ATOM_TYPE_BOOL, Bool);

macro_rules! def_binary_bool_op {
    ($name:ident, $disp:ident, $op:tt) => {
        #[derive(Clone, PartialEq, Debug)]
        pub struct $name{}

        impl Display for $name {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                write!(f, stringify!($disp))
            }
        }

        impl Grounded for $name {
            fn type_(&self) -> Atom {
                Atom::expr([ARROW_SYMBOL, ATOM_TYPE_BOOL, ATOM_TYPE_BOOL, ATOM_TYPE_BOOL])
            }

            fn as_execute(&self) -> Option<&dyn CustomExecute> {
                Some(self)
            }
        }

        impl CustomExecute for $name {
            fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
                let arg_error = || ExecError::IncorrectArgument;
                let Bool(a) = args.get(0).and_then(Bool::from_atom).ok_or_else(arg_error)?;
                let Bool(b) = args.get(1).and_then(Bool::from_atom).ok_or_else(arg_error)?;

                Ok(vec![Atom::gnd(Bool(a $op b))])
            }
        }
    }
}

def_binary_bool_op!(AndOp, and, &&);
def_binary_bool_op!(OrOp, or, ||);

// NOTE: xor is absent in Python intentionally for conversion testing
def_binary_bool_op!(XorOp, xor, ^);


#[derive(Clone, PartialEq, Debug)]
pub struct NotOp{}

impl Display for NotOp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "not")
    }
}

impl Grounded for NotOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_BOOL, ATOM_TYPE_BOOL])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for NotOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::IncorrectArgument;
        let Bool(a) = args.get(0).and_then(Bool::from_atom).ok_or_else(arg_error)?;

        Ok(vec![Atom::gnd(Bool(!a))])
    }
}

#[derive(Clone, PartialEq, Debug)]
pub struct DivOp{}

impl Display for DivOp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "/")
    }
}

impl Grounded for DivOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_NUMBER, ATOM_TYPE_NUMBER, ATOM_TYPE_NUMBER])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for DivOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::IncorrectArgument;
        let dividend = args.get(0).and_then(NumberValue::from_atom).ok_or_else(arg_error)?;
        let divisor = args.get(1).and_then(NumberValue::from_atom).ok_or_else(arg_error)?;

        if matches!(divisor, NumberValue::Small(Number::Integer(0))) && !dividend.is_float() {
            return Err(ExecError::from("DivisionByZero"));
        }
        let result = binary_arithmetic(dividend, divisor, i64::checked_div, |a, b| a / b, |a, b| a / b);
        Ok(vec![result])
    }
}

#[derive(Clone, PartialEq, Debug)]
pub struct ModOp{}

impl Display for ModOp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "%")
    }
}

impl Grounded for ModOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_NUMBER, ATOM_TYPE_NUMBER, ATOM_TYPE_NUMBER])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for ModOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::IncorrectArgument;
        let a = args.get(0).and_then(NumberValue::from_atom).ok_or_else(arg_error)?;
        let b = args.get(1).and_then(NumberValue::from_atom).ok_or_else(arg_error)?;

        if matches!(b, NumberValue::Small(Number::Integer(0))) && !a.is_float() {
            return Err(ExecError::from("DivisionByZero"));
        }
        // wrapping_rem gives the exact 0 for i64::MIN % -1.
        let result = binary_arithmetic(a, b, |a, b| Some(a.wrapping_rem(b)), |a, b| a % b, |a, b| a % b);
        Ok(vec![result])
    }
}

pub(super) fn register_context_independent_tokens(tref: &mut Tokenizer) {
    tref.register_fallible_token(regex(r"[\-\+]?\d+"), integer_token);
    tref.register_fallible_token(regex(r"[\-\+]?\d+\.\d+"), float_token);
    tref.register_fallible_token(regex(r"[\-\+]?\d+(\.\d+)?[eE][\-\+]?\d+"), float_token);
    tref.register_token(regex(r"True|False"),
        |token| { Atom::gnd(Bool::from_str(token)) });

    let sum_op = Atom::gnd(SumOp{});
    tref.register_token(regex(r"\+"), move |_| { sum_op.clone() });
    let sub_op = Atom::gnd(SubOp{});
    tref.register_token(regex(r"\-"), move |_| { sub_op.clone() });
    let mul_op = Atom::gnd(MulOp{});
    tref.register_token(regex(r"\*"), move |_| { mul_op.clone() });
    let div_op = Atom::gnd(DivOp{});
    tref.register_token(regex(r"/"), move |_| { div_op.clone() });
    let mod_op = Atom::gnd(ModOp{});
    tref.register_token(regex(r"%"), move |_| { mod_op.clone() });
    let lt_op = Atom::gnd(LessOp{});
    tref.register_token(regex(r"<"), move |_| { lt_op.clone() });
    let gt_op = Atom::gnd(GreaterOp{});
    tref.register_token(regex(r">"), move |_| { gt_op.clone() });
    let le_op = Atom::gnd(LessEqOp{});
    tref.register_token(regex(r"<="), move |_| { le_op.clone() });
    let ge_op = Atom::gnd(GreaterEqOp{});
    tref.register_token(regex(r">="), move |_| { ge_op.clone() });
    let and_op = Atom::gnd(AndOp{});
    tref.register_token(regex(r"and"), move |_| { and_op.clone() });
    let or_op = Atom::gnd(OrOp{});
    tref.register_token(regex(r"or"), move |_| { or_op.clone() });
    let not_op = Atom::gnd(NotOp{});
    tref.register_token(regex(r"not"), move |_| { not_op.clone() });
    // NOTE: xor is absent in Python intentionally for conversion testing
    let xor_op = Atom::gnd(XorOp{});
    tref.register_token(regex(r"xor"), move |_| { xor_op.clone() });
}

#[cfg(test)]
mod tests {
    use crate::metta::runner::run_program;
    use super::*;

    macro_rules! assert_binary_op {
        ($name:ident, $a: expr, $b: expr, $r: expr) => {
            assert_eq!($name{}.execute(&mut vec![Atom::gnd($a), Atom::gnd($b)]), Ok(vec![Atom::gnd($r)]));
        }
    }

    macro_rules! assert_unary_op {
        ($name:ident, $a: expr, $r: expr) => {
            assert_eq!($name{}.execute(&mut vec![Atom::gnd($a)]), Ok(vec![Atom::gnd($r)]));
        }
    }

    #[test]
    fn comparisons_keep_large_integer_precision() {
        assert_eq!(run_program("
            !(== 9007199254740993 9007199254740992.0)
            !(> 9007199254740993 9007199254740992.0)
            !(< 9007199254740992.0 9007199254740993)
            !(<= 9007199254740993 9007199254740992.0)
            !(>= 9007199254740992.0 9007199254740993)
            !(< 9223372036854775807 9223372036854775808.0)
            !(== -9223372036854775808 -9223372036854775808.0)
        "), Ok([false, true, true, false, false, true, true].into_iter()
            .map(|v| vec![Atom::gnd(Bool(v))]).collect()));
    }

    #[test]
    fn decimal_digits_come_in_whole_runs_of_ten() {
        // The rule in `decimal_value` is well defined for the engine's digit
        // class when every run of consecutive digits is a whole number of tens.
        let decimal = regex(r"\A\d\z");
        let mut buffer = [0; 4];
        let (mut run, mut digits) = (0u32, 0u32);
        for code in 0..=0x110000 {
            let c = char::from_u32(code);
            if c.map_or(false, |c| decimal.is_match(c.encode_utf8(&mut buffer))) {
                assert_eq!(decimal_value(c.unwrap()), Some((run % 10) as u8), "U+{code:04X}");
                run += 1;
                digits += 1;
            } else {
                assert_eq!(run % 10, 0, "digits ending before U+{code:04X}");
                run = 0;
                if let Some(c) = c {
                    assert_eq!(decimal_value(c), None, "U+{code:04X}");
                }
            }
        }
        assert!(digits >= 10);
    }

    #[test]
    fn number_tokens_read_decimal_digits_of_any_script() {
        for (text, value) in [("٣", 3), ("１２", 12), ("1٣", 13), ("𝟠", 8), ("-۹", -9),
            ("+١۲۳４", 1234), ("९२२३३७२०३६८५४७७५८०७", i64::MAX),
            ("-९२२३३७२०३६८५४७७५८०८", i64::MIN)] {
            assert_eq!(integer_token(text), Ok(Atom::gnd(Number::Integer(value))));
        }
        assert_eq!(integer_token("९२२३३७२०३६८५४७७५८०८").unwrap().to_string(), "9223372036854775808");
        for text in ["²", "½", "−۳", "1٬٢"] {
            assert!(integer_token(text).is_err(), "{text}");
        }
        assert_eq!(float_token("١2.۵e-۱"), Ok(Atom::gnd(Number::Float(1.25))));
        assert_eq!(float_token("١.٢e+۳"), Ok(Atom::gnd(Number::Float(1200.0))));
        assert_eq!(float_token("١e٣٠٩"), float_token("1e309"));
        assert_eq!(ascii_decimal_digits("-١2𝟛.４e+۵"), "-123.4e+5");
        assert_eq!(ascii_decimal_digits("−²½"), "−²½");
        assert!(matches!(ascii_decimal_digits("-123"), Cow::Borrowed(_)));
    }

    #[test]
    fn unicode_numbers_reach_the_interpreter() {
        for (program, value) in [("!(+ ٣ １２)", Atom::gnd(Number::Integer(15))),
            ("! 1٣", Atom::gnd(Number::Integer(13))),
            ("! ١2.۵e-۱", Atom::gnd(Number::Float(1.25))),
            ("! ²", sym!("²"))] {
            assert_eq!(run_program(program), Ok(vec![vec![value]]));
        }
    }

    #[test]
    fn div_errors() {
        assert_eq!(run_program(&format!("!(assertEqual (/ 5 0) (Error (/ 5 0) DivisionByZero))")), Ok(vec![vec![UNIT_ATOM]]));
        assert_eq!(run_program(&format!("!(assertEqual (let $div (/ 5.0 0.0) (isinf-math $div)) True)")), Ok(vec![vec![UNIT_ATOM]]));
        let invalid_operands = r#"
            !(assertEqualToResult (/ a 1) ((/ a 1)))
            !(assertEqualToResult (/ 1 (car-atom ("s"))) ((Error "s" (BadType Number String))))
        "#;
        assert_eq!(run_program(invalid_operands),
            Ok(vec![vec![UNIT_ATOM], vec![UNIT_ATOM]]));
    }

    #[test]
    fn integer_arithmetic_boundaries() {
        // An i128 oracle checks exact results on both sides of each i64 boundary.
        let values = [i64::MIN, i64::MIN + 1, -4294967296, -3037000500, -2, -1,
            0, 1, 2, 3037000499, 4294967296, i64::MAX - 1, i64::MAX];
        for a in values {
            for b in values {
                let args = [Atom::gnd(Number::Integer(a)), Atom::gnd(Number::Integer(b))];
                let (wide_a, wide_b) = (a as i128, b as i128);
                let cases: [(&str, &dyn CustomExecute, i128); 3] = [
                    ("+", &SumOp{}, wide_a + wide_b),
                    ("-", &SubOp{}, wide_a - wide_b),
                    ("*", &MulOp{}, wide_a * wide_b),
                ];
                let expected = |wide: i128| {
                    Ok(vec![Atom::from(NumberValue::from_int_str(&wide.to_string()).unwrap())])
                };
                for (name, op, wide) in cases {
                    let actual = op.execute(&args);
                    assert_eq!(actual, expected(wide), "{a} {name} {b}");
                    assert_eq!(matches!(Number::from_atom(&actual.unwrap()[0]), Some(Number::Integer(_))),
                               i64::try_from(wide).is_ok(), "{a} {name} {b}");
                }
                let quotient = if b == 0 {
                    Err(ExecError::from("DivisionByZero"))
                } else {
                    expected(wide_a / wide_b)
                };
                let actual = DivOp{}.execute(&args);
                assert_eq!(actual, quotient, "{a} / {b}");
                if b != 0 {
                    let exact = wide_a / wide_b;
                    assert_eq!(matches!(Number::from_atom(&actual.unwrap()[0]), Some(Number::Integer(_))),
                               i64::try_from(exact).is_ok());
                    assert_eq!(ModOp{}.execute(&args), expected(wide_a % wide_b));
                } else {
                    assert_eq!(ModOp{}.execute(&args), Err(ExecError::from("DivisionByZero")));
                }
            }
        }
    }

    #[test]
    fn wide_integer_arithmetic_reaches_the_interpreter() {
        for (call, result) in [
            ("(+ 9223372036854775807 1)", "9223372036854775808"),
            ("(- -9223372036854775808 1)", "-9223372036854775809"),
            ("(* 9223372036854775807 2)", "18446744073709551614"),
            ("(/ -9223372036854775808 -1)", "9223372036854775808"),
            ("(abs-math -9223372036854775808)", "9223372036854775808"),
            ("(+ -9223372036854775809 2)", "-9223372036854775807"),
            ("(+ 99999999999999999999999999999999999999999999999999 1)",
             "100000000000000000000000000000000000000000000000000"),
            ("(/ -100000000000000000000000000000000000000 3)",
             "-33333333333333333333333333333333333333"),
            ("(% -100000000000000000000000000000000000000 3)", "-1"),
        ] {
            assert_eq!(run_program(&format!(
                "!(assertEqual {call} {result}) !(+ 2 3)")),
                Ok(vec![vec![UNIT_ATOM], vec![Atom::gnd(Number::Integer(5))]]), "{call}");
        }
    }

    #[test]
    fn overflow_checks_preserve_float_arithmetic() {
        let cases: [(&dyn CustomExecute, Number, Number, f64); 6] = [
            (&SumOp{}, Number::Integer(i64::MAX), Number::Float(1.0), 9223372036854775808.0),
            (&SubOp{}, Number::Float(-9223372036854775808.0), Number::Integer(1), -9223372036854775808.0),
            (&MulOp{}, Number::Integer(i64::MIN), Number::Float(-1.0), 9223372036854775808.0),
            (&DivOp{}, Number::Integer(i64::MIN), Number::Float(-1.0), 9223372036854775808.0),
            (&SumOp{}, Number::Float(f64::MAX), Number::Float(f64::MAX), f64::INFINITY),
            (&MulOp{}, Number::Float(f64::MAX), Number::Float(2.0), f64::INFINITY),
        ];
        for (op, a, b, expected) in cases {
            let result = op.execute(&[Atom::gnd(a), Atom::gnd(b)]).unwrap();
            assert_eq!(result.len(), 1);
            match Number::from_atom(&result[0]) {
                Some(Number::Float(value)) => assert_eq!(value.to_bits(), expected.to_bits()),
                other => panic!("expected a float, got {other:?}"),
            }
        }
    }

    #[test]
    fn mod_errors() {
        assert_eq!(run_program(&format!("!(assertEqual (% 7 0) (Error (% 7 0) DivisionByZero))")), Ok(vec![vec![UNIT_ATOM]]));
    }

    #[test]
    fn integer_remainder_boundaries() {
        let values = [i64::MIN, i64::MIN + 1, -7, -2, -1, 0, 1, 2, 7,
            i64::MAX - 1, i64::MAX];
        for a in values {
            for b in values {
                let actual = ModOp{}.execute(&[Atom::gnd(Number::Integer(a)),
                    Atom::gnd(Number::Integer(b))]);
                if b == 0 {
                    assert_eq!(actual, Err(ExecError::from("DivisionByZero")), "{a} % {b}");
                    continue;
                }
                // i128 computes the mathematical remainder without i64's MIN % -1 exception.
                let expected = ((a as i128) % (b as i128)) as i64;
                let result = actual.unwrap_or_else(|e| panic!("{a} % {b} failed: {e:?}"));
                assert_eq!(result.len(), 1);
                match Number::from_atom(&result[0]) {
                    Some(Number::Integer(value)) => assert_eq!(value, expected, "{a} % {b}"),
                    other => panic!("expected an integer for {a} % {b}, got {other:?}"),
                }
            }
        }
    }

    #[test]
    fn remainder_min_minus_one_reaches_interpreter() {
        assert_eq!(run_program("!(% -9223372036854775808 -1) !(+ 2 3)"),
            Ok(vec![vec![Atom::gnd(Number::Integer(0))],
                vec![Atom::gnd(Number::Integer(5))]]));
    }

    #[test]
    fn remainder_preserves_float_results() {
        for (a, b, expected) in [
            (Number::Integer(i64::MIN), Number::Float(-1.0), -0.0f64),
            (Number::Float(-7.5), Number::Integer(2), -1.5f64),
        ] {
            let result = ModOp{}.execute(&[Atom::gnd(a), Atom::gnd(b)]).unwrap();
            assert_eq!(result.len(), 1);
            match Number::from_atom(&result[0]) {
                Some(Number::Float(value)) => assert_eq!(value.to_bits(), expected.to_bits()),
                other => panic!("expected a float, got {other:?}"),
            }
        }
    }

    #[test]
    fn and() {
        assert_binary_op!(AndOp, Bool(true), Bool(true), Bool(true));
        assert_binary_op!(AndOp, Bool(true), Bool(false), Bool(false));
        assert_binary_op!(AndOp, Bool(false), Bool(true), Bool(false));
        assert_binary_op!(AndOp, Bool(false), Bool(false), Bool(false));
    }

    #[test]
    fn or() {
        assert_binary_op!(OrOp, Bool(true), Bool(true), Bool(true));
        assert_binary_op!(OrOp, Bool(true), Bool(false), Bool(true));
        assert_binary_op!(OrOp, Bool(false), Bool(true), Bool(true));
        assert_binary_op!(OrOp, Bool(false), Bool(false), Bool(false));
    }

    #[test]
    fn not() {
        assert_unary_op!(NotOp, Bool(true), Bool(false));
        assert_unary_op!(NotOp, Bool(false), Bool(true));
    }

    #[test]
    fn sum_op() {
        assert_binary_op!(SumOp, Number::Integer(40), Number::Integer(2), Number::Integer(42));
        assert_binary_op!(SumOp, Number::Integer(40), Number::Float(2.42), Number::Float(42.42));
        assert_binary_op!(SumOp, Number::Float(40.42), Number::Integer(2), Number::Float(42.42));
        assert_binary_op!(SumOp, Number::Float(40.40), Number::Float(2.02), Number::Float(42.42));
    }

    #[test]
    fn sub_op() {
        assert_binary_op!(SubOp, Number::Integer(44), Number::Integer(2), Number::Integer(42));
        assert_binary_op!(SubOp, Number::Integer(44), Number::Float(2.42), Number::Float(41.58));
        assert_binary_op!(SubOp, Number::Float(44.42), Number::Integer(2), Number::Float(42.42));
        assert_binary_op!(SubOp, Number::Float(44.5), Number::Float(2.5), Number::Float(42.0));
    }

    #[test]
    fn mul_op() {
        assert_binary_op!(MulOp, Number::Integer(6), Number::Integer(7), Number::Integer(42));
        assert_binary_op!(MulOp, Number::Integer(4), Number::Float(10.5), Number::Float(42.0));
        assert_binary_op!(MulOp, Number::Float(10.5), Number::Integer(4), Number::Float(42.0));
        assert_binary_op!(MulOp, Number::Float(2.5), Number::Float(16.8), Number::Float(42.0));
    }

    #[test]
    fn div_op() {
        assert_binary_op!(DivOp, Number::Integer(84), Number::Integer(2), Number::Integer(42));
        assert_binary_op!(DivOp, Number::Integer(441), Number::Float(10.5), Number::Float(42.0));
        assert_binary_op!(DivOp, Number::Float(84.0), Number::Integer(2), Number::Float(42.0));
        assert_binary_op!(DivOp, Number::Float(430.5), Number::Float(10.25), Number::Float(42.0));
    }

    #[test]
    fn mod_op() {
        assert_binary_op!(ModOp, Number::Integer(85), Number::Integer(43), Number::Integer(42));
        assert_binary_op!(ModOp, Number::Integer(85), Number::Float(43.5), Number::Float(41.5));
        assert_binary_op!(ModOp, Number::Float(85.5), Number::Integer(43), Number::Float(42.5));
        assert_binary_op!(ModOp, Number::Float(85.5), Number::Float(43.5), Number::Float(42.0));
    }
}
