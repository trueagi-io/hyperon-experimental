use std::borrow::Cow;
use std::collections::BTreeMap;
use hyperon_atom::{Atom, ExecError, gnd::GroundedFunctionAtom, ExpressionAtom};
use crate::metta::{ARROW_SYMBOL, ATOM_TYPE_ATOM};
use crate::space::grounding::GroundingSpace;
use crate::metta::text::SExprParser;
use crate::metta::runner::{Metta, ModuleLoader, RunContext};
use crate::metta::runner::modules::MettaMod;
use hyperon_atom::gnd::str::ATOM_TYPE_STRING;
use hyperon_atom::gnd::str::Str;
use serde::de::{Deserialize, Deserializer, MapAccess, Visitor};
use serde_json::value::RawValue;
use serde_json::Value;
use hyperon_space::ATOM_TYPE_SPACE;
use crate::metta::runner::DynSpace;
use hyperon_atom::gnd::bool::*;
use hyperon_atom::gnd::number::{Number, NumberValue, ATOM_TYPE_NUMBER};
use std::io::Write;

pub static JSON_METTA: &'static str = include_str!("json.metta");

#[derive(Debug)]
pub(crate) struct JsonModLoader;

impl ModuleLoader for JsonModLoader {
    fn load(&self, context: &mut RunContext) -> Result<(), String> {
        // Initialize module's space
        let space = GroundingSpace::new();
        context.init_self_module(space.into(), None);

        // Load module's tokens
        let _ = self.load_tokens(context.module(), context.metta.clone())?;

        // Parse MeTTa code of the module
        let parser = SExprParser::new(JSON_METTA);
        context.push_parser(Box::new(parser));

        Ok(())
    }

    fn load_tokens(&self, target: &MettaMod, _metta: Metta) -> Result<(), String> {
        let mut tref = target.tokenizer().borrow_mut();

        tref.register_function(GroundedFunctionAtom::new(
            r"json-encode".into(),
            Atom::expr([ARROW_SYMBOL, ATOM_TYPE_ATOM, ATOM_TYPE_STRING]),
            json_encode));

        tref.register_function(GroundedFunctionAtom::new(
            r"json-decode".into(),
            Atom::expr([ARROW_SYMBOL, ATOM_TYPE_STRING, ATOM_TYPE_ATOM]),
            json_decode));

        Ok(())
    }
}

enum JSONError {
    IO(std::io::Error),
    Runtime(String),
}

impl From<std::io::Error> for JSONError {
    fn from(err: std::io::Error) -> Self {
        Self::IO(err)
    }
}

impl From<String> for JSONError {
    fn from(err: String) -> Self {
        Self::Runtime(err)
    }
}

impl From<&str> for JSONError {
    fn from(err: &str) -> Self {
        Self::Runtime(err.into())
    }
}

impl From<JSONError> for ExecError {
    fn from(err: JSONError) -> Self {
        match err {
            JSONError::IO(err) => ExecError::Runtime(format!("IO error: {}", err)),
            JSONError::Runtime(msg) => ExecError::Runtime(msg),
        }
    }
}

fn encode_list<W: Write>(writer: &mut W, input: &[Atom]) -> Result<(), JSONError> {
    writer.write(b"[")?;
    if !input.is_empty() {
        encode_atom(writer, input.first().unwrap())?;
        for atom in &input[1..] {
            writer.write(b", ")?;
            encode_atom(writer, atom)?;
        }
    }
    writer.write(b"]")?;
    Ok(())
}

fn extract_key_value_pair<W: Write>(writer: &mut W, atom: &Atom) -> Result<(), JSONError> {
    let res_expr = TryInto::<&ExpressionAtom>::try_into(atom)?;
    let key = res_expr.children().get(0)
        .and_then(|k| Str::from_atom(k))
        .ok_or("Key/value pair is expected, key must be a string")?
        .to_string();
    let value = res_expr.children().get(1)
        .ok_or("Key/value pair is expected")?;
    writer.write(key.as_bytes())?;
    writer.write(b":")?;
    encode_atom(writer, value)?;
    Ok(())
}

fn encode_dictspace<W: Write>(writer: &mut W, input: &Atom) -> Result<(), JSONError> {
    let space = Atom::as_gnd::<DynSpace>(input).unwrap();
    let mut result = Ok(());
    let mut first_atom = true;
    writer.write(b"{")?;
    let _ = space.borrow().visit(&mut |atom: Cow<Atom>| {
        if result.is_err() {
            return;
        }
        result = match TryInto::<&ExpressionAtom>::try_into(atom.as_ref()) {
            Ok(expr) if expr.children().len() == 2 => {
                let r = if !first_atom {
                    writer.write(b", ").map(|_| ()).map_err(|e| e.into())
                } else {
                    first_atom = false;
                    Ok(())
                };
                r.and_then(|()| extract_key_value_pair(writer, &atom))
            },
            _ => Err(JSONError::Runtime("Input space must be a dictionary space consists of key-value pairs only or empty space. Use dict-space function".into())),
        }
    });
    match result {
        Err(err) => Err(err),
        Ok(()) => {
            writer.write(b"}")?;
            Ok(())
        }
    }
}

fn encode_atom<W: Write>(writer: &mut W, input: &Atom) -> Result<(), JSONError> {
    match input {
        Atom::Grounded(gnd) => {
            let typ = gnd.type_();
            if typ == ATOM_TYPE_NUMBER {
                let val = NumberValue::from_atom(input).unwrap();
                match val {
                    NumberValue::Small(Number::Integer(i)) => serde_json::to_writer(writer, &i)
                        .map_err(|err| JSONError::Runtime(format!("Encode integer failed: {}", err))),
                    NumberValue::Small(Number::Float(f)) => serde_json::to_writer(writer, &f)
                        .map_err(|err| JSONError::Runtime(format!("Encode float failed: {}", err))),
                    NumberValue::BigInt(i) => Ok(write!(writer, "{}", i.as_ref())?),
                }
            } else if typ == ATOM_TYPE_SPACE {
                encode_dictspace(writer, &input)
            } else if typ == ATOM_TYPE_BOOL {
                let val = Bool::from_atom(input).unwrap();
                serde_json::to_writer(writer, &val.0)
                    .map_err(|err| JSONError::Runtime(format!("Encode bool failed: {}", err)))
            } else if typ == ATOM_TYPE_STRING {
                let val = Str::from_atom(input).unwrap();
                serde_json::to_writer(writer, val.as_str())
                    .map_err(|err| JSONError::Runtime(format!("Encode string failed: {}", err)))
            } else {
                Err(JSONError::Runtime(format!("Encode failed for atom (unsupported type): {:?}", input)))
            }
        },
        Atom::Expression(exp) => encode_list(writer, exp.children()),
        // Symbols will use additional sym!: prefix to separate them from regular strings. null is a
        // symbol too, but it should remain "null" after encoding so decoder will see it like Value::Null instance.
        Atom::Symbol(sym) if sym.name() == "null" => {
            writer.write(b"null").map(|_| ()).map_err(|e| e.into())
        },
        Atom::Symbol(sym) => {
            let sym_name = "sym!:".to_string() + sym.name();
            serde_json::to_writer(writer, &sym_name)
                .map_err(|err| JSONError::Runtime(format!("Encode symbol failed: {}", err)))
        },
        Atom::Variable(var) => {
            let var_name = "var!:".to_string() + &var.name();
            serde_json::to_writer(writer, &var_name)
                .map_err(|err| JSONError::Runtime(format!("Encode variable failed: {}", err)))
        },
    }
}

fn json_encode(args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
    let arg_error = || ExecError::from("json-encode expects atom to encode as input");
    let input = args.get(0).ok_or_else(arg_error)?;
    let mut buffer: Vec<u8> = Vec::new();
    encode_atom(&mut buffer, input)?;
    let json = String::from_utf8(buffer)
        .map_err(|err| ExecError::Runtime(format!("Encode atom failed: {}", err)))?;
    Ok(vec![Atom::gnd(Str::from_string(json))])
}

fn json_decode_error(error: serde_json::Error) -> ExecError {
    ExecError::from(format!("Failed to decode string. Reason: {error}"))
}

fn decode_string(value: &str) -> Atom {
    let text = serde_json::to_string(value).expect("serializing a JSON string");
    if let Some(name) = text.strip_prefix("\"sym!:") {
        Atom::sym(&name[..name.len() - 1])
    } else if let Some(name) = text.strip_prefix("\"var!:") {
        Atom::var(&name[..name.len() - 1])
    } else {
        Atom::gnd(Str::from_string(text))
    }
}

// None means that a float may be a rounded integer. Its original token is
// needed to tell an integer literal from a floating-point literal.
fn decode_value(value: Value) -> Option<Atom> {
    match value {
        Value::Array(values) => {
            let mut atoms = Vec::with_capacity(values.len());
            for value in values {
                atoms.push(decode_value(value)?);
            }
            Some(Atom::expr(atoms))
        },
        Value::Object(values) => {
            let mut space = GroundingSpace::new();
            for (key, value) in values {
                space.add(Atom::expr([Atom::gnd(Str::from_string(key)), decode_value(value)?]));
            }
            Some(Atom::gnd(DynSpace::new(space)))
        },
        Value::Null => Some(Atom::sym("null")),
        Value::Bool(value) => Some(Atom::gnd(Bool(value))),
        Value::String(value) => Some(decode_string(&value)),
        Value::Number(number) => {
            if let Some(integer) = number.as_i64() {
                Some(Atom::gnd(Number::Integer(integer)))
            } else if let Some(integer) = number.as_u64() {
                Some(Atom::from(NumberValue::from(integer)))
            } else {
                let float = number.as_f64()?;
                // In particular, an integer just below i64::MIN can round
                // to i64::MIN as an f64.
                (float.abs() < -(i64::MIN as f64)).then(|| Atom::gnd(Number::Float(float)))
            }
        },
    }
}

// Keep duplicate members until their values have been checked. Deserializing
// raw members into a map would discard an invalid earlier value unread.
struct RawObject<'a>(Vec<(String, &'a RawValue)>);

impl<'de> Deserialize<'de> for RawObject<'de> {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct ObjectVisitor;
        impl<'de> Visitor<'de> for ObjectVisitor {
            type Value = RawObject<'de>;

            fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                formatter.write_str("a JSON object")
            }

            fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
                let mut entries = Vec::new();
                while let Some(entry) = map.next_entry()? {
                    entries.push(entry);
                }
                Ok(RawObject(entries))
            }
        }
        deserializer.deserialize_map(ObjectVisitor)
    }
}

enum ExactValue {
    Scalar(Atom),
    Array(Vec<ExactValue>),
    Object(BTreeMap<String, ExactValue>),
}

impl ExactValue {
    fn into_atom(self) -> Atom {
        match self {
            Self::Scalar(atom) => atom,
            Self::Array(values) => Atom::expr(values.into_iter().map(Self::into_atom).collect::<Vec<_>>()),
            Self::Object(values) => {
                let mut space = GroundingSpace::new();
                for (key, value) in values {
                    space.add(Atom::expr([Atom::gnd(Str::from_string(key)), value.into_atom()]));
                }
                Atom::gnd(DynSpace::new(space))
            },
        }
    }
}

// Keep each number's lexeme. Build spaces after every JSON value has been
// checked so the values of overwritten members never enter an index.
fn decode_exact_value(value: &RawValue, depth: u8) -> Result<ExactValue, ExecError> {
    let text = value.get();
    let first = text.as_bytes()[0];
    // A borrowed RawValue has no recursive Value tree. Keep serde_json's
    // ordinary nesting limit while decoding its children.
    if depth == 127 && matches!(first, b'[' | b'{') {
        return Err(ExecError::from("Failed to decode string. Reason: recursion limit exceeded"));
    }

    match first {
        b'[' => {
            let children: Vec<&RawValue> = serde_json::from_str(text).map_err(json_decode_error)?;
            let elements = children.into_iter()
                .map(|child| decode_exact_value(child, depth + 1)).collect::<Result<Vec<_>, _>>()?;
            Ok(ExactValue::Array(elements))
        },
        b'{' => {
            let RawObject(entries) = serde_json::from_str(text).map_err(json_decode_error)?;
            let mut children = BTreeMap::new();
            for (key, child) in entries {
                children.insert(key, decode_exact_value(child, depth + 1)?);
            }
            Ok(ExactValue::Object(children))
        },
        b'n' => Ok(ExactValue::Scalar(Atom::sym("null"))),
        b't' | b'f' => Ok(ExactValue::Scalar(Atom::gnd(Bool(first == b't')))),
        b'"' => {
            let value: String = serde_json::from_str(text).map_err(json_decode_error)?;
            Ok(ExactValue::Scalar(decode_string(&value)))
        },
        _ => {
            let atom = if text == "-0" || text.contains(['.', 'e', 'E']) {
                serde_json::from_str::<f64>(text).map(|float| Atom::gnd(Number::Float(float)))
                    .map_err(json_decode_error)
            } else {
                NumberValue::from_int_str(text).map(Atom::from).map_err(ExecError::from)
            }?;
            Ok(ExactValue::Scalar(atom))
        },
    }
}

fn decode_exact_json(text: &str) -> Result<Atom, ExecError> {
    let value = serde_json::from_str::<&RawValue>(text).map_err(json_decode_error)?;
    Ok(decode_exact_value(value, 0)?.into_atom())
}

fn json_decode(args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
    let arg_error = || ExecError::from("json-decode expects string to decode as input");
    let input = args.get(0).and_then(Str::from_atom).ok_or_else(arg_error)?;
    let text = input.as_str();
    let value = match serde_json::from_str::<Value>(text) {
        Ok(value) => match decode_value(value) {
            Some(value) => value,
            None => decode_exact_json(text)?,
        },
        // An integer can exceed even the f64 range. serde_json exposes
        // NumberOutOfRange through Display and classifies it as syntax.
        Err(error) if error.is_syntax() && error.to_string().starts_with("number out of range") =>
            decode_exact_json(text).map_err(|_| json_decode_error(error))?,
        Err(error) => return Err(json_decode_error(error)),
    };
    Ok(vec![value])
}

#[cfg(test)]
mod tests {
    use crate::metta::*;
    use crate::metta::runner::run_program;

    #[test]
    fn test_json() {
        let program = "
            !(import! &self json)
            !(assertEqual (json-encode 5) \"5\")
            !(assertEqual (json-encode (5 4 3)) \"[5, 4, 3]\")
            !(assertEqual (let $encoded (json-encode (5 4 3)) (json-decode $encoded)) (5 4 3))
            !(assertEqual (json-decode 5) (Error (json-decode 5) (BadArgType 1 String Number)))
            !(assertEqual (json-decode \"[5, 4, 3]\") (5 4 3))
            !(bind! &dictspace (dict-space ((\"k1\" v1) (\"k2\" v2) (\"k3\" (4 \"a\" 5)))))
            !(assertEqual (let $decoded (let $encoded (json-encode &dictspace) (json-decode $encoded)) (get-keys $decoded)) (superpose (\"k1\" \"k2\" \"k3\")))
            !(assertEqual (json-encode True) \"true\")
            !(assertEqual (let $encoded (json-encode False) (json-decode $encoded)) False)
            !(assertEqual (json-decode \"null\") null)
            !(assertEqual (let $encoded (json-encode null) (json-decode $encoded)) null)
            !(assertEqual (json-encode symbol) \"\\\"sym!:symbol\\\"\")
            !(assertEqual (let $encoded (json-encode symbol) (json-decode $encoded)) symbol)
            !(assertEqual (let $emptyspace (new-space) (json-encode $emptyspace)) \"{}\")
            !(assertEqual (let $encoded (json-encode $x) (json-decode $encoded)) $x)
        ";
        assert_eq!(run_program(program), Ok(vec![
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
            vec![UNIT_ATOM],
        ]));
    }

    #[test]
    fn json_preserves_wide_integer_values() {
        let program = r#"
            !(import! &self json)
            !(assertEqual (json-decode "18446744073709551615") 18446744073709551615)
            !(assertEqual (json-encode 340282366920938463463374607431768211456)
                          "340282366920938463463374607431768211456")
            !(assertEqual (json-decode "[-340282366920938463463374607431768211457, 1e3]")
                          (-340282366920938463463374607431768211457 1000.0))
            !(assertEqual (let $object (json-decode "{\"$serde_json::private::Number\": 9223372036854775808}")
                               (get-keys $object))
                          "$serde_json::private::Number")
            !(assertEqual (let $number (json-decode "-0") (json-encode $number)) "-0.0")
            !(assertEqual (json-decode "100000000000000000000") 100000000000000000000)
            !(assertEqual (json-decode "-9223372036854775809") -9223372036854775809)
            !(assertEqual (let $number (json-decode "1e20") (json-encode $number)) (json-encode 1e20))
            !(assertEqual (let $number (json-decode "9.3e18") (json-encode $number)) (json-encode 9.3e18))
            !(assertEqual
                (let $array (json-decode "[100000000000000000000,1e20,9.3e18,-0]") (json-encode $array))
                (json-encode (100000000000000000000 1e20 9.3e18 -0.0)))
        "#;
        assert_eq!(run_program(program), Ok(vec![vec![UNIT_ATOM]; 11]));
    }

    #[test]
    fn json_preserves_an_integer_beyond_the_float_range() {
        let integer = format!("1{}", "0".repeat(400));
        let program = format!(r#"
            !(import! &self json)
            !(assertEqual (let $number (json-decode "{integer}") (json-encode $number)) "{integer}")
        "#);
        assert_eq!(run_program(&program), Ok(vec![vec![UNIT_ATOM]; 2]));
    }

    #[test]
    fn json_reports_the_original_parse_error() {
        use super::{json_decode, json_decode_error, Atom, Str, Value};

        let nested = format!("{}0{}", "[".repeat(128), "]".repeat(128));
        let wide = format!("1{}", "0".repeat(400));
        let overwritten_string = format!(r#"{{"wide":{wide},"key":"\uD800","key":1}}"#);
        let overwritten_nested = format!(r#"{{"wide":{wide},"key":{nested},"key":1}}"#);
        for text in [
            "[1,]",
            "1e309",
            r#"{"key":1e309,"key":1}"#,
            &nested,
            &overwritten_string,
            &overwritten_nested,
        ] {
            let error = serde_json::from_str::<Value>(text).unwrap_err();
            assert_eq!(json_decode(&[Atom::gnd(Str::from_string(text.into()))]),
                Err(json_decode_error(error)));
        }
    }

    #[cfg(feature="benchmark")]
    mod benchmarks {
        extern crate test;

        use test::Bencher;
        use hyperon_atom::Atom;
        use hyperon_space::DynSpace;
        use crate::space::grounding::*;
        use hyperon_atom::gnd::str::Str;
        use super::super::json_encode;

        #[bench]
        fn bench_json_encode(bencher: &mut Bencher) {
            let mut space = GroundingSpace::new();
            for _i in 1..1000 {
                space.add(Atom::expr([Atom::gnd(Str::from_str("some-key")), Atom::sym("some-value")]));
            }
            let space = Atom::gnd(DynSpace::new(space));
            bencher.iter(|| {
                let result = json_encode(&[space.clone()]);
                assert!(result.is_ok());
            })
        }
    }
}

