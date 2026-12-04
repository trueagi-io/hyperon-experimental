use std::collections::HashSet;
use hyperon_atom::*;
use hyperon_space::*;
use crate::metta::*;
use crate::metta::text::Tokenizer;
use hyperon_common::CachingMapper;
use crate::metta::runner::Metta;
use crate::metta::runner::PragmaSettings;
use hyperon_atom::gnd::bool::*;
use hyperon_atom::gnd::GroundedFunctionAtom;
use hyperon_atom::matcher::{Bindings, apply_bindings_to_atom_move};

use std::convert::TryInto;
use super::{grounded_op, unit_result, regex, interpret};

#[derive(Clone, Debug)]
pub struct PragmaOp {
    settings: PragmaSettings,
}

grounded_op!(PragmaOp, "pragma!");

impl PragmaOp {
    pub fn new(settings: PragmaSettings) -> Self {
        Self{ settings }
    }
}

impl Grounded for PragmaOp {
    fn type_(&self) -> Atom {
        ATOM_TYPE_UNDEFINED
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for PragmaOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::from("pragma! expects key and value as arguments");
        let key = <&SymbolAtom>::try_from(args.get(0).ok_or_else(arg_error)?).map_err(|_| "pragma! expects symbol atom as a key")?.name();
        let value = args.get(1).ok_or_else(arg_error)?;
        match key {
            "max-stack-depth" | "max-type-depth" => {
                value.to_string().parse::<usize>().map_err(|_| "UnsignedIntegerIsExpected")?;
            },
            _ => {},
        }
        self.settings.set(key.into(), value.clone());
        unit_result()
    }
}

#[derive(Clone, Debug)]
pub struct NopOp {}

grounded_op!(NopOp, "nop");

impl Grounded for NopOp {
    fn type_(&self) -> Atom {
        ATOM_TYPE_UNDEFINED
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for NopOp {
    fn execute(&self, _args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        unit_result()
    }
}

#[derive(Clone, Debug)]
pub struct SealedOp {}

grounded_op!(SealedOp, "sealed");

impl Grounded for SealedOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_EXPRESSION, ATOM_TYPE_ATOM, ATOM_TYPE_ATOM])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for SealedOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::from("sealed expects two arguments: var_list to be ignored and expression");

        let mut term_to_seal = args.get(1).ok_or_else(arg_error)?.clone();
        let var_list = args.get(0).ok_or_else(arg_error)?.clone();

        let to_ignore: HashSet<&VariableAtom> = var_list.iter().filter_type::<&VariableAtom>().collect();
        let mut local_var_mapper = CachingMapper::new(|var: &VariableAtom| var.clone().make_unique());

        term_to_seal.iter_mut().filter_type::<&mut VariableAtom>()
            .for_each(|var: &mut VariableAtom| {
                if !to_ignore.contains(var) {
                    *var = local_var_mapper.replace(var);
                }
            });

        let result = vec![term_to_seal.clone()];
        log::debug!("sealed::execute: ignore_list: {}, term_to_seal: {}, result: {:?}", var_list, term_to_seal, result);

        Ok(result)
    }
}

#[derive(Clone, Debug)]
pub struct EqualOp {}

grounded_op!(EqualOp, "==");

impl Grounded for EqualOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, expr!(t), expr!(t), ATOM_TYPE_BOOL])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for EqualOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::from(concat!(stringify!($op), " expects two arguments"));
        let a = args.get(0).ok_or_else(arg_error)?;
        let b = args.get(1).ok_or_else(arg_error)?;

        Ok(vec![Atom::gnd(Bool(a == b))])
    }
}

#[derive(Clone, Debug)]
pub struct MatchOp {}

grounded_op!(MatchOp, "match");

impl Grounded for MatchOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_SPACE, ATOM_TYPE_ATOM, ATOM_TYPE_ATOM, ATOM_TYPE_UNDEFINED])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for MatchOp {
    fn execute_bindings(&self, args: &[Atom]) -> Result<BoxedIter<'static, (Atom, Option<Bindings>)>, ExecError> {
        let arg_error = || ExecError::from("match expects three arguments: space, pattern and template");
        let space = args.get(0).ok_or_else(arg_error)?;
        let pattern = args.get(1).ok_or_else(arg_error)?;
        let template = args.get(2).ok_or_else(arg_error)?.clone();
        log::debug!("MatchOp::execute: space: {:?}, pattern: {:?}, template: {:?}", space, pattern, template);
        let space = Atom::as_gnd::<DynSpace>(space).ok_or("match expects a space as the first argument")?;
        let results = space.borrow().query(&pattern);
        let results = results.into_iter().map(move |b| (template.clone(), Some(b)));
        Ok(Box::new(results))
    }
}

#[derive(Clone, Debug)]
pub struct IfEqualOp { }

grounded_op!(IfEqualOp, "if-equal");

impl Grounded for IfEqualOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_ATOM, ATOM_TYPE_ATOM, ATOM_TYPE_ATOM, ATOM_TYPE_ATOM, ATOM_TYPE_UNDEFINED])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for IfEqualOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::from("if-equal expects <atom> <pattern> <then> <else> as an argument");
        let atom = args.get(0).ok_or_else(arg_error)?;
        let pattern = args.get(1).ok_or_else(arg_error)?;
        let then = args.get(2).ok_or_else(arg_error)?;
        let else_ = args.get(3).ok_or_else(arg_error)?;

        if hyperon_atom::matcher::atoms_are_equivalent(atom, pattern) {
            Ok(vec![then.clone()])
        } else {
            Ok(vec![else_.clone()])
        }
    }
}

#[derive(Clone, Debug)]
pub struct SuperposeOp { }

grounded_op!(SuperposeOp, "superpose");

impl Grounded for SuperposeOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_EXPRESSION, ATOM_TYPE_UNDEFINED])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for SuperposeOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::from("superpose expects single expression as an argument");
        let atom = args.get(0).ok_or_else(arg_error)?;
        let expr  = TryInto::<&ExpressionAtom>::try_into(atom).map_err(|_| arg_error())?;
        Ok(expr.clone().into_children())
    }
}

#[derive(Clone, Debug)]
pub struct CaptureOp {
    space: DynSpace,
    settings: PragmaSettings,
}

grounded_op!(CaptureOp, "capture");

impl CaptureOp {
    pub fn new(space: DynSpace, settings: PragmaSettings) -> Self {
        Self{ space, settings }
    }
}

impl Grounded for CaptureOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_ATOM, ATOM_TYPE_ATOM])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for CaptureOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg_error = || ExecError::from("capture expects one argument");
        let atom = args.get(0).ok_or_else(arg_error)?;
        interpret(self.space.clone(), &atom, self.settings.clone()).map_err(|e| ExecError::from(e))
    }
}

fn collapse_add_next_atom_from_collapse_bind_result(args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
    let arg0_error = || ExecError::from("Expression is expected as a first argument");
    let list = TryInto::<&ExpressionAtom>::try_into(args.get(0).ok_or_else(arg0_error)?).map_err(|_| arg0_error())?;
    let arg1_error = || ExecError::from("(Atom Bindings) pair is expected as a second argument");
    let atom_bindings = TryInto::<&ExpressionAtom>::try_into(args.get(1).ok_or_else(arg1_error)?).map_err(|_| arg1_error())?;
    let atom = atom_bindings.children().get(0).ok_or_else(arg1_error)?;
    let bindings = atom_bindings.children().get(1).and_then(|a| a.as_gnd::<Bindings>()).ok_or_else(arg1_error)?;

    let atom = apply_bindings_to_atom_move(atom.clone(), bindings);
    let mut list = list.clone();
    list.children_mut().push(atom);
    Ok(vec![Atom::Expression(list)])
}

#[derive(Clone, Debug)]
pub struct MinimalFoldlAtomOp { }

grounded_op!(MinimalFoldlAtomOp, "_minimal-foldl-atom");

impl Grounded for MinimalFoldlAtomOp {
    fn type_(&self) -> Atom {
        Atom::expr([ARROW_SYMBOL, ATOM_TYPE_EXPRESSION, ATOM_TYPE_ATOM, ATOM_TYPE_VARIABLE, ATOM_TYPE_VARIABLE, ATOM_TYPE_ATOM, ATOM_TYPE_SPACE, ATOM_TYPE_UNDEFINED])
    }

    fn as_execute(&self) -> Option<&dyn CustomExecute> {
        Some(self)
    }
}

impl CustomExecute for MinimalFoldlAtomOp {
    fn execute(&self, args: &[Atom]) -> Result<Vec<Atom>, ExecError> {
        let arg0_error = || ExecError::from("Expression is expected as a first argument");
        let arg1_error = || ExecError::from("Initial value is expected as a second argument");
        let arg2_error = || ExecError::from("Variable is expected as a third argument");
        let arg3_error = || ExecError::from("Variable is expected as a forth argument");
        let arg4_error = || ExecError::from("Operation expression is expected as a fifth argument");
        let arg5_error = || ExecError::from("Atomspace is expected as a sixth argument");

        let list = TryInto::<&ExpressionAtom>::try_into(args.get(0).ok_or_else(arg0_error)?).map_err(|_| arg0_error())?;
        let init = args.get(1).ok_or_else(arg1_error)?;
        let a = TryInto::<&VariableAtom>::try_into(args.get(2).ok_or_else(arg2_error)?).map_err(|_| arg2_error())?;
        let b = TryInto::<&VariableAtom>::try_into(args.get(3).ok_or_else(arg3_error)?).map_err(|_| arg3_error())?;
        let op = args.get(4).ok_or_else(arg4_error)?;
        let space = args.get(5).ok_or_else(arg5_error)?;


        let mut children: Vec<Atom> = list.children().into();
        if children.is_empty() {
            Ok(vec![Atom::expr([RETURN_SYMBOL, init.clone()])])
        } else {
            let head = children.remove(0);
            let tail = Atom::expr(children);
            let mut var_mapper = CachingMapper::new(|var: &VariableAtom| -> Atom {
                if var == a {
                    init.clone()
                } else if var == b {
                    head.clone() 
                } else {
                    // FIXME: do we need clone here?
                    Atom::Variable(var.clone().make_unique())
                }
            });
            let mut step_op = op.clone();
            step_op.iter_mut().for_each(|atom: &mut Atom| {
                match atom {
                    Atom::Variable(var) => *atom = var_mapper.replace(var),
                    _ => {},
                }
            });

            let x = Atom::Variable(VariableAtom::new("x").make_unique());
            let next = Atom::expr([CHAIN_SYMBOL, Atom::expr([METTA_SYMBOL, step_op.clone(), ATOM_TYPE_UNDEFINED, space.clone()]), x.clone(),
                    Atom::expr([EVAL_SYMBOL, Atom::expr([Atom::gnd(self.clone()), tail, x, Atom::Variable(a.clone()), Atom::Variable(b.clone()), op.clone(), space.clone()])]),
                ]);
            log::debug!("MinimalFoldlAtomOp:execute({:?}) -> {}", args, next);
            Ok(vec![next])
        }
    }
}

pub(super) fn register_context_independent_tokens(tref: &mut Tokenizer) {
    let is_equivalent = Atom::gnd(IfEqualOp{});
    tref.register_token(regex(r"if-equal"), move |_| { is_equivalent.clone() });
    let nop_op = Atom::gnd(NopOp{});
    tref.register_token(regex(r"nop"), move |_| { nop_op.clone() });
    let match_op = Atom::gnd(MatchOp{});
    tref.register_token(regex(r"match"), move |_| { match_op.clone() });
    let sealed_op = Atom::gnd(SealedOp{});
    tref.register_token(regex(r"sealed"), move |_| { sealed_op.clone() });
    let eq_op = Atom::gnd(EqualOp{});
    tref.register_token(regex(r"=="), move |_| { eq_op.clone() });
    tref.register_function(GroundedFunctionAtom::new(
        r"_collapse-add-next-atom-from-collapse-bind-result".into(),
        expr!("->" "Expression" "Expression" "Atom"),
        collapse_add_next_atom_from_collapse_bind_result,
    ));
    let superpose_op = Atom::gnd(SuperposeOp{});
    tref.register_token(regex(r"superpose"), move |_| { superpose_op.clone() });
}

pub(super) fn register_context_dependent_tokens(tref: &mut Tokenizer, space: &DynSpace, metta: &Metta) {
    let capture_op = Atom::gnd(CaptureOp::new(space.clone(), metta.settings().clone()));
    tref.register_token(regex(r"capture"), move |_| { capture_op.clone() });
    let pragma_op = Atom::gnd(PragmaOp::new(metta.settings().clone()));
    tref.register_token(regex(r"pragma!"), move |_| { pragma_op.clone() });
    let foldl_atom_op = Atom::gnd(MinimalFoldlAtomOp{});
    tref.register_token(regex(r"_minimal-foldl-atom"), move |_| { foldl_atom_op.clone() });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::metta::runner::run_program;
    use hyperon_atom::matcher::atoms_are_equivalent;
    use crate::space::grounding::metta_space;
    use hyperon_atom::gnd::number::Number;
    use hyperon_common::{assert_eq_no_order, assert_eq_metta_results};

    use std::convert::TryFrom;

    #[test]
    fn metta_superpose() {
        assert_eq_metta_results!(run_program("!(superpose (red yellow green))"),
            Ok(vec![vec![expr!("red"), expr!("yellow"), expr!("green")]]));
        let program = "
            (= (foo) FOO)
            (= (bar) BAR)
            !(superpose ((foo) (bar) BAZ))
        ";
        assert_eq_metta_results!(run_program(program),
            Ok(vec![vec![expr!("FOO"), expr!("BAR"), expr!("BAZ")]]));
    }

    #[test]
    fn metta_collapse() {
        let program = "
            (= (color) red)
            (= (color) green)
            (= (color) blue)
            !(collapse (color))
        ";
        let result = run_program(program).expect("Successful result is expected");
        assert_eq!(result.len(), 1);
        let result = result.get(0).unwrap();
        assert_eq!(result.len(), 1);
        let result = result.get(0).unwrap();
        let actual = <&ExpressionAtom>::try_from(result)
            .expect("Expression atom is expected").children();
        assert_eq_no_order!(actual, vec![expr!("red"), expr!("green"), expr!("blue")]);
    }

    #[test]
    fn metta_case_empty() {
        let result = run_program("!(case Empty ( (ok ok) (Empty nok) ))");
        assert_eq!(result, Ok(vec![vec![expr!("nok")]]));
        let result = run_program("!(case (unify (C B) (C B) ok Empty) ( (ok ok) (Empty nok) ))");
        assert_eq!(result, Ok(vec![vec![expr!("ok")]]));
        let result = run_program("!(case (unify (B C) (C B) ok nok) ( (ok ok) (nok nok) ))");
        assert_eq!(result, Ok(vec![vec![expr!("nok")]]));
        let result = run_program("!(case (unify (B C) (C B) ok Empty) ( (ok ok) (Empty nok) ))");
        assert_eq!(result, Ok(vec![vec![expr!("nok")]]));
    }

    #[test]
    fn metta_case_error() {
        let program = "
            (= (err) (Error (err) \"Test error\"))
            !(case (err) (
              ((Error $a \"Test error\") ())
              ($_ (Error $_ \"Error is expected\"))
              ))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![UNIT_ATOM]]));
    }

    #[test]
    fn test_pragma_interpreter_bare_minimal() {
        let program = "
            (= (bar) baz)
            (= (foo) (bar))
            !(foo)
            !(pragma! interpreter bare-minimal)
            !(foo)
            !(eval (foo))
        ";

        assert_eq_metta_results!(run_program(program),
            Ok(vec![
                vec![expr!("baz")],
                vec![UNIT_ATOM],
                vec![expr!(("foo"))],
                vec![expr!(("bar"))],
            ]));
    }

    #[test]
    fn test_pragma_max_stack_depth() {
        let program = "!(assertEqual (pragma! max-stack-depth -12) (Error (pragma! max-stack-depth -12) UnsignedIntegerIsExpected))";
        assert_eq_metta_results!(run_program(program), Ok(vec![ vec![expr!()] ]));

        let program = "
            !(pragma! max-stack-depth 21)
            !(pragma! max-stack-depth 0)
            (= (fac $n) (if (== $n 0) 1 (* $n (fac (- $n 1)))))
            !(fac 6)
        ";
        assert_eq_metta_results!(run_program(program),
            Ok(vec![
                vec![UNIT_ATOM],
                vec![UNIT_ATOM],
                vec![expr!({Number::Integer(720)})],
            ]));

        let program = "
            (= (fac $n) (if (== $n 0) 1 (* $n (fac (- $n 1)))))
            !(pragma! max-stack-depth 200)
            !(fac 3)
            !(case (fac 6) (
               ((Error $a StackOverflow) ())
               ($_ (Error (fac 6) \"StackOverflow error is expected\")) ))
        ";
        assert_eq_metta_results!(run_program(program),
            Ok(vec![
                vec![UNIT_ATOM],
                vec![Atom::gnd(Number::Integer(6))],
                vec![UNIT_ATOM],
            ]));
    }

    #[test]
    fn use_sealed_to_make_scoped_variable() {
        assert_eq!(run_program("!(let $x (input $x) (output $x))"), Ok(vec![vec![]]));
        assert_eq!(run_program("!(let $x (input $y) (output $x))"), Ok(vec![vec![expr!("output" ("input" y))]]));
        assert_eq!(run_program("!(let (quote ($sv $st)) (sealed () (quote ($x (output $x))))
               (let $sv (input $x) $st))"), Ok(vec![vec![expr!("output" ("input" x))]]));
    }

    #[test]
    fn undefined_result_keeps_the_expected_type() {
        // %Undefined% says nothing about a result, so a value computed by let
        // or car-atom is checked as one computed by an undeclared function.
        let program = r#"
            (= (get-s) "s")
            !(collapse (+ 1 (get-s)))
            !(collapse (+ 1 (let $v (get-s) $v)))
            !(collapse (+ 1 (car-atom ("s"))))
            !(collapse (/ 1 (car-atom ("s"))))
        "#;
        let results = run_program(program).unwrap();
        assert_eq!(results.len(), 4);
        for result in &results {
            let Atom::Expression(answers) = &result[0] else { panic!("a collapsed tuple") };
            assert_eq!(answers.children().len(), 1);
            assert!(atom_is_error(&answers.children()[0]), "{}", answers);
        }
        // A symbol of unknown type still reaches the operation, which decides
        // what a symbolic operand means.
        assert_eq!(run_program("!(/ (let $v a $v) 1)"), run_program("!(/ a 1)"));
    }

    #[test]
    fn undefined_result_is_checked_by_its_value() {
        // chain puts only its own variable into its template, so a result can
        // be a variable which has a value. It answers as that value written in
        // its place: checked, and evaluated unless it was evaluated already.
        let run = |body: &str| run_program(&format!("(: A Type) (: a A) {body}"));
        assert_eq!(run("(: g (-> Number)) (= (g) (chain (unify $y 42 ok no) $_ $y)) !(g)"),
            Ok(vec![vec![expr!({Number::Integer(42)})]]));
        let expected = run("(: g (-> Symbol)) (= (g) 42) !(g)");
        assert!(matches!(&expected, Ok(r) if atom_is_error(&r[0][0])), "{:?}", expected);
        assert_eq!(run("(: g (-> Symbol)) (= (g) (chain (unify $y 42 ok no) $_ $y)) !(g)"), expected);
        // A reducible value is evaluated, as written.
        let bound = run("(= (foo) 5) (= (g) (chain (unify $y (foo) ok no) $_ $y)) !(g)");
        assert_eq!(bound, run("(= (foo) 5) (= (g) (foo)) !(g)"));
        assert_eq!(bound, Ok(vec![vec![expr!({Number::Integer(5)})]]));
        assert_eq!(run("(= (foo) 5) (= (g) (chain (unify $y (foo) ok no) $_ $y)) !(let $v (g) (metta $v %Undefined% &self))"),
            Ok(vec![vec![expr!({Number::Integer(5)})]]));
        // An evaluated value is not evaluated again when a variable inside it
        // has a value later, as it is not when written.
        let saved = "!(let $v (f $x) (let $_ (add-atom &self (= (f 42) changed)) (chain (unify $keep $v yes no) $_1 (chain (unify $x 42 yes no) $_2 (metta READ %Undefined% &self)))))";
        assert_eq!(run(&saved.replace("READ", "$keep")), run(&saved.replace("READ", "$v")));
        assert_eq!(run(&saved.replace("READ", "$keep")), Ok(vec![vec![expr!("f" {Number::Integer(42)})]]));
        // An error is an answer as it is, also one whose head is a variable
        // standing for Error, and its payload is not evaluated.
        assert_eq!(run("(: g (-> Number)) (= (g) (chain (unify $y (Error x bad) ok no) $_ $y)) !(g)"),
            Ok(vec![vec![expr!("Error" "x" "bad")]]));
        let error = Ok(vec![vec![expr!("Error" ("effect") "Code" "why")]]);
        assert_eq!(run("(= (effect) done) (: g (-> Number)) (= (g) (chain (unify $out ($h (effect) Code why) ok no) $_0 (chain (unify $h Error ok no) $_1 $out))) !(g)"),
            error);
        assert_eq!(run("(= (effect) done) !(chain (unify $h Error ok no) $_1 (metta ($h (effect) Code why) %Undefined% &self))"),
            error);
    }

    #[test]
    fn evaluated_result_is_checked_at_the_demand() {
        // An evaluated expression is not evaluated again, but it meets a
        // demand as any other value does.
        let types = "(: A Type) (: a A) (: Box (-> $t Type)) (: box (-> $t (Box $t)))";
        let run = |body: &str| run_program(&format!("{types} {body}"));
        let expected = run("(: g (-> Number)) (= (g) (box 42)) !(g)");
        assert!(matches!(&expected, Ok(r) if atom_is_error(&r[0][0])), "{:?}", expected);
        assert_eq!(run("(: g (-> Number)) (= (g) (case (box 42) (($v $v)))) !(g)"), expected);
        // A type variable without a value takes the expression's type.
        let same = "(: same (-> $t $t $t)) (= (same $x $y) $x)";
        let expected = run(&format!("{same} !(same (let $v (box 42) $v) (let $w (box a) $w))"));
        assert!(matches!(&expected, Ok(r) if atom_is_error(&r[0][0])), "{:?}", expected);
        assert_eq!(run(&format!("{same} !(same (case (box 42) (($v $v))) (case (box a) (($w $w))))")), expected);
        assert_eq!(run("!(let $v (box 42) (chain (metta $v $t &self) $_ $t))"),
            Ok(vec![vec![expr!("Box" "Number")]]));
        // A type variable whose value is %Undefined% or a meta-type demands
        // that, as written.
        assert_eq!(run("!(let $v (f a) (let $_ (add-atom &self (: f (-> Number Number))) (chain (unify $t %Undefined% ok no) $ignored (metta $v $t &self))))"),
            Ok(vec![vec![expr!("f" "a")]]));
        assert_eq!(run("(: h (-> Number T)) !(let $v (h 7) (chain (unify $t Expression ok no) $_ (metta $v $t &self)))"),
            Ok(vec![vec![expr!("h" {Number::Integer(7)})]]));
        // An expression whose every typing is an error answers with those
        // errors, as its evaluation does.
        let evaluated = run("!(let $v (f a) (let $_ (add-atom &self (: f (-> Number Number))) (metta $v Number &self)))");
        assert_eq!(evaluated, run("!(let $_ (add-atom &self (: f (-> Number Number))) (metta (f a) Number &self))"));
        assert!(matches!(&evaluated, Ok(r) if r[0].len() == 1 && atom_is_error(&r[0][0])), "{:?}", evaluated);
    }

    #[test]
    fn declared_expression_result_still_evaluates_its_body() {
        let program = "
            (: as-expression (-> Expression))
            (= (as-expression) (calculate-expression))
            (= (calculate-expression) (completed))
            !(metta (as-expression) $type &self)
        ";
        assert_eq!(run_program(program), Ok(vec![vec![Atom::expr([sym!("completed")])]]));
    }

    #[test]
    fn let_op_variables_visibility_pr262() {
        let program = "
            ;; Knowledge
            (→ P Q)
            (→ Q R)

            ;; Rule
            (= (rule (→ $p $q) (→ $q $r)) (→ $p $r))

            ;; Query (does not work as expected)
            (= (query $kb)
               (let* (($pq (→ $p $q))
                      ($qr (→ $q $r)))
                 (match $kb
                   ;; Premises
                   (, $pq $qr)
                   ;; Conclusion
                   (rule $pq $qr))))

            ;; Call
            !(query &self)
            ;; [(→ P R)]
        ";
        assert_eq_metta_results!(run_program(program), Ok(vec![vec![expr!("→" "P" "R")]]));
    }

    #[test]
    fn sealed_op_runner() {
        let nested = run_program("!(sealed ($c) (quote (= ($a $x $c) ($b))))");
        let simple_replace = run_program("!(sealed ($z $x) (quote (= ($y $z))))");

        assert!(atoms_are_equivalent(&nested.unwrap()[0][0], &expr!("quote" ("=" (a b c) (z)))));
        assert!(atoms_are_equivalent(&simple_replace.unwrap()[0][0], &expr!("quote" ("=" (y z)))));
    }

    #[test]
    fn match_op() {
        let space = metta_space("(A B)");
        let match_op = MatchOp{};
        let actual = match_op.execute_bindings(&mut vec![expr!({space}), expr!("A" "B"), expr!("B" "A")]);
        assert!(actual.is_ok());
        assert_eq!(actual.unwrap().collect::<Vec<(Atom, Option<Bindings>)>>(), vec![(expr!("B" "A"), Some(Bindings::new()))]);
    }

    #[test]
    fn match_op_issue_530() {
        let space = metta_space("(A $a $a)");
        let match_op = MatchOp{};
        let actual = match_op.execute_bindings(&mut vec![expr!({space}), expr!("A" x y), expr!("A" x y)]);
        assert!(actual.is_ok());
        assert_eq!(actual.unwrap().collect::<Vec<(Atom, Option<Bindings>)>>(), vec![(expr!("A" x y), Some(bind!{ x: expr!(y) }))]);
    }

    #[test]
    fn nop_op() {
        assert_eq!(NopOp{}.execute(&mut vec![]), unit_result());
    }

    #[test]
    fn sealed_op_execute() {
        let val = SealedOp{}.execute(&mut vec![expr!(x z), expr!("="(y z))]);
        assert!(atoms_are_equivalent(&val.unwrap()[0], &expr!("="(y z))));
    }
}
