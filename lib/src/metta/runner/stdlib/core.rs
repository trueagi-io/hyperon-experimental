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
    use hyperon_atom::gnd::str::Str;
    use super::*;
    use crate::metta::runner::run_program;
    use hyperon_atom::matcher::atoms_are_equivalent;
    use crate::space::grounding::metta_space;
    use hyperon_atom::gnd::number::Number;
    use hyperon_common::{assert_eq_no_order, assert_eq_metta_results};

    use std::convert::TryFrom;

    #[test]
    fn identical_types_match_with_a_space_inside() {
        // An empty space matches no atom, itself included, but the type
        // (T &types) is still identical to itself.
        let program = "
            !(bind! &types (new-space))
            (: T (-> SpaceType Type))
            (: item (T &types))
            (: g (-> (T &types) R))
            !(get-type (g item))
            !(metta item (T &types) &self)
        ";
        assert_eq!(run_program(program), Ok(vec![vec![UNIT_ATOM], vec![sym!("R")], vec![sym!("item")]]));
    }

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
    fn metta_collapse_keeps_private_variables_apart() {
        let program = "
            (= (gate $x) (v $u $u))
            (= (gate $x) (v $u $u))
            !(let ((v $a $b) (v $c $d)) (collapse (gate ok)) (same (== $a $b) (== $c $d) (== $a $c)))
        ";
        assert_eq!(run_program(program), run_program("!(same True True False)"));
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
    fn indexed_vector_answers_keep_their_type() {
        let program = r#"
            (: VecN (-> $t Number Type))
            (: NilN (VecN $t 0))
            (: ConsN (-> $t (VecN $t $n) (VecN $t (+ $n 1))))
            (: dropN (-> (VecN $t $n) (VecN $t (- $n 1))))
            (= (dropN (ConsN $x $xs)) $xs)
            !(dropN (ConsN "1" NilN))
            !(dropN (ConsN "2" (ConsN "1" NilN)))
        "#;
        assert_eq!(run_program(program), Ok(vec![
            vec![sym!("NilN")],
            vec![expr!("ConsN" {Str::from_str("1")} "NilN")],
        ]));
    }

    #[test]
    fn type_conversion_leaves_parts_with_variables() {
        // `(F $b)` has no value before `$b` is known. Evaluating it with `$b`
        // replaced by a symbol would compare that symbol with `True` and
        // choose `Bool`, though `(F True)` is `Nat`.
        let program = "
            (: Nat Type)
            (: Tag (-> Bool Type))
            (: zero Nat)
            (: tagT (Tag True))
            (= (F $x) (if (== $x True) Nat Bool))
            (= (G True) Nat)
            (= (G $x) Bool)
            (: f-first (-> (F $b) (Tag $b) Symbol))
            (: f-last (-> (Tag $b) (F $b) Symbol))
            (: g-first (-> (G $b) (Tag $b) Symbol))
            !(collapse (get-type (f-first False tagT)))
            !(collapse (get-type (f-last tagT False)))
            !(collapse (get-type (f-last tagT zero)))
            !(collapse (get-type (g-first False tagT)))
        ";
        let accepted = Atom::expr([sym!("Symbol")]);
        assert_eq!(run_program(program), Ok(vec![
            vec![UNIT_ATOM], vec![UNIT_ATOM], vec![accepted], vec![UNIT_ATOM],
        ]));
    }

    #[test]
    fn type_computed_as_atom_is_atom() {
        let program = "
            (: Nat Type)
            (: Z Nat)
            (= (Dyn) Atom)
            (: Packet (-> Number Expression))
            (: takes-dyn (-> (Dyn) Symbol))
            (: raw (-> (Dyn)))
            (= (raw) (Packet 7))
            !(get-type (takes-dyn Z))
            !(raw)
        ";
        assert_eq!(run_program(program), Ok(vec![
            vec![sym!("Symbol")],
            vec![expr!("Packet" {Number::Integer(7)})],
        ]));
    }

    #[test]
    fn computed_types_of_issue_183_are_equal() {
        // The rule's result type evaluates to the type declared for the proof.
        let program = "
            (: TruthValue Type)
            (: PrCnt (-> Number Number TruthValue))
            (: ≞ (-> $ev $tv Type))
            (= (ded_formula ($pqtv $qrtv)) (PrCnt 1 0))
            (: ImplicationDeduction
                (-> (≞ (→ $p $q) $pqtv)
                    (≞ (→ $q $r) $qrtv)
                    (≞ (→ $p $r) (ded_formula ($pqtv $qrtv)))))
            (: Predicate Type)
            (: → (-> Predicate Predicate Type))
            (: P Predicate)
            (: R Predicate)
            (: Q Predicate)
            (: pq (≞ (→ P Q) (PrCnt 1 0.5)))
            (: qr (≞ (→ Q R) (PrCnt 1 0.5)))
            (: pr_prf (-> (≞ (→ P R) (PrCnt 1 0))))
            !(get-type (= (pr_prf) (ImplicationDeduction pq qr)))
            !(get-type (= (pr_prf) qr))
        ";
        let results = run_program(program).unwrap();
        assert!(!results[0].is_empty() && !results[0].iter().any(atom_is_error), "{:?}", results[0]);
        assert!(results[1].is_empty() || results[1].iter().all(atom_is_error), "{:?}", results[1]);
    }

    #[test]
    fn conversion_does_not_check_against_a_held_type() {
        let program = "
            (: Nat Type) (: Z Nat) (: Bool Type) (: yes Bool)
            (: Choice (-> Atom Type))
            (= (Choice $t) (function (chain (metta Z $t &self) $r
                             (unify $r Z (return Nat) (return Bool)))))
            (: check (-> (Choice $t) Result))
            (: check-known (-> (: $t Atom) (Choice $t) Result))
            !(get-type (check yes))
            !(get-type (check Z))
            !(get-type (check-known Nat Z))
            !(get-type (check-known Bool yes))
        ";
        // Whether Z has the type $t depends on $t, so (Choice $t) stays as
        // written; a known $t decides it.
        assert_eq!(run_program(program), Ok(vec![vec![], vec![],
            vec![sym!("Result")], vec![sym!("Result")]]));
    }

    #[test]
    fn a_type_computed_as_atom_is_gradual_like_a_declared_one() {
        let program = "
            (: Nat Type)
            (= (Dyn) Atom) (= (Kind) Symbol)
            (: raw (-> (Dyn)))
            (: declared (-> Atom))
            (: want-nat (-> Nat Result))
            (: want-kind (-> (Kind) Symbol))
            !(get-type (want-nat (declared)))
            !(get-type (want-nat (raw)))
            !(get-type (want-kind (raw)))
        ";
        // Atom fits Nat whether written or computed, but not the narrower Symbol.
        assert_eq!(run_program(program), Ok(vec![vec![sym!("Result")], vec![sym!("Result")], vec![]]));
    }

    #[test]
    fn special_forms_keep_their_tuple_readings_and_declarations() {
        let program = "
            (: let Marker)
            (: A Type) (: a A)
            (: (f a) Declared)
            (: f (-> A A))
            !(get-type (let a a a))
            !(get-type (f a))
        ";
        // A head with a data type still gives the tuple of its parts' types,
        // and an expression's own declaration is still found.
        assert_eq!(run_program(program), Ok(vec![
            vec![expr!("Marker" "A" "A" "A"), sym!("A")],
            vec![sym!("Declared"), sym!("A")],
        ]));
    }

    #[test]
    fn argument_order_does_not_decide_typability() {
        // (F $b) is known only after the second argument binds $b. The call
        // is well typed in either order; an ill-typed call is still refused.
        let program = "
            (: Nat Type)
            (: Tag (-> Bool Type))
            (: zero Nat)
            (: tagT (Tag True))
            (= (F $x) (if (== $x True) Nat Bool))
            (: f-first (-> (F $b) (Tag $b) Symbol))
            (: f-last (-> (Tag $b) (F $b) Symbol))
            (= (f-first $v $t) first)
            (= (f-last $t $v) last)
            !(collapse (get-type (f-first zero tagT)))
            !(collapse (get-type (f-last tagT zero)))
            !(collapse (get-type (f-first False tagT)))
            !(f-first zero tagT)
            !(f-last tagT zero)
        ";
        let accepted = Atom::expr([sym!("Symbol")]);
        assert_eq!(run_program(program), Ok(vec![
            vec![accepted.clone()], vec![accepted], vec![UNIT_ATOM],
            vec![sym!("first")], vec![sym!("last")],
        ]));
    }

    #[test]
    fn argument_order_does_not_decide_the_typings() {
        // A typing that a parameter rejects only while it is open still
        // counts once later arguments bind it, also when another typing of
        // the same argument fits at once: both orders give both results.
        let program = "
            (: Tag (-> Bool Type))
            (: Nat Type)
            (: R (-> Bool Type))
            (= (F True) Nat)
            (= (F False) Nat)
            (: value (F True))
            (: value Nat)
            (: tag (Tag True))
            (: tag (Tag False))
            (: first (-> (F $b) (Tag $b) (R $b)))
            (: last (-> (Tag $b) (F $b) (R $b)))
            !(get-type (first value tag))
            !(get-type (last tag value))
        ";
        let typings = |results: &Vec<Atom>| {
            let mut typings: Vec<String> = results.iter().map(|typ| typ.to_string()).collect();
            typings.sort();
            typings.dedup();
            typings
        };
        let results = run_program(program).unwrap();
        assert_eq!(typings(&results[0]), vec!["(R False)", "(R True)"]);
        assert_eq!(typings(&results[1]), vec!["(R False)", "(R True)"]);
    }

    #[test]
    fn arguments_that_each_bind_what_the_other_waits_for() {
        // The first argument binds $a and leaves (G $b) waiting; the second
        // binds $b and leaves (G $a) waiting. Both are decided at the end,
        // in either order of the parameters.
        let program = "
            (: Nat Type)
            (: Tag (-> Bool Type))
            (: R2 (-> Bool Bool Type))
            (: Pair (-> Type Type Type))
            (= (G True) Nat)
            (= (G False) Nat)
            (: left (Pair (Tag True) Nat))
            (: right (Pair (Tag False) Nat))
            (: both (-> (Pair (Tag $a) (G $b)) (Pair (Tag $b) (G $a)) (R2 $a $b)))
            (: both-swapped (-> (Pair (Tag $b) (G $a)) (Pair (Tag $a) (G $b)) (R2 $a $b)))
            !(get-type (both left right))
            !(get-type (both-swapped right left))
        ";
        let results = run_program(program).unwrap();
        let typings: Vec<Vec<String>> = results.iter().map(|r| r.iter().map(|t| t.to_string()).collect()).collect();
        assert_eq!(typings, vec![vec!["(R2 True False)"], vec!["(R2 True False)"]]);
    }

    #[test]
    fn comparing_computed_types_does_not_choose_an_index_early() {
        // Both applications of F mean Nat. An exact match against F True
        // is not evidence that the index has to be True.
        let program = "
            (: Nat Type)
            (: Tag (-> Bool Type))
            (: R (-> Bool Type))
            (= (F True) Nat)
            (= (F False) Nat)
            (: yes (F True))
            (: no (F False))
            (: tag (Tag False))
            (: first (-> (F $b) (Tag $b) (R $b)))
            (: last (-> (Tag $b) (F $b) (R $b)))
            (: either (-> (F $b) (F $b) (R $b)))
            (: Pair (-> Type Type Type))
            (: same (Pair $a $a))
            (: aliased (-> (Pair $u $v) (F $v) (Tag $u) (R $v)))
            (= (first $v $t) (r $t))
            (= (last $t $v) (r $t))
            !(get-type (first yes tag))
            !(get-type (last tag yes))
            !(first yes tag)
            !(last tag yes)
            !(get-type (aliased same yes tag))
            !(get-type (either yes no))
            !(get-type (either no yes))
        ";
        let results = run_program(program).unwrap();
        use hyperon_atom::gnd::bool::Bool;
        let false_type = expr!("R" {Bool(false)});
        let true_type = expr!("R" {Bool(true)});
        assert_eq!(results[0], vec![false_type.clone()]);
        assert_eq!(results[1], vec![false_type.clone()]);
        assert_eq!(results[2], vec![expr!("r" "tag")]);
        assert_eq!(results[3], vec![expr!("r" "tag")]);
        assert_eq!(results[4], vec![false_type.clone()]);
        for types in &results[5..] {
            assert_eq!(types.len(), 2);
            assert!(types.contains(&true_type) && types.contains(&false_type));
        }
    }

    #[test]
    fn pending_type_comparison_accounts_for_computed_arguments() {
        let program = "
            (: Nat Type)
            (: Tag (-> Bool Type))
            (= (F 2 True) Nat)
            (: zero Nat)
            (: yes (Tag True))
            (: no (Tag False))
            (: first (-> (F (+ 1 1) $b) (Tag $b) Symbol))
            (: last (-> (Tag $b) (F (+ 1 1) $b) Symbol))
            !(get-type (first zero yes))
            !(get-type (last yes zero))
            !(get-type (first zero no))
            !(get-type (last no zero))
        ";
        assert_eq!(run_program(program), Ok(vec![
            vec![sym!("Symbol")], vec![sym!("Symbol")], vec![], vec![],
        ]));
    }

    #[test]
    fn one_argument_can_supply_its_own_index() {
        let program = "
            (: Nat Type)
            (: R (-> Bool Type))
            (: Pair (-> Type Bool Type))
            (: Riap (-> Bool Type Type))
            (= (F True) Nat)
            (= (F False) Nat)
            (: p (Pair (F True) False))
            (: q (Riap False (F True)))
            (: f (-> (Pair (F $b) $b) (R $b)))
            (: g (-> (Riap $b (F $b)) (R $b)))
            !(get-type (f p))
            !(get-type (g q))
        ";
        let expected = expr!("R" {hyperon_atom::gnd::bool::Bool(false)});
        assert_eq!(run_program(program), Ok(vec![vec![expected.clone()], vec![expected]]));
    }

    #[test]
    fn equation_can_reduce_an_arrow_application() {
        let program = "
            (: Nat Type)
            (: Tag (-> Bool Type))
            (= (-> True Symbol) Nat)
            (= (-> False Symbol) Nat)
            (: zero Nat)
            (: tag (Tag False))
            (: first (-> (-> $b Symbol) (Tag $b) Symbol))
            (: last (-> (Tag $b) (-> $b Symbol) Symbol))
            !(get-type (first zero tag))
            !(get-type (last tag zero))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![sym!("Symbol")], vec![sym!("Symbol")]]));
    }

    #[test]
    fn embedded_instruction_can_reduce_an_open_type() {
        let program = "
            (: Nat Type)
            (: Tag (-> Bool Type))
            (: zero Nat)
            (: tag (Tag True))
            (: first (-> (unify $b True Nat Bool) (Tag $b) Symbol))
            (: last (-> (Tag $b) (unify $b True Nat Bool) Symbol))
            !(get-type (first zero tag))
            !(get-type (last tag zero))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![sym!("Symbol")], vec![sym!("Symbol")]]));
    }

    #[test]
    fn computed_type_can_observe_its_argument_syntax() {
        let program = "
            (: Nat Type)
            (: Pair (-> Bool Atom Type))
            (: R (-> Bool Type))
            (= (G True) Symbol)
            (= (G False) Symbol)
            (= (Pair False (G True)) Nat)
            (= (Pair False (G False)) Bool)
            (: value (Pair False (G True)))
            (: check (-> (Pair $b (G $b)) (R $b)))
            !(get-type (check value))
            !(Pair False (G True))
            !(Pair False (G False))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![], vec![sym!("Nat")], vec![sym!("Bool")]]));
    }

    #[test]
    fn type_conversion_does_not_run_grounded_effects() {
        let program = "
            (: zero Nat)
            (= (Effect) (let $_ (add-atom &self touched) Nat))
            (: effectful (-> (Effect) Symbol))
            !(collapse (get-type (effectful zero)))
            !(collapse (match &self touched unexpected))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![UNIT_ATOM], vec![UNIT_ATOM]]));
    }

    #[test]
    fn conversion_discards_abandoned_deep_frames() {
        for terminal in [
            "(chain (eval (add-atom &self touched)) $_ (return Nat))",
            "(superpose-bind ())",
        ] {
            let program = format!("
                (: zero Nat)
                (= (Deep $n)
                    (function
                        (unify $n 0
                            {terminal}
                            (chain (eval (- $n 1)) $m
                                (chain (eval (Deep $m)) $answer (return $answer))))))
                (: take (-> (Deep 11000) Symbol))
                !(collapse (get-type (take zero)))
                !(collapse (match &self touched unexpected))
            ");
            assert_eq!(run_program(&program), Ok(vec![vec![UNIT_ATOM], vec![UNIT_ATOM]]));
        }
    }

    #[test]
    fn conversion_discards_answers_if_an_alternative_is_blocked() {
        let program = "
            (: zero Nat)
            (= (Left) Nat)
            (= (Left) (let $_ (add-atom &self touched) Nat))
            (= (Right) (let $_ (add-atom &self touched) Nat))
            (= (Right) Nat)
            (: take-left (-> (Left) Symbol))
            (: take-right (-> (Right) Symbol))
            !(collapse (get-type (take-left zero)))
            !(collapse (get-type (take-right zero)))
            !(collapse (match &self touched unexpected))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![UNIT_ATOM], vec![UNIT_ATOM], vec![UNIT_ATOM]]));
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
    fn meta_type_demanded_through_a_variable() {
        // The result type $out is set to the demanded meta-type, and the
        // result is then checked against $out.
        let program = "
            (: T Type) (: x T)
            (: seven (-> $out)) (= (seven) 7)
            (: ex (-> $out)) (= (ex) x)
            (: eight (-> Number)) (= (eight) 8)
            (: indirect (-> $out)) (= (indirect) (eight))
            (: g (-> Grounded R)) (= (g $x) (got $x))
            !(metta (seven) Grounded &self)
            !(metta (ex) Symbol &self)
            !(g (seven))
            !(metta (indirect) Grounded &self)
        ";
        // (indirect) demands Grounded of (eight) through $out, as
        // (metta (eight) Grounded &self) does in writing: the declared
        // result type Number is compared with it before the call.
        assert_eq!(run_program(program), Ok(vec![
            vec![expr!({Number::Integer(7)})],
            vec![sym!("x")],
            vec![expr!("got" {Number::Integer(7)})],
            vec![expr!("Error" ("eight") ("BadType" "Grounded" "Number"))],
        ]));
    }

    #[test]
    fn meta_type_inferred_for_a_result_does_not_hold_its_computation() {
        for kind in ["Atom", "Expression"] {
            let program = format!("
                (: Box (-> Type Type))
                (: tag (Box {kind}))
                (: f (-> (Box $t) $t))
                (= (f $x) (effect))
                (: effect (-> %Undefined%))
                (= (effect) (add-atom &self did-run))
                !(metta (effect) {kind} &self)
                !(match &self did-run seen)
                !(f tag)
                !(match &self did-run seen)
            ");
            assert_eq!(run_program(&program), Ok(vec![
                vec![expr!(("effect"))], vec![], vec![expr!()], vec![sym!("seen")],
            ]), "{kind}");
        }
    }

    #[test]
    fn meta_type_inferred_for_a_result_checks_each_answer() {
        let program = "
            (: tag Expression)
            (: f (-> $t $t))
            (= (f $x) (answer))
            (: answer (-> %Undefined%))
            (= (answer) (left))
            (= (answer) (right))
            (= (answer) 7)
        ";
        let two_good = format!("{program} !(f tag)");
        assert_eq_metta_results!(run_program(&two_good), Ok(vec![vec![expr!(("left")), expr!(("right"))]]));

        let one_bad = "
            (: tag Expression)
            (: f (-> $t $t))
            (= (f $x) 7)
            !(f tag)
        ";
        assert_eq!(run_program(one_bad), Ok(vec![vec![expr!("Error" {Number::Integer(7)}
            ("BadType" "Expression" "Number"))]]));

        // Each alternative is checked before errors are set aside, and
        // duplicates stay.
        let alternatives = "
            (: tag Expression)
            (: f (-> $t $t))
            (= (f $x) (superpose ((left) (left) 7 Empty (Error src why))))
            !(f tag)
        ";
        assert_eq_metta_results!(run_program(alternatives), Ok(vec![vec![expr!(("left")), expr!(("left"))]]));

        // With no answer of the right kind, the errors are the answers.
        let only_errors = "
            (: tag Expression)
            (: f (-> $t $t))
            (= (f $x) (superpose (7 Empty (Error src why))))
            !(f tag)
        ";
        assert_eq_metta_results!(run_program(only_errors), Ok(vec![vec![
            expr!("Error" "src" "why"),
            expr!("Error" {Number::Integer(7)} ("BadType" "Expression" "Number")),
        ]]));
    }

    #[test]
    fn meta_type_demanded_through_a_variable_casts_as_written() {
        // A symbol declared Expression passes a written Expression demand by
        // its type, and the same demand held by a variable agrees.
        let program = "
            (: tok Expression)
            (: tag Expression)
            (: f (-> $t $t))
            (= (f $x) tok)
            !(metta tok Expression &self)
            !(chain (unify $m Expression ok Empty) $k (metta tok $m &self))
            !(f tag)
        ";
        assert_eq!(run_program(program), Ok(vec![vec![sym!("tok")], vec![sym!("tok")], vec![sym!("tok")]]));
    }

    #[test]
    fn meta_type_demanded_through_a_variable_checks_a_variable_by_its_value() {
        // An answer which is a variable with a value, as chain returns when its
        // template names a variable of the nested instruction, is its value.
        let program = "
            (: e Expression)
            (: k (-> $t $t))
            (= (k $x) (chain (unify $y (ok) ok no) $_ $y))
            !(k e)
            (: f (-> $t $t))
            (= (f $x) (chain (unify $y 42 ok no) $_ $y))
            !(f e)
        ";
        assert_eq!(run_program(program), Ok(vec![
            vec![expr!(("ok"))],
            vec![expr!("Error" {Number::Integer(42)} ("BadType" "Expression" "Number"))],
        ]));
        // An answer whose head stands for Error is an error, so another
        // answer is selected over it.
        let program = "
            (: e Expression)
            (: k (-> $t $t))
            (= (k $x) (chain (unify $out ($h (effect) Code why) ok no) $_0 (chain (unify $h Error ok no) $_1 $out)))
            (= (k $x) (fine))
            !(k e)
        ";
        assert_eq!(run_program(program), Ok(vec![vec![expr!(("fine"))]]));
    }

    #[test]
    fn meta_type_demanded_through_a_variable_returns_an_error_as_it_is() {
        // An error is an answer: it is returned as it is, and its payload
        // does not run.
        let program = "
            (: Error (-> %Undefined% Atom Atom ErrorType))
            (: effect (-> %Undefined%))
            (= (effect) (add-atom &self seen))
            !(collapse (chain (unify $m Expression ok Empty) $k
                (metta (Error (effect) Code why) $m &self)))
            !(collapse (match &self seen seen))
        ";
        assert_eq!(run_program(program), Ok(vec![
            vec![expr!((("Error" ("effect") "Code" "why")))],
            vec![expr!()],
        ]));
    }

    #[test]
    fn meta_type_inferred_expression_checks_answers_as_written() {
        // u has no type and tag is declared Expression, so both pass a
        // written Expression demand by their types; 7 is a Number. A call
        // declared (Pair Number Number) which produces an expression passes
        // the inferred Expression demand by its answer.
        let program = "
            (: tag Expression)
            (: first (-> $t $t $t))
            (= (first $a $b) $a)
            (: Box (-> Type Type))
            (: b (Box Expression))
            (: f (-> (Box $t) $t))
            (= (f $x) (superpose ((left) tag 7)))
            (: MkPair (-> $a $b (Pair $a $b)))
            (: mk (-> (Pair Number Number)))
            (= (mk) (MkPair 1 2))
            (: g (-> (Box $t) $t))
            (= (g $x) (mk))
            !(first u tag)
            !(f b)
            !(g b)
        ";
        assert_eq_metta_results!(run_program(program), Ok(vec![
            vec![sym!("u")],
            vec![expr!(("left")), sym!("tag")],
            vec![expr!("MkPair" {Number::Integer(1)} {Number::Integer(2)})],
        ]));
    }

    #[test]
    fn meta_type_inferred_atom_accepts_any_answer() {
        let program = "
            (: Box (-> Type Type))
            (: b (Box Atom))
            (: f (-> (Box $t) $t))
            (= (f $x) 7)
            !(f b)
            (: eight (-> Number))
            (= (eight) (let $_ (add-atom &self did-run) 8))
            (: g (-> (Box $t) $t))
            (= (g $x) (eight))
            !(g b)
            !(match &self did-run seen)
        ";
        assert_eq!(run_program(program), Ok(vec![
            vec![expr!({Number::Integer(7)})],
            vec![expr!({Number::Integer(8)})],
            vec![sym!("seen")],
        ]));
    }

    #[test]
    fn meta_type_variable_demanded_through_a_variable() {
        let program = "
            (: mk-var (-> $out)) (= (mk-var) $v)
            (: seven (-> $out)) (= (seven) 7)
            !(let $r (metta (mk-var) Variable &self) (get-metatype $r))
            !(metta (seven) Variable &self)
        ";
        assert_eq!(run_program(program), Ok(vec![
            vec![sym!("Variable")],
            vec![expr!("Error" {Number::Integer(7)} ("BadType" "Variable" "Number"))],
        ]));
    }

    #[test]
    fn meta_type_inferred_for_a_parameter_does_not_hold_the_argument() {
        // $t becomes Atom from the demanded result type, but the argument
        // is still evaluated: only a written parameter type holds it.
        let program = "
            (: R (-> Type Type))
            (: f (-> $t (R $t)))
            (: result (R Atom))
            (= (f $x) result)
            (: effect (-> %Undefined%))
            (= (effect) (add-atom &self did-run))
            !(metta (f (effect)) (R Atom) &self)
            !(match &self did-run seen)
        ";
        assert_eq!(run_program(program), Ok(vec![vec![sym!("result")], vec![sym!("seen")]]));
    }

    #[test]
    fn sealed_op_execute() {
        let val = SealedOp{}.execute(&mut vec![expr!(x z), expr!("="(y z))]);
        assert!(atoms_are_equivalent(&val.unwrap()[0], &expr!("="(y z))));
    }
    const ACCEPTING_SPACE: &str = "
        !(bind! &accept (new-space))
        !(add-atom &accept AType)
        !(add-atom &accept BType)
        (: T (-> Atom Type))
    ";

    #[test]
    fn type_variable_keeps_its_value_for_arguments() {
        // (T &accept) matches both (T AType) and (T BType), which do not
        // match each other. x-a sets $t to (T AType), and x-acc matches that
        // value without replacing it, so x-b does not fit; get-type agrees.
        let program = format!("{}{}", ACCEPTING_SPACE, "
            (: x-acc (T &accept))
            (: x-a (T AType))
            (: x-b (T BType))
            (: f (-> $t $t $t R))
            (= (f $x $y $z) ok)
            !(get-type (f x-acc x-a x-b))
            !(get-type (f x-a x-acc x-b))
            !(f x-a x-acc x-b)
        ");
        let results = run_program(&program).unwrap();
        assert_eq!(results[3], vec![sym!("R")]);
        assert_eq!(results[4], vec![]);
        assert_eq!(results[5], vec![expr!("Error" ("f" "x-a" "x-acc" "x-b") ("BadArgType" {Number::Integer(3)} ("T" "AType") ("T" "BType")))]);
    }

    #[test]
    fn type_variable_keeps_its_value_for_a_result() {
        // Checking the call sets $out to the expected (T AType). The operator
        // f-acc's (T &accept) matches it without replacing it, so the result
        // of type (T BType) is checked against (T AType).
        let program = format!("{}{}", ACCEPTING_SPACE, "
            (: item-b (T BType))
            (: f-acc (-> (T &accept)))
            (= (f-acc) item-b)
            (: (get-fn) (-> $out))
            (= (get-fn) f-acc)
            !(metta ((get-fn)) (T AType) &self)
        ");
        assert_eq!(run_program(&program).unwrap()[3],
            vec![expr!("Error" "item-b" ("BadType" ("T" "AType") ("T" "BType")))]);
    }

    #[test]
    fn type_variable_with_a_wildcard_value_accepts_any_type() {
        // $t stands for Atom or %Undefined%, which match any type.
        let program = "
            (: Box (-> Type Type))
            (: ba (Box Atom))
            (: bu (Box %Undefined%))
            (: n Number)
            (: hb (-> (Box $t) $t R))
            (= (hb $b $x) (got $x))
            !(get-type (hb ba n))
            !(hb ba n)
            !(get-type (hb bu n))
            !(hb bu n)
        ";
        assert_eq!(run_program(program), Ok(vec![vec![sym!("R")], vec![expr!("got" "n")],
            vec![sym!("R")], vec![expr!("got" "n")]]));
    }

    #[test]
    fn type_variable_keeps_an_identical_value() {
        // $t stands for (T &empty), which is identical to the next argument's
        // type though the empty space refuses even itself.
        let program = "
            !(bind! &empty (new-space))
            (: T (-> Atom Type))
            (: e (T &empty))
            (: f (-> $t $t R))
            (= (f $x $y) ok)
            (: id (-> $t $t))
            (= (id $x) $x)
            !(get-type (f e e))
            !(f e e)
            !(id e)
        ";
        let results = run_program(program).unwrap();
        assert_eq!(results[1..3], [vec![sym!("R")], vec![sym!("ok")]]);
        assert!(!results[3].is_empty() && results[3].iter().all(|answer| *answer == sym!("e")));
    }

    #[test]
    fn type_variable_with_a_wildcard_value_does_not_take_an_ill_typed_argument() {
        // $t stands for Atom, which fits any argument which has a type. An
        // argument is evaluated here, so its own type error stands.
        let program = "
            (: Box (-> Type Type))
            (: ba (Box Atom))
            (: bad (-> String Number))
            (: hb (-> (Box $t) $t R))
            (= (hb $b $x) (got $x))
            !(get-type (hb ba (bad 1)))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![]]));
    }

    #[test]
    fn meta_type_held_by_a_parameter_variable_checks_the_argument_kind() {
        // $t stands for Symbol: a symbol fits whatever its type, as for a
        // parameter written Symbol. For a variable's meta-type an expression
        // is evaluated rather than held, and its own type is checked.
        let program = "
            (: Box (-> Type Type))
            (: box-symbol (Box Symbol))
            (: box-expression (Box Expression))
            (: n Number)
            (: a Atom)
            (: bad (-> String Number))
            (: h (-> (Box $t) $t R))
            (= (h $b $x) (got $x))
            !(get-type (h box-symbol n))
            !(h box-symbol n)
            !(get-type (h box-symbol a))
            !(h box-symbol a)
            !(h box-expression (let $_ (add-atom &self seen) (x y)))
            !(match &self seen yes)
            !(get-type (h box-expression (bad 1)))
        ";
        assert_eq!(run_program(program), Ok(vec![vec![sym!("R")], vec![expr!("got" "n")],
            vec![sym!("R")], vec![expr!("got" "a")], vec![expr!("got" ("x" "y"))], vec![sym!("yes")],
            vec![]]));
    }
}
