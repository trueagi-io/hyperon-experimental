//! Contains Rust functions working on types. All MeTTa
//! specific constants are exported as a part of [metta] module.
//!
//! To designate the atom `a` has a type `A` one need add to the space the
//! expression `(: a A)`. One can also assign a type to type, for example to
//! designate `A` is a type add `(: A Type)`. `->` is used to create a function
//! type, for example `(: foo (-> A B))`. Types can also be parameterized by
//! type or by value. For example list of numbers can be represented as
//! `(: ns (List Number))`.
//!
//! There are five special meta-types: `Atom`, `Symbol`, `Variable`, `Grounded`
//! and `Expression`. These types should not be assigned explicitly, but they
//! can be used in type expressions and will be checked. For example one can
//! define a function which accepts `Atom` as an argument: `(: bar (-> Atom A))`.
//! When such expression is interpreted the argument is accepted without
//! reduction (see [metta::interpreter] algorithm).
//!
//! When atom has no type assigned by user it has type `%Undefined%`. The value
//! of `%Undefined%` type can be matched with any type required.

use super::*;
use hyperon_atom::matcher::{Bindings, BindingsSet, MatchResultIter, apply_bindings_to_atom_move};
use hyperon_space::{DynSpace, index::PrefixKey};

use std::borrow::Cow;
use std::cell::Cell;
use std::collections::{HashMap, HashSet};
use std::fmt::{Display, Debug};
use itertools::Itertools;
use hyperon_atom::gnd::number::Number;

fn typeof_query(atom: &Atom, typ: &Atom) -> Atom {
    Atom::expr(vec![HAS_TYPE_SYMBOL, atom.clone(), typ.clone()])
}

fn isa_query(sub_type: &Atom, super_type: &Atom) -> Atom {
    Atom::expr(vec![SUB_TYPE_SYMBOL, sub_type.clone(), super_type.clone()])
}

fn query_has_type(space: &DynSpace, sub_type: &Atom, super_type: &Atom) -> BindingsSet {
    space.borrow().query(&typeof_query(sub_type, super_type))
}

fn query_super_types(space: &DynSpace, sub_type: &Atom) -> Vec<Atom> {
    // TODO: query should check that sub type is a type and not another typed symbol
    let var_x = VariableAtom::new("X").make_unique();
    let super_types = space.borrow().query(&isa_query(&sub_type, &Atom::Variable(var_x.clone())));
    let atom_x = Atom::Variable(var_x);
    super_types.into_iter().map(|bindings| { apply_bindings_to_atom_move(atom_x.clone(), &bindings) }).collect()
}

fn add_super_types(space: &DynSpace, sub_types: &mut Vec<Atom>, from: usize) {
    let mut types = Vec::new();
    sub_types.iter().skip(from).for_each(|typ| {
        for typ in query_super_types(space, typ) {
            if !sub_types.contains(&typ) {
                types.push(typ);
            }
        }
    });
    if !types.is_empty() {
        let from = sub_types.len();
        sub_types.append(&mut types.clone());
        add_super_types(space, sub_types, from);
    }
}

fn check_arg_types(space: &DynSpace, actual: &[Vec<AtomType>], meta: &[Vec<Atom>], types: &mut Vec<AtomType>, expected: &[Atom], ret_typ: &Atom, atom: &Atom, fn_type_atom: &Atom) -> () {
    if actual.len() != expected.len() {
        types.push(AtomType::error(fn_type_atom.clone(), Atom::expr([ERROR_SYMBOL, atom.clone(), INCORRECT_NUMBER_OF_ARGUMENTS_SYMBOL])));
    } else {
        check_arg_types_internal(space, actual, meta, expected, Bindings::new(), Vec::new(), types, fn_type_atom, atom, ret_typ, actual.len());
    }
}

fn has_variable(typ: &Atom) -> bool {
    match typ {
        Atom::Variable(_) => true,
        Atom::Expression(expr) => expr.children().iter().any(has_variable),
        _ => false,
    }
}

fn resolve_type<'a>(typ: &'a Atom, bindings: &Bindings) -> Cow<'a, Atom> {
    fn has_bound_variable(typ: &Atom, bindings: &Bindings) -> bool {
        match typ {
            Atom::Variable(v) => bindings.contains_var(v),
            Atom::Expression(expr) => expr.children().iter().any(|child| has_bound_variable(child, bindings)),
            _ => false,
        }
    }

    if bindings.is_empty() || !has_bound_variable(typ, bindings) {
        Cow::Borrowed(typ)
    } else {
        Cow::Owned(apply_bindings_to_atom_move(typ.clone(), bindings))
    }
}

fn may_have_equation(space: &DynSpace, head: &Atom, size: usize) -> bool {
    if !matches!(head, Atom::Symbol(_)) {
        return true;
    }
    space.borrow().may_match_prefix(&[
        PrefixKey::StartExpr(3),
        PrefixKey::Symbol(&EQUAL_SYMBOL),
        PrefixKey::StartExpr(size),
        PrefixKey::Symbol(head),
    ])
}

/// Whether a type is a call that conversion could reduce once its variables
/// are bound: of a grounded operation or of a function with equations.
fn open_call(space: &DynSpace, typ: &Atom) -> bool {
    let Atom::Expression(expr) = typ else { return false };
    let Some(head) = expr.children().first() else { return false };
    if !has_variable(typ) {
        return false;
    }
    if matches!(head, Atom::Grounded(op) if op.as_grounded().as_execute().is_some())
        || super::interpreter::is_embedded_op(typ) {
        return true;
    }
    if !may_have_equation(space, head, expr.children().len()) {
        return false;
    }
    // A subexpression can reduce before an equation matches the call. For
    // example, (F (+ 1 1) $b) can use an equation for (F 2 True) once $b
    // is known. Probe with those positions open, without evaluating them.
    let pattern = if expr.is_plain() {
        typ.clone()
    } else {
        Atom::expr(expr.children().iter().map(|child| match child {
            Atom::Expression(_) => Atom::Variable(VariableAtom::new("arg").make_unique()),
            _ => child.clone(),
        }).collect::<Vec<_>>())
    };
    !space.borrow().query(&Atom::expr([EQUAL_SYMBOL, pattern,
        Atom::Variable(VariableAtom::new("result").make_unique())])).is_empty()
}

/// Whether a part of a type is a call that conversion could reduce once its
/// variables are bound. Matching alone does not depend on the order of the
/// arguments.
pub(crate) fn open_by_conversion(space: &DynSpace, typ: &Atom) -> bool {
    open_call(space, typ) || match typ {
        Atom::Expression(expr) => expr.children().iter().any(|child| open_by_conversion(space, child)),
        _ => false,
    }
}

/// An equality between an argument's type and its parameter's type that
/// conversion cannot decide yet, because a call in them still waits for
/// variables that later arguments may bind. `position` is the argument's
/// place in the call, from 1, and `parameter`, `argument` and `at` are the
/// whole types and the bindings as they stood when it was checked, which an
/// error reports.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Pending {
    pub(crate) position: usize,
    pub(crate) formal: Atom,
    pub(crate) actual: Atom,
    pub(crate) parameter: Atom,
    pub(crate) argument: Atom,
    pub(crate) at: Bindings,
}

type TypeComparison<'a> = dyn Fn(&Atom, &Atom, &Bindings) -> Option<MatchResultIter> + 'a;
type TypeMatch = (Bindings, Vec<Pending>);
type TypeMatches = itertools::Either<
    std::iter::Map<std::iter::Flatten<std::option::IntoIter<MatchResultIter>>, fn(Bindings) -> TypeMatch>,
    std::vec::IntoIter<TypeMatch>,
>;

/// A syntactic match need only wait if another comparison can supply one
/// of its indices. The other parameter types may refer to a shared index
/// directly or through an alias established by an earlier argument.
fn has_shared_index(formal: &Atom, bindings: &Bindings, remaining: &[Atom], pending: &[Pending]) -> bool {
    let formal = resolve_type(formal, bindings);
    let indices: HashSet<_> = formal.iter().filter_type::<&VariableAtom>().collect();
    if indices.is_empty() {
        return false;
    }
    fn refers_to(typ: &Atom, indices: &HashSet<&VariableAtom>, bindings: &Bindings) -> bool {
        match typ {
            Atom::Variable(var) => indices.contains(var) || (bindings.contains_var(var)
                && bindings.resolve(var).is_some_and(|atom| {
                    atom.iter().filter_type::<&VariableAtom>().any(|v| indices.contains(v))
                })),
            Atom::Expression(expr) => expr.children().iter().any(|child| refers_to(child, indices, bindings)),
            _ => false,
        }
    }
    remaining.iter().chain(pending.iter().flat_map(|p| [&p.formal, &p.actual]))
        .any(|typ| refers_to(typ, &indices, bindings))
}

/// The ways to match an argument, with any equalities that depend on a
/// variable from another argument. Unification may bind variables in a type
/// constructor. A computed type can have the same value at different
/// indices, so matching its syntax must wait until other constraints have
/// had a chance to determine its indices.
pub(crate) fn match_with_pending(space: &DynSpace, actual: &Atom, formal: &Atom, bindings: &Bindings,
        position: usize, remaining: &[Atom], pending: &[Pending], direct: &TypeComparison<'_>) -> impl Iterator<Item=TypeMatch> {
    let more_constraints = || (!remaining.is_empty() || !pending.is_empty()) &&
        (has_variable(actual) || has_shared_index(formal, bindings, remaining, pending));
    match_parts_with_pending(space, actual, formal, bindings, position, (formal, actual, bindings), &more_constraints, direct)
}

fn match_parts_with_pending(space: &DynSpace, actual: &Atom, formal: &Atom, bindings: &Bindings,
        position: usize, whole: (&Atom, &Atom, &Bindings), more_constraints: &dyn Fn() -> bool, direct: &TypeComparison<'_>) -> TypeMatches {
    use itertools::Either;
    let matched = direct(actual, formal, bindings);
    let without_pending: fn(Bindings) -> TypeMatch = |b| (b, Vec::new());
    // A whole-type variable can still be bound directly. Postpone choices
    // of variables *inside* computations that are compared with one another.
    let may_bind_index = matched.is_some()
        && matches!((formal, actual), (Atom::Expression(_), Atom::Expression(_)))
        && (has_variable(formal) || has_variable(actual)) && formal != actual
        && more_constraints();
    if CONVERTING.with(Cell::get) || (matched.is_some() && !may_bind_index) {
        return Either::Left(matched.into_iter().flatten().map(without_pending));
    }

    let formal_now = resolve_type(formal, bindings);
    let actual_now = resolve_type(actual, bindings);
    let postpone = || vec![(bindings.clone(), vec![Pending {
        position,
        formal: formal.clone(),
        actual: actual.clone(),
        parameter: apply_bindings_to_atom_move(whole.0.clone(), whole.2),
        argument: apply_bindings_to_atom_move(whole.1.clone(), whole.2),
        at: whole.2.clone(),
    }])];
    let deferred = if formal_now == actual_now {
        None
    } else if open_call(space, &formal_now) || open_call(space, &actual_now) {
        Some(postpone())
    } else if let (Atom::Expression(f), Atom::Expression(a)) = (formal_now.as_ref(), actual_now.as_ref()) {
        if f.children().len() == a.children().len()
                && f.children().iter().chain(a.children()).any(|child| open_by_conversion(space, child)) {
            let mut ways = vec![(bindings.clone(), Vec::new())];
            for (formal, actual) in f.children().iter().zip(a.children()) {
                ways = ways.into_iter().flat_map(|(b, pending)| {
                    match_parts_with_pending(space, actual, formal, &b, position, whole, &|| true, direct)
                        .map(move |(b, more)| (b, pending.iter().cloned().chain(more).collect()))
                }).collect();
                if ways.is_empty() {
                    break;
                }
            }
            // Conversion of a closed side can expose a different outer
            // shape. Keep that whole comparison available when splitting
            // the written shapes would discard a match.
            Some(if ways.is_empty() && matched.is_some() { postpone() } else { ways })
        } else {
            None
        }
    } else {
        None
    };
    match deferred {
        Some(ways) => Either::Right(ways.into_iter()),
        None => Either::Left(matched.into_iter().flatten().map(without_pending)),
    }
}

/// Partition unresolved comparisons by the variables they can bind. Solve
/// independent groups once each instead of visiting them in every order.
fn pending_groups(pending: Vec<Pending>, bindings: &Bindings) -> Vec<Vec<Pending>> {
    fn root(parent: &mut [usize], mut i: usize) -> usize {
        while parent[i] != i {
            parent[i] = parent[parent[i]];
            i = parent[i];
        }
        i
    }

    let mut parent: Vec<_> = (0..pending.len()).collect();
    let mut owners = HashMap::new();
    for (i, equality) in pending.iter().enumerate() {
        let formal = resolve_type(&equality.formal, bindings);
        let actual = resolve_type(&equality.actual, bindings);
        let variables = formal.iter().filter_type::<&VariableAtom>()
            .chain(actual.iter().filter_type::<&VariableAtom>());
        for var in variables {
            let other = *owners.entry(var.clone()).or_insert(i);
            let current = root(&mut parent, i);
            parent[current] = root(&mut parent, other);
        }
    }

    let mut groups = vec![Vec::new(); pending.len()];
    for (i, equality) in pending.into_iter().enumerate() {
        groups[root(&mut parent, i)].push(equality);
    }
    groups.into_iter().filter(|group| !group.is_empty()).collect()
}

type SolvedEquality = Result<Bindings, (Pending, Bindings)>;

/// Resolve each group's equalities once all the arguments have contributed
/// their constraints. Independent groups cannot constrain one another.
pub(crate) fn solve_pending(space: &DynSpace, pending: Vec<Pending>, bindings: Bindings,
        direct: &TypeComparison<'_>) -> Vec<SolvedEquality> {
    if pending.len() < 2 {
        return solve_group(space, pending, bindings, direct);
    }

    let groups = pending_groups(pending, &bindings);
    let mut solutions = vec![Ok(bindings)];
    for group in groups {
        solutions = solutions.into_iter().flat_map(|solution| match solution {
            Ok(b) => solve_group(space, group.clone(), b, direct),
            Err(error) => vec![Err(error)],
        }).collect();
    }
    solutions
}

fn solve_group(space: &DynSpace, pending: Vec<Pending>, bindings: Bindings,
        direct: &TypeComparison<'_>) -> Vec<SolvedEquality> {
    for (i, equality) in pending.iter().enumerate() {
        let whole = (&equality.parameter, &equality.argument, &equality.at);
        let ways: Vec<_> = match_parts_with_pending(space, &equality.actual, &equality.formal, &bindings, equality.position, whole, &|| pending.len() > 1, direct).collect();
        let unchanged = matches!(ways.as_slice(), [(b, left)] if *b == bindings && left.as_slice() == std::slice::from_ref(equality));
        if unchanged {
            continue;
        }
        if ways.is_empty() {
            return vec![Err((equality.clone(), bindings))];
        }
        let rest: Vec<Pending> = pending.iter().enumerate().filter(|(j, _)| *j != i).map(|(_, p)| p.clone()).collect();
        return ways.into_iter()
            .flat_map(|(b, more)| solve_pending(space, rest.iter().cloned().chain(more).collect(), b, direct))
            .collect();
    }
    let Some(open) = pending.first() else {
        return vec![Ok(bindings)];
    };

    // No constraint could supply more information by conversion. Keep the
    // existing syntactic matches for open types, trying each as a possible
    // source of bindings so the written argument order cannot choose one.
    let mut solutions = Vec::new();
    for (i, equality) in pending.iter().enumerate() {
        if let Some(matches) = direct(&equality.actual, &equality.formal, &bindings) {
            let rest: Vec<_> = pending.iter().enumerate().filter(|(j, _)| *j != i)
                .map(|(_, p)| p.clone()).collect();
            for matched in matches {
                for solution in solve_pending(space, rest.clone(), matched, direct) {
                    if solution.is_ok() && !solutions.contains(&solution) {
                        solutions.push(solution);
                    }
                }
            }
        }
    }
    if solutions.is_empty() {
        vec![Err((open.clone(), bindings))]
    } else {
        solutions
    }
}

fn bad_arg_type(atom: &Atom, position: usize, formal: Atom, actual: Atom) -> Atom {
    Atom::expr([ERROR_SYMBOL, atom.clone(), Atom::expr([BAD_ARG_TYPE_SYMBOL, Atom::gnd(Number::Integer(position as i64)), formal, actual])])
}

/// Whether a call is well typed, and how, does not depend on where each
/// argument stands: an equality a later argument may decide waits for it, and
/// the call's typings are those for which every equality then holds.
fn check_arg_types_internal(space: &DynSpace, actual: &[Vec<AtomType>], meta: &[Vec<Atom>], expected: &[Atom], bindings: Bindings, pending: Vec<Pending>, types: &mut Vec<AtomType>, fn_type_atom: &Atom, atom: &Atom, ret_typ: &Atom, start_len: usize) -> () {
    log::trace!("check_arg_types: actual: {}, expected: {}",
        actual.iter().format_with(", ", |v, f| f(&format_args!("{}", v.iter().format(", ")))),
        expected.iter().format(", "));
    let direct = |actual: &Atom, formal: &Atom, bindings: &Bindings| {
        match_types_with_conversion(space, actual, formal, bindings, match_reducted_types, &accepts_any_argument)
    };

    match (actual, meta, expected) {
        ([actual, actual_tail @ ..], [meta, meta_tail @ ..], [expected, expected_tail @ ..]) => {
            let undefined_or_meta = actual.is_empty()
                || *expected == ATOM_TYPE_UNDEFINED
                || meta.contains(expected);
            let position = start_len - actual_tail.len();
            if undefined_or_meta {
                check_arg_types_internal(space, actual_tail, meta_tail, expected_tail, bindings, pending, types, fn_type_atom, atom, ret_typ, start_len);
                return;
            }

            let mut matches = actual.iter()
                .flat_map(|typ| match_with_pending(space, typ.as_atom(), expected, &bindings, position, expected_tail, &pending, &direct))
                .peekable();
            if matches.peek().is_none() {
                for typ in actual {
                    types.push(AtomType::error(fn_type_atom.clone(), bad_arg_type(atom, position, expected.clone(), typ.as_atom().clone())));
                }
            } else {
                for (b, more) in matches {
                    let mut next = pending.clone();
                    next.extend(more);
                    check_arg_types_internal(space, actual_tail, meta_tail, expected_tail, b, next, types, fn_type_atom, atom, ret_typ, start_len);
                }
            }
        },
        ([], [], []) => {
            if pending.is_empty() {
                types.push(AtomType::application(apply_bindings_to_atom_move(ret_typ.clone(), &bindings)));
                return;
            }
            for solved in solve_pending(space, pending, bindings, &direct) {
                match solved {
                    Ok(b) => types.push(AtomType::application(apply_bindings_to_atom_move(ret_typ.clone(), &b))),
                    Err((open, _)) => {
                        types.push(AtomType::error(fn_type_atom.clone(), bad_arg_type(atom, open.position, open.parameter, open.argument)));
                    },
                }
            }
        },
        _ => unreachable!(),
    };
    log::trace!("check_arg_types: actual: {}, expected: {}",
        actual.iter().format_with(", ", |v, f| f(&format_args!("{}", v.iter().format(", ")))),
        expected.iter().format(", "));
}

/// Returns true if passed type is a type of function.
///
/// # Examples
///
/// ```
/// use hyperon_atom::expr;
/// use hyperon::metta::types::is_func;
///
/// assert!(is_func(&expr!("->" "A" "B")));
/// assert!(!is_func(&expr!("A")));
/// assert!(!is_func(&expr!(("->"))));
/// ```
#[inline]
pub fn is_func(typ: &Atom) -> bool {
    match typ {
        Atom::Expression(expr) => {
            (expr.children().first() == Some(&ARROW_SYMBOL)) && (expr.children().len() > 1)
        },
        _ => false,
    }
}

fn query_types(space: &DynSpace, atom: &Atom) -> Vec<Atom> {
    let var_x = VariableAtom::new("X").make_unique();
    let types = query_has_type(space, atom, &Atom::Variable(var_x.clone()));
    let atom_x = Atom::Variable(var_x);
    let mut types = types.into_iter().filter_map(|bindings| {
        let atom = apply_bindings_to_atom_move(atom_x.clone(), &bindings);
        if atom_x == atom || atom == ATOM_TYPE_UNDEFINED {
            None
        } else {
            Some(atom)
        }
    }).collect();
    add_super_types(space, &mut types, 0);
    types
}

/// Splits function type on array of argument types and return type.
fn get_arg_types<'a>(fn_typ: &'a AtomType) -> (&'a [Atom], &'a Atom) {
    match fn_typ.as_atom() {
        Atom::Expression(expr) => {
            let children = expr.children();
            match children {
                [op,  args @ .., res] if *op == ARROW_SYMBOL => (args, res),
                _ => panic!("Incorrect function type: {}", fn_typ)
            }
        },
        _ => panic!("Incorrect function type: {}", fn_typ)
    }
}

fn get_args(expr: &ExpressionAtom) -> &[Atom] {
    &expr.children()[1..]
}

#[derive(Debug, PartialEq, Clone)]
pub struct AtomType {
    typ: Atom,
    is_function: bool,
    info: TypeInfo,
}

#[derive(Debug, PartialEq, Clone)]
enum TypeInfo {
    Application,
    ApplicationError {
        error: Atom,
    },
    Value,
}

impl AtomType {

    #[inline]
    pub fn undefined() -> Self {
        Self {
            typ: ATOM_TYPE_UNDEFINED,
            is_function: false,
            info: TypeInfo::Value,
        }
    }

    #[inline]
    pub fn value(typ: Atom) -> Self {
        let is_function = is_func(&typ);
        Self {
            typ,
            is_function,
            info: TypeInfo::Value,
        }
    }

    #[inline]
    pub fn application(typ: Atom) -> Self {
        let is_function = is_func(&typ);
        Self {
            typ,
            is_function,
            info: TypeInfo::Application,
        }
    }

    #[inline]
    pub fn error(typ: Atom, error: Atom) -> Self {
        let is_function = is_func(&typ);
        Self {
            typ,
            is_function,
            info: TypeInfo::ApplicationError {
                error,
            }
        }
    }

    #[inline]
    pub fn is_error(&self) -> bool {
        matches!(self.info, TypeInfo::ApplicationError{..})
    }

    #[inline]
    pub fn is_valid(&self) -> bool {
        !self.is_error()
    }

    #[inline]
    pub fn is_function(&self) -> bool {
        self.is_function
    }
    #[inline]
    pub fn is_application(&self) -> bool {
        matches!(self.info, TypeInfo::Application)
    }

    #[inline]
    pub fn as_atom(&self) -> &Atom {
        &self.typ
    }

    #[inline]
    pub fn into_atom(self) -> Atom {
        self.typ
    }

    #[inline]
    pub fn get_error(&self) -> Option<&Atom> {
        match &self.info {
            TypeInfo::ApplicationError { error } => Some(error),
            _ => None,
        }
    }

    #[inline]
    pub fn into_error(self) -> Option<Atom> {
        match self.info {
            TypeInfo::ApplicationError { error } => Some(error),
            _ => None,
        }
    }

    #[inline]
    pub fn into_error_unchecked(self) -> Atom {
        match self.info {
            TypeInfo::ApplicationError { error } => error,
            _ => panic!("Unexpected state"),
        }
    }

    #[inline]
    pub fn into_atom_or_error(self) -> Result<Atom, Atom>  {
        match self.info {
            TypeInfo::ApplicationError { error } => Err(error),
            _ => Ok(self.typ),
        }
    }
}

impl Display for AtomType {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "{}(", self.typ)
            .and_then(|r| if self.is_application() { write!(f, "A") } else { Ok(r) })
            .and_then(|r| if self.is_error() { write!(f, "E") } else { Ok(r) })
            .and_then(|_| write!(f, ")"))
    }
}

/// Returns vector of the types for the given `atom` in context of the given
/// `space`. Returns [`%Undefined%`] if atom has no type assigned.
/// # Examples
///
/// ```
/// use hyperon_common::assert_eq_no_order;
/// use hyperon_atom::Atom;
/// use hyperon_macros::metta;
/// use hyperon_space::DynSpace;
/// use hyperon::space::grounding::GroundingSpace;
/// use hyperon::metta::types::{AtomType, get_atom_types};
///
/// let mut space = GroundingSpace::new();
/// space.add(metta!((: f (-> A B))));
/// space.add(metta!((: a A)));
/// space.add(metta!((: a B)));
/// space.add(metta!((: b B)));
///
/// let space = DynSpace::from(space);
/// assert_eq_no_order!(get_atom_types(&space, &metta!($x)), vec![AtomType::undefined()]);
/// assert_eq_no_order!(get_atom_types(&space, &metta!(1)), vec![AtomType::value(metta!(Number))]);
/// assert_eq_no_order!(get_atom_types(&space, &metta!(na)), vec![AtomType::undefined()]);
/// assert_eq_no_order!(get_atom_types(&space, &metta!(a)), vec![AtomType::value(metta!(A)), AtomType::value(metta!(B))]);
/// assert_eq_no_order!(get_atom_types(&space, &metta!((a b))), vec![AtomType::value(metta!((A B))), AtomType::value(metta!((B B)))]);
/// assert_eq_no_order!(get_atom_types(&space, &metta!((f a))), vec![AtomType::application(metta!(B))]);
/// assert_eq_no_order!(get_atom_types(&space, &metta!((f b))), vec![AtomType::error(metta!((-> A B)), metta!((Error (f b) (BadArgType 1 A B))))]);
/// ```
pub fn get_atom_types(space: &DynSpace, atom: &Atom) -> Vec<AtomType> {
    let atom_types = get_atom_types_internal(space, atom);
    if atom_types.is_empty() {
        vec![AtomType::undefined()]
    } else {
        atom_types
    }
}

struct ExprTypeInfo {
    op_value_types: Vec<AtomType>,
    op_func_types: Vec<AtomType>,
    arg_types: Vec<Vec<AtomType>>,
}

impl ExprTypeInfo {
    fn new(space: &DynSpace, expr: &ExpressionAtom) -> Self {
        let (op, args) = expr.children().split_first().unwrap();
        let op_types = get_atom_types_internal(space, op);
        let mut op_func_types = Vec::with_capacity(op_types.len());
        let mut op_value_types = Vec::with_capacity(op_types.len());
        op_types.into_iter().for_each(|t| {
            if t.is_function() {
                op_func_types.push(t);
            } else {
                op_value_types.push(t);
            }
        });
        let arg_types: Vec<Vec<AtomType>> = args.iter()
            .map(|a| get_atom_types_internal(space, a)).collect();
            // Code below allows returning partially defined tuples
            // for example (a c) where (: a A) has type (A %Undefined%)
            // see get_atom_types_tuple test
            //.map(|a| {
                //let mut types = get_atom_types_internal(space, a);
                //if types.is_empty() {
                    //types.push(AtomType::value(ATOM_TYPE_UNDEFINED));
                //}
                //types
            //}).collect();
        Self{ op_value_types, op_func_types, arg_types }
    }

    #[inline]
    fn arity(&self) -> usize {
        self.arg_types.len() + 1
    }
}

fn get_atom_types_internal(space: &DynSpace, atom: &Atom) -> Vec<AtomType> {
    log::trace!("get_atom_types_internal: atom: {}", atom);
    let types = match atom {
        // TODO: type of the variable could be actually a type variable,
        // in this case inside each variant of type for the atom we should
        // also keep bindings for the type variables. For example,
        // we have an expression `(let $n (foo) (+ $n $n))`, where
        // `(: let (-> $t $t $r $r))`, `(: foo (-> $tt))`,
        // and `(: + (-> Num Num Num))`then type checker can find that
        // `{ $r = $t = $tt = Num }`.
        Atom::Variable(_) => vec![],
        Atom::Grounded(gnd) => {
            let typ = gnd.type_();
            if typ == ATOM_TYPE_UNDEFINED {
                vec![]
            } else {
                vec![AtomType::value(make_variables_unique(gnd.type_()))]
            }
        },
        Atom::Symbol(_) => query_types(space, atom).into_iter()
            .map(AtomType::value).collect(),
        // TODO: empty expression should have unit type (->), but type checking
        // code cannot handle functional type which doesn't return value
        Atom::Expression(expr) if expr.children().len() == 0 => vec![],
        Atom::Expression(expr) => {
            let type_info = ExprTypeInfo::new(space, expr);
            let mut types = get_tuple_types(space, atom, &type_info);
            let applications = get_application_types(space, atom, expr, type_info);
            types.extend(applications.into_iter());
            types
        },
    };
    log::debug!("get_atom_types_internal: return atom {} types {}", atom, types.iter().format(", "));
    types
}

struct TupleIndex<'a> {
    type_info: &'a ExprTypeInfo,
    index: Vec<usize>,
    max: Vec<usize>,
    size: usize,
}

impl<'a> TupleIndex<'a> {
    fn new(type_info: &'a ExprTypeInfo) -> Option<Self> {
        let n_of_types = type_info.arg_types.iter()
            .fold(type_info.op_value_types.len(), |n, types| n * types.len());
        if n_of_types == 0 {
            return None
        }
        let arity = type_info.arity();
        let mut max = Vec::with_capacity(arity);
        max.push(type_info.op_value_types.len());
        max.extend(type_info.arg_types.iter().map(Vec::len));
        let mut index = vec![0; arity];
        index[arity - 1] = usize::wrapping_sub(index[arity - 1], 1);
        Some(Self{ type_info, index, max, size: n_of_types })
    }

    #[inline]
    fn inc(&mut self) -> bool {
        let mut i = self.index.len() - 1;
        loop {
            let d = usize::wrapping_add(self.index[i], 1);
            if d < self.max[i] {
                self.index[i] = d;
                return true;
            } else {
                if i == 0 {
                    return false;
                } else {
                    self.index[i] = 0;
                    i -= 1;
                }
            }
        }
    }

    #[inline]
    fn size(&self) -> usize {
        self.size
    }
}

impl<'a> Iterator for TupleIndex<'a> {
    type Item = Vec<Atom>;
    fn next(&mut self) -> Option<Self::Item> {
        if self.inc() {
            let arity = self.index.len();
            let mut v = Vec::with_capacity(arity);
            v.push(self.type_info.op_value_types[self.index[0]].as_atom().clone());
            for i in 1..arity {
                v.push(self.type_info.arg_types[i - 1][self.index[i]].as_atom().clone());
            }
            Some(v)
        } else {
            None
        }
    }
}

fn get_tuple_types(space: &DynSpace, atom: &Atom, type_info: &ExprTypeInfo) -> Vec<AtomType> {
    let mut types = if let Some(index) = TupleIndex::new(type_info) {
        let mut types = Vec::with_capacity(index.size());
        index.for_each(|v| types.push(Atom::expr(v)));
        types
    } else {
        vec![]
    };

    types.append(&mut query_types(space, atom));
    add_super_types(space, &mut types, 0);
    // FIXME: ineffective
    let types: Vec<AtomType> = types.into_iter().map(AtomType::value).collect();
    log::trace!("get_tuple_types: tuple {} types {}", atom, types.iter().format(", "));
    types
}

// TODO: Three cases here:
// 1. function call types are not found
// 2. function call type with correct arg types are found
// 3. only function call type with incorrect arg types are found
//
// In (1) we should return `vec![ Undefined ]` from `get_atom_types()` when no types found;
// In (2) we should return the type which function returns but types are never empty;
// In (3) we should return empty `Vec` when types are empty, because `validate_atom()` expects
// empty `Vec` when atom is incorrectly typed.
//
// Thus we divide these three cases in a return value of the function:
// - `None` corresponds to the first case
// - `Some(vec![...])` corresponds to the second case
// - `Some(vec![])` corresponds to the third case
//
// This is a tricky logic. To simplify it we could  separate tuple and
// function application using separate Atom types. Or use an embedded atom
// to designate function application.
fn get_application_types(space: &DynSpace, atom: &Atom, expr: &ExpressionAtom, type_info: ExprTypeInfo) -> Vec<AtomType> {
    let args = get_args(expr);
    let meta_arg_types: Vec<Vec<Atom>> = args.iter().map(|a| vec![get_meta_type(a), ATOM_TYPE_ATOM]).collect();
    let mut types = Vec::with_capacity(type_info.op_func_types.len());
    for fn_type in type_info.op_func_types.into_iter() {
        let (expected, ret_typ) = get_arg_types(&fn_type);
        let fn_type_atom = fn_type.as_atom();
        check_arg_types(space, &type_info.arg_types, meta_arg_types.as_slice(), &mut types, expected, ret_typ, atom, fn_type_atom);
    }
    log::trace!("get_application_types: function application {} types {}", atom, types.iter().format(", "));
    types
}

#[derive(Clone, PartialEq, Debug)]
struct UndefinedTypeMatch { }

impl Display for UndefinedTypeMatch {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "{}", ATOM_TYPE_UNDEFINED)
    }
}

impl Grounded for UndefinedTypeMatch {
    fn type_(&self) -> Atom {
        ATOM_TYPE_TYPE
    }

    fn as_match(&self) -> Option<&dyn CustomMatch> {
        Some(self)
    }
}

impl CustomMatch for UndefinedTypeMatch {
    fn match_(&self, _other: &Atom) -> matcher::MatchResultIter {
        Box::new(std::iter::once(hyperon_atom::matcher::Bindings::new()))
    }
}

/// Matches two types and returns an iterator over resulting bindings.
///
/// # Examples
///
/// ```
/// use hyperon_atom::{expr, bind};
/// use hyperon_atom::matcher::Bindings;
/// use hyperon::metta::types::match_reducted_types;
///
/// let bindings: Vec<Bindings> = match_reducted_types(&expr!("List" t), &expr!("List" "A")).collect();
///
/// assert_eq!(bindings, vec![ bind!{ t: expr!("A") } ]);
/// ```
pub fn match_reducted_types(left: &Atom, right: &Atom) -> matcher::MatchResultIter {
    let left = replace_undefined_types(left);
    let right = replace_undefined_types(right);
    matcher::match_atoms(&left, &right)
}

const CONVERSION_STEPS: usize = 100_000;

thread_local! {
    static CONVERTING: Cell<bool> = const { Cell::new(false) };
}

struct ConversionScope;

impl Drop for ConversionScope {
    fn drop(&mut self) {
        CONVERTING.with(|state| state.set(false));
    }
}

/// A parameter of type `Atom` or `%Undefined%` accepts any argument.
fn accepts_any_argument(_actual: &Atom, formal: &Atom) -> bool {
    *formal == ATOM_TYPE_UNDEFINED || *formal == ATOM_TYPE_ATOM
}

/// Preserve each check's syntactic matching policy, including its treatment
/// of unknown types. Only a failed comparison asks for normal forms.
/// `accepts` is the check's rule for the types it accepts without matching,
/// such as `Atom`: the check applies it to the types as written, and
/// conversion to their normal forms, so a type which computes to `Atom` is
/// accepted as `Atom` is.
pub(crate) fn match_types_with_conversion(
    space: &DynSpace,
    left: &Atom,
    right: &Atom,
    bindings: &Bindings,
    match_syntax: fn(&Atom, &Atom) -> MatchResultIter,
    accepts: &dyn Fn(&Atom, &Atom) -> bool,
) -> Option<MatchResultIter> {
    let match_under_bindings = |left, right| {
        let mut candidates = match_syntax(left, right);
        if bindings.is_empty() {
            let mut candidates = candidates.peekable();
            candidates.peek()?;
            return Some(Box::new(candidates) as MatchResultIter);
        }

        // A failed or single-candidate comparison can use the bindings by
        // reference. Keep later merges lazy, as they can call custom matchers.
        while let Some(candidate) = candidates.next() {
            let first = candidate.merge(bindings);
            if first.is_empty() {
                continue;
            }
            if candidates.size_hint().1 == Some(0) {
                return Some(Box::new(first.into_iter()) as MatchResultIter);
            }
            let bindings = bindings.clone();
            let rest = candidates.flat_map(move |candidate| candidate.merge(&bindings));
            return Some(Box::new(first.into_iter().chain(rest)) as MatchResultIter);
        }
        None
    };
    if let Some(matched) = match_under_bindings(left, right) {
        return Some(matched);
    }
    if CONVERTING.with(Cell::get)
        || (!matches!(left, Atom::Expression(_) | Atom::Variable(_))
            && !matches!(right, Atom::Expression(_) | Atom::Variable(_))) {
        return None;
    }
    let left_normal = reduce_type(space, &apply_bindings_to_atom_move(left.clone(), bindings));
    let right_normal = reduce_type(space, &apply_bindings_to_atom_move(right.clone(), bindings));
    if *left == left_normal && *right == right_normal {
        None
    } else if accepts(&left_normal, &right_normal) {
        Some(Box::new(std::iter::once(bindings.clone())))
    } else {
        match_under_bindings(&left_normal, &right_normal)
    }
}

/// Evaluate each largest part of the type which has no variables. A part with
/// variables is left as written, because its value depends on what the
/// variables become. A part also stays as written when its evaluation gives
/// no answer, several answers, an error, or runs out of fuel; its own parts
/// are then reduced in the same way, except its head and the arguments which
/// the head may hold, which stay as written.
fn reduce_type(space: &DynSpace, typ: &Atom) -> Atom {
    if !matches!(typ, Atom::Expression(expr) if !expr.children().is_empty())
        || CONVERTING.with(|state| state.replace(true)) {
        return typ.clone();
    }
    let _scope = ConversionScope;
    reduce_type_parts(space, typ)
}

fn reduce_type_parts(space: &DynSpace, typ: &Atom) -> Atom {
    let Atom::Expression(expr) = typ else {
        return typ.clone();
    };
    if expr.children().is_empty() {
        return typ.clone();
    }
    if !typ.iter().any(|atom| matches!(atom, Atom::Variable(_))) {
        let evaluate = Atom::expr([METTA_SYMBOL, typ.clone(), ATOM_TYPE_UNDEFINED, Atom::gnd(space.clone())]);
        let answers = super::interpreter::interpret_conversion(space.clone(), &evaluate, CONVERSION_STEPS);
        if let Some([answer]) = answers.as_deref() {
            if *answer != EMPTY_SYMBOL && !atom_is_error(answer) {
                return answer.clone();
            }
        }
    }
    // The parts are reduced as an application of the head receives them: the
    // head, and each argument which it may hold, stay as written. Only an
    // argument with an application without variables can change, so the
    // head's types are looked up only where an argument has one.
    let children = expr.children();
    if !children[1..].iter().any(has_closed_application) {
        return typ.clone();
    }
    let holds = held_positions(space, expr);
    Atom::expr(children.iter().enumerate()
        .map(|(position, child)| if position == 0 || holds(position) {
            child.clone()
        } else {
            reduce_type_parts(space, child)
        })
        .collect::<Vec<_>>())
}

/// Whether an atom is or has an application without variables, the only
/// part which conversion evaluates.
fn has_closed_application(atom: &Atom) -> bool {
    match atom {
        Atom::Expression(expr) if !expr.children().is_empty() =>
            !atom.iter().any(|atom| matches!(atom, Atom::Variable(_)))
                || expr.children().iter().any(has_closed_application),
        _ => false,
    }
}

/// Which argument positions of a non-empty expression its head may hold as
/// written: every one, for a head which is a variable, or an expression or
/// grounded atom of no known function type, which may stand for a
/// constructor which holds all of them, and otherwise each one which a
/// function type of the head, of the expression's arity, gives the type
/// `Atom` or `Expression`.
fn held_positions(space: &DynSpace, expr: &ExpressionAtom) -> impl Fn(usize) -> bool {
    let children = expr.children();
    let arity = children.len();
    let head = &children[0];
    let fn_types: Vec<Atom> = match head {
        Atom::Variable(_) => Vec::new(),
        _ if *head == ARROW_SYMBOL => Vec::new(),
        _ => get_atom_types(space, head).into_iter().filter(AtomType::is_valid)
            .map(AtomType::into_atom).filter(is_func).collect(),
    };
    let unknown_head = matches!(head, Atom::Variable(_))
        || (*head != ARROW_SYMBOL && !matches!(head, Atom::Symbol(_)) && fn_types.is_empty());
    move |position: usize| unknown_head || fn_types.iter().any(|typ| matches!(typ, Atom::Expression(fn_type)
        if fn_type.children().len() == arity + 1
            && [ATOM_TYPE_ATOM, ATOM_TYPE_EXPRESSION].contains(&fn_type.children()[position])))
}

fn replace_undefined_types(atom: &Atom) -> Atom {
    let mut atom = atom.clone();
    atom.iter_mut().filter(|atom| **atom == ATOM_TYPE_UNDEFINED)
        .for_each(|atom| *atom = Atom::gnd(UndefinedTypeMatch{}));
    atom
}

fn get_matched_types(space: &DynSpace, atom: &Atom, typ: &Atom) -> Vec<(Atom, Bindings)> {
    let types = get_atom_types(space, atom);
    types.into_iter().filter(AtomType::is_valid).flat_map(|t| {
        // TODO: write a unit test
        let t = make_variables_unique(t.into_atom());
        match_types_with_conversion(space, &t, typ, &Bindings::new(), match_reducted_types,
            &|_, typ| check_meta_type(atom, typ))
            .into_iter().flatten().map(move |bindings| (t.clone(), bindings))
    }).collect()
}

/// Checks if passed `atom` has the given `typ` in context of the given `space`.
/// This function can be used for a simple type check when there is no need
/// to know type parameters.
///
/// # Examples
///
/// ```
/// use hyperon_atom::expr;
/// use hyperon::metta::runner::*;
/// use hyperon::metta::text::SExprParser;
/// use hyperon::metta::types::check_type;
///
/// let metta = Metta::new(None);
/// metta.run(SExprParser::new("(: a A) (: a B)")).unwrap();
///
/// assert!(check_type(&metta.space(), &expr!("a"), &expr!("B")));
/// ```
pub fn check_type(space: &DynSpace, atom: &Atom, typ: &Atom) -> bool {
    check_meta_type(atom, typ) || !get_matched_types(space, atom, typ).is_empty()
}

pub fn get_meta_type(atom: &Atom) -> Atom {
    match atom {
        Atom::Symbol(_) => ATOM_TYPE_SYMBOL,
        Atom::Variable(_) => ATOM_TYPE_VARIABLE,
        Atom::Grounded(_) => ATOM_TYPE_GROUNDED,
        Atom::Expression(_) => ATOM_TYPE_EXPRESSION,
    }
}

fn check_meta_type(atom: &Atom, typ: &Atom) -> bool {
    *typ == ATOM_TYPE_ATOM || *typ == get_meta_type(atom)
}

/// Returns true if atom is typed correctly. For example it can be used to
/// check if function arguments have correct types.
///
/// # Examples
///
/// ```
/// use hyperon_atom::expr;
/// use hyperon::metta::runner::*;
/// use hyperon::metta::text::SExprParser;
/// use hyperon::metta::types::validate_atom;
///
/// let metta = Metta::new(None);
/// metta.run(SExprParser::new("(: foo (-> A B)) (: a A) (: b B)")).unwrap();
///
/// let space = metta.space();
/// assert!(validate_atom(&space, &expr!("foo" "a")));
/// assert!(!validate_atom(&space, &expr!("foo" "b")));
/// ```
pub fn validate_atom(space: &DynSpace, atom: &Atom) -> bool {
    get_atom_types_internal(space, atom).iter().all(AtomType::is_valid)
}

#[cfg(test)]
mod tests {
    use super::*;
    use hyperon_atom::matcher::atoms_are_equivalent;
    use crate::metta::runner::*;
    use crate::metta::text::SExprParser;
    use hyperon_common::assert_eq_no_order;
    use hyperon_macros::metta;

    macro_rules! typ {
        ($($typ:tt)*) => { AtomType::value(metta!($($typ)*)) }
    }
    macro_rules! typ_app {
        ($($typ:tt)*) => { AtomType::application(metta!($($typ)*)) }
    }
    macro_rules! typ_err {
        ($typ:tt , $err:tt) => { AtomType::error(metta!($typ), metta!($err)) }
    }

    fn metta_space(text: &str) -> DynSpace {
        let metta = Metta::new(Some(EnvBuilder::test_env()));
        let mut space = GroundingSpace::new();
        let mut parser = SExprParser::new(text);
        while let Some(atom) = parser.parse(&*metta.tokenizer().borrow()).unwrap() {
            space.add(atom);
        }
        space.into()
    }

    fn atom(atom_str: &str) -> Atom {
        let metta = Metta::new(Some(EnvBuilder::test_env()));
        let mut parser = SExprParser::new(atom_str);
        let atom = parser.parse(&*metta.tokenizer().borrow()).unwrap().expect("Single atom is expected");
        atom
    }

    fn grammar_space() -> DynSpace {
        let mut space = GroundingSpace::new();
        space.add(expr!(":" "answer" ("->" "Sent" "Sent")));
        space.add(expr!(":<" "Quest" "Sent"));
        space.add(expr!(":<" ("Aux" "Subj" "Verb" "Obj") "Quest"));
        space.add(expr!(":<" "Pron" "Subj"));
        space.add(expr!(":<" "NG" "Subj"));
        space.add(expr!(":<" "Pron" "Obj"));
        space.add(expr!(":<" "NG" "Obj"));
        space.add(expr!(":<" ("Det" "Noun") "NG"));
        space.add(expr!(":" "you" "Pron"));
        space.add(expr!(":" "do" "Aux"));
        space.add(expr!(":" "do" "Verb"));
        space.add(expr!(":" "like" "Verb"));
        space.add(expr!(":" "a" "Det"));
        space.add(expr!(":" "pizza" "Noun"));
        space.into()
    }

    #[test]
    fn test_check_type() {
        let mut space = GroundingSpace::new();
        space.add(expr!(":" "do" "Verb"));
        space.add(expr!(":" "do" "Aux"));
        let space = space.into();

        let aux = sym!("Aux");
        let verb = sym!("Verb");

        let nonsense = sym!("nonsense");
        assert!(check_type(&space, &nonsense, &ATOM_TYPE_UNDEFINED));
        assert!(check_type(&space, &nonsense, &aux));

        let _do = sym!("do");
        assert!(check_type(&space, &_do, &ATOM_TYPE_UNDEFINED));
        assert!(check_type(&space, &_do, &aux));
        assert!(check_type(&space, &_do, &verb));
        assert!(!check_type(&space, &_do, &sym!("Noun")));

    }

    #[test]
    fn test_check_expr_type() {
        let mut space = GroundingSpace::new();
        space.add(expr!(":" "i" "Pron"));
        space.add(expr!(":" "like" "Verb"));
        space.add(expr!(":" "music" "Noun"));
        space.add(expr!(":" ("do" "you" "like" "music") "Quest"));
        space.add(expr!(":<" ("Pron" "Verb" "Noun") "Statement"));
        let space = space.into();

        let i_like_music = expr!("i" "like" "music");
        assert!(check_type(&space, &i_like_music, &ATOM_TYPE_UNDEFINED));
        assert!(check_type(&space, &i_like_music, &expr!("Pron" "Verb" "Noun")));
        assert!(check_type(&space, &i_like_music, &sym!("Statement")));

        assert!(check_type(&space, &expr!("do" "you" "like" "music"), &sym!("Quest")));
    }

    #[test]
    fn computed_types_match_in_applications_and_casts() {
        let space = metta_space("
            (= (succ $n) (+ 1 $n))
            (: two (Vec (succ 1)))
            (: want-two (-> (Vec 2) Accepted))
        ");
        assert!(check_type(&space, &atom("two"), &atom("(Vec 2)")));
        assert!(check_type(&space, &atom("(want-two two)"), &atom("Accepted")));
        assert!(!check_type(&space, &atom("two"), &atom("(Vec 3)")));
    }

    #[test]
    fn conversion_leaves_parts_with_variables_and_requires_one_normal_form() {
        let space = metta_space("
            (= (OnlyTrue True) Nat)
            (= (Any $x) Nat)
            (= (Choice) Nat)
            (= (Choice) Bool)
            (: zero Nat)
            (: specialized (-> (OnlyTrue $n) Accepted))
            (: uniform (-> (Any $n) Accepted))
            (: ambiguous (-> (Choice) Accepted))
        ");
        assert!(!validate_atom(&space, &atom("(specialized zero)")));
        // `(Any $n)` has no value before `$n` is known.
        assert!(!validate_atom(&space, &atom("(uniform zero)")));
        assert!(!validate_atom(&space, &atom("(ambiguous zero)")));
    }

    #[test]
    fn conversion_reduces_the_closed_parts_of_a_type_with_variables() {
        // A type with variables is not evaluated as a whole, but its closed
        // parts are, also inside an argument which has variables itself.
        let space = metta_space("
            (: VecN (-> Type Number Type))
            (: Pair (-> Type Number Type))
            (: Box (-> Type Type))
            (: v2 (VecN Bool 2))
            (: bp (Box (Pair Bool 2)))
            (: want-open (-> (VecN $t (+ 1 1)) Accepted))
            (: want-nested (-> (Box (Pair $u (+ 1 1))) Accepted))
        ");
        assert!(validate_atom(&space, &atom("(want-open v2)")));
        assert!(validate_atom(&space, &atom("(want-nested bp)")));
    }

    #[test]
    fn conversion_keeps_the_arguments_a_type_holds() {
        // A type whose evaluation has two results has its parts reduced, but
        // not an argument its head holds, nor an argument of a variable head,
        // which may stand for such a head: (Held (plus Z Z)) is not (Held Z).
        let space = metta_space("
            (: Nat Type)
            (: Z Nat)
            (: plus (-> Nat Nat Nat))
            (= (plus Z $m) $m)
            (: Held (-> Atom Type))
            (= (Held $x) A)
            (= (Held $x) B)
            (: raw (Held (plus Z Z)))
            (: held-z (Held Z))
            (: want-z (-> (Held Z) Accepted))
            (: take-family (-> ($F (plus Z Z)) Accepted))
            (: S (-> Nat Nat))
            (: pick-nat (-> Nat))
            (= (pick-nat) Z)
            (= (pick-nat) (S Z))
            (= (held-head) Held)
            (: raw-head ((held-head) (pick-nat)))
            (: want-held-pick (-> (Held (pick-nat)) Accepted))
            (: raw-head-plus ((held-head) (plus Z Z)))
            (: want-held-plus (-> (Held (plus Z Z)) Accepted))
        ");
        assert!(!validate_atom(&space, &atom("(want-z raw)")));
        assert!(validate_atom(&space, &atom("(want-z held-z)")));
        assert!(!validate_atom(&space, &atom("(take-family held-z)")));
        assert!(validate_atom(&space, &atom("(take-family raw)")));
        // Nor is the head reduced on its own: it decides which arguments are
        // held.
        assert!(!validate_atom(&space, &atom("(want-held-pick raw-head)")));
        assert!(!validate_atom(&space, &atom("(want-held-plus raw-head-plus)")));
    }

    #[test]
    fn type_comparison_merges_later_custom_matches_when_consumed() {
        use std::rc::Rc;

        #[derive(Clone, Debug, PartialEq)]
        struct Alternatives;

        impl Display for Alternatives {
            fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
                f.write_str("Alternatives")
            }
        }

        impl Grounded for Alternatives {
            fn type_(&self) -> Atom { ATOM_TYPE_TYPE }
            fn as_match(&self) -> Option<&dyn CustomMatch> { Some(self) }
        }

        impl CustomMatch for Alternatives {
            fn match_(&self, _: &Atom) -> MatchResultIter {
                Box::new([sym!("A"), sym!("B")].into_iter().map(|value| {
                    Bindings::new().add_var_binding(VariableAtom::new("index"), value).unwrap()
                }))
            }
        }

        #[derive(Clone, Debug, PartialEq)]
        struct MatchAfterFirst(Rc<Cell<bool>>);

        impl Display for MatchAfterFirst {
            fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
                f.write_str("MatchAfterFirst")
            }
        }

        impl Grounded for MatchAfterFirst {
            fn type_(&self) -> Atom { ATOM_TYPE_TYPE }
            fn as_match(&self) -> Option<&dyn CustomMatch> { Some(self) }
        }

        impl CustomMatch for MatchAfterFirst {
            fn match_(&self, atom: &Atom) -> MatchResultIter {
                if *atom == sym!("A") || self.0.get() {
                    Box::new(std::iter::once(Bindings::new()))
                } else {
                    Box::new(std::iter::empty())
                }
            }
        }

        let space = metta_space("");
        let enabled = Rc::new(Cell::new(false));
        let bindings = Bindings::new().add_var_binding(
            VariableAtom::new("index"), Atom::gnd(MatchAfterFirst(enabled.clone()))).unwrap();
        let mut matches = match_types_with_conversion(
            &space, &Atom::gnd(Alternatives), &sym!("Test"), &bindings, matcher::match_atoms, &|_, _| false).unwrap();
        assert!(matches.next().is_some());
        enabled.set(true);
        assert!(matches.next().is_some());
        assert!(matches.next().is_none());
    }

    #[test]
    fn conversion_keeps_types_with_invalid_arithmetic_or_unfinished_evaluation() {
        let space = metta_space("(= (Loop) (Loop))");
        // Plain HE's arithmetic itself can panic here. Conversion must
        // leave an invalid operation alone and allow type checking to fail.
        let overflow = atom("(Vec (/ -9223372036854775808 -1))");
        assert_eq!(reduce_type(&space, &overflow), overflow);
        let divide_by_zero = atom("(Vec (% 1 0))");
        assert_eq!(reduce_type(&space, &divide_by_zero), divide_by_zero);
        let cycle = atom("(Loop)");
        assert_eq!(reduce_type(&space, &cycle), cycle);
    }

    #[test]
    fn nested_type() {
        let space = metta_space("
            (: a A)
            (:< A B)
            (:< B C)
            (:< C D)
        ");

        assert!(check_type(&space, &atom("a"), &atom("D")));
    }

    #[test]
    fn nested_loop_type() {
        let space = metta_space("
            (:< B A)
            (: a A)
            (:< A B)
            (:< B C)
        ");

        assert!(check_type(&space, &atom("a"), &atom("C")));
    }

    #[test]
    fn test_validate_atom() {
        let space = grammar_space();
        let expr = expr!("answer" ("do" "you" "like" ("a" "pizza")));

        assert!(validate_atom(&space, &expr));
    }

    #[test]
    fn validate_symbol() {
        let space = DynSpace::new(GroundingSpace::new());
        assert!(validate_atom(&space, &sym!("a")));
    }

    #[test]
    fn simple_types() {
        let space = metta_space("
            (: blue Color)
            (: balloon Object)
        ");

        assert!(check_type(&space, &atom("(blue balloon)"),
            &atom("(Color Object)")));
    }

    #[test]
    fn arrow_type() {
        let space = metta_space("
            (: a (-> B A))
        ");

        assert!(check_type(&space, &atom("a"), &atom("(-> B A)")));
    }

    #[test]
    fn arrow_allows_specific_type() {
        let space = metta_space("
            (: a (-> B A))
            (: b B)
            (: c C)
        ");

        assert!(validate_atom(&space, &atom("(a b)")));
        assert!(check_type(&space, &atom("(a b)"), &ATOM_TYPE_UNDEFINED));
        assert!(!validate_atom(&space, &atom("(a c)")));
        assert!(!check_type(&space, &atom("(a c)"), &ATOM_TYPE_UNDEFINED));
    }

    #[test]
    fn validate_basic_expr() {
        let space = DynSpace::new(GroundingSpace::new());
        assert!(validate_atom(&space, &expr!({5})));
        assert!(validate_atom(&space, &expr!("+" {3} {5})));
        assert!(validate_atom(&space, &expr!("=" ("f" x) x)));
    }

    #[test]
    fn simple_dep_types() {
        let space = metta_space("
            (: = (-> $t $t Prop))
            (: Entity Prop)
            (: Human (-> Entity Prop))
            (: Socrates Entity)
            (: (Human Socrates) Prop)
            (: Plato Entity)
            (: Mortal (-> Entity Prop))
            (: HumansAreMortal (-> (Human $t) (Mortal $t)))
            (: Time NotEntity)
            (: SocratesIsHuman (Human Socrates))
            (: SocratesIsMortal (Mortal Socrates))
        ");
        let t = &atom("Prop");
        assert!(check_type(&space, &atom("(Human Socrates)"), t));
        assert!(check_type(&space, &atom("(Human Plato)"), t));
        assert!(!check_type(&space, &atom("(Human Time)"), t));
        assert!(!validate_atom(&space, &atom("(Human Time)")));
        assert!(!check_type(&space, &atom("(Human Time)"), &atom("((-> Entity Prop) NotEntity)")));
        assert!(check_type(&space, &atom("(= Socrates Socrates)"), t));
        assert!(check_type(&space, &atom("(= Socrates Plato)"), t));
        assert!(check_type(&space, &atom("(= Socrates Untyped)"), t));
        assert!(!check_type(&space, &atom("(= Socrates Time)"), t));

        assert!(validate_atom(&space, &atom("(HumansAreMortal SocratesIsHuman)")));
        assert!(!validate_atom(&space, &atom("(HumansAreMortal (Human Socrates))")));
        assert!(!validate_atom(&space, &atom("(HumansAreMortal (Human Plato))")));
        assert!(!validate_atom(&space, &atom("(HumansAreMortal (Human Time))")));
        assert!(!validate_atom(&space, &atom("(HumansAreMortal Human)")));
        assert!(!check_type(&space, &atom("(HumansAreMortal (Human Socrates))"),
                            &atom("(Mortal Socrates)")));
        assert!(check_type(&space, &atom("(HumansAreMortal SocratesIsHuman)"),
                           &atom("(Mortal Socrates)")));

        assert!(!validate_atom(&space, &atom("(= SocratesIsHuman (Human Socrates))")));
        assert!(!validate_atom(&space, &atom("(= SocratesIsHuman (Human Plato))")));
        assert!(!check_type(&space, &atom("(= SocratesIsHuman (Human Socrates))"), t));
        assert!(!validate_atom(&space, &atom("(= SocratesIsHuman (Human Time))")));
        assert!(validate_atom(&space, &atom("(= SocratesIsMortal (HumansAreMortal SocratesIsHuman))")));
        assert!(validate_atom(&space, &atom("(= (Mortal Socrates) (Mortal Plato))")));
    }

    #[test]
    fn dep_types_prop() {
        let space = metta_space("
            (: Sam Entity)
            (: Frog (-> Entity Prop))
            (: Green (-> Entity Prop))
            (: Croaks (-> Entity Prop))
            (: GreenAndCroaksIsFrog (-> (Green $t) (Croaks $t) (Frog $t)))
            (: SamIsGreen (Green Sam))
            (: SamCroaks (Croaks Sam))
        ");
        assert!(validate_atom(&space, &atom("(GreenAndCroaksIsFrog SamIsGreen SamCroaks)")));
        assert!(check_type(&space, &atom("(GreenAndCroaksIsFrog SamIsGreen SamCroaks)"),
                           &atom("(Frog Sam)")));
    }

    #[test]
    fn arrow_allows_undefined_type() {
        let space = metta_space("
            (: a (-> B A))
        ");

        assert!(validate_atom(&space, &atom("(a b)")));
    }

    #[test]
    fn arrow_has_type_of_returned_value() {
        let space = metta_space("
            (: a (-> B A))
            (: b B)
        ");

        assert!(check_type(&space, &atom("(a b)"), &atom("A")));
    }

    #[test]
    fn nested_arrow_type() {
        let space = metta_space("
            (: a (-> B A))
            (: h (-> (-> B A) C))
        ");

        assert!(validate_atom(&space, &atom("(h a)")));
    }

    #[test]
    fn nested_return_type() {
        let space = metta_space("
            (: a (-> B A))
            (: b B)
            (: h (-> A C))
        ");

        assert!(validate_atom(&space, &atom("(h (a b))")));
    }

    #[test]
    fn validate_non_functional_expression() {
        let space = metta_space("
            (: a A)
            (: b B)
        ");

        assert!(validate_atom(&space, &atom("(a b)")));
    }

    #[test]
    fn check_type_non_functional_expression() {
        let space = metta_space("
            (: a (-> C D))
            (: a A)
            (: b B)
        ");

        assert!(check_type(&space, &atom("(a b)"), &atom("(A B)")));
    }

    #[test]
    fn get_atom_types_symbol() {
        let space = metta_space("
            (: a A)
            (: a AA)
        ");
        assert_eq_no_order!(get_atom_types(&space, &atom("a")), vec![typ!(A), typ!(AA)]);
        assert_eq_no_order!(get_atom_types(&space, &atom("b")), vec![AtomType::undefined()]);
    }

    #[test]
    fn get_atom_types_variable() {
        let space = DynSpace::new(GroundingSpace::new());
        assert_eq!(get_atom_types(&space, &atom("$x")), vec![AtomType::undefined()]);
    }

    #[test]
    fn get_atom_types_grounded_atom() {
        let space = DynSpace::new(GroundingSpace::new());
        assert_eq!(get_atom_types(&space, &Atom::value(3)), vec![typ!(i32)]);
    }

    #[derive(Debug, Clone, PartialEq)]
    struct GroundedAtomWithParameterizedType(Atom);

    impl std::fmt::Display for GroundedAtomWithParameterizedType {
        fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
            write!(f, "GroundedAtomWithParameterizedType({})", self.0)
        }
    }

    impl Grounded for GroundedAtomWithParameterizedType {
        fn type_(&self) -> Atom {
            self.0.clone()
        }
    }

    #[test]
    fn get_atom_types_variables_are_substituted_for_grounded_atom_type() {
        let actual_type = Atom::var("t");
        let gnd = GroundedAtomWithParameterizedType(actual_type.clone());
        let resolved_type = get_atom_types(&GroundingSpace::new().into(), &Atom::gnd(gnd));
        assert_eq!(resolved_type.len(), 1);
        assert!(resolved_type[0].is_valid());
        assert_ne!(resolved_type[0].as_atom(), &actual_type);
        assert!(atoms_are_equivalent(resolved_type[0].as_atom(), &actual_type));
    }

    #[test]
    fn parameterized_atom_types_should_not_conflict() {
        let actual_type = Atom::expr([ARROW_SYMBOL, Atom::var("t"), Atom::var("t")]);
        let gnd_1 = GroundedAtomWithParameterizedType(actual_type.clone());
        let gnd_2 = GroundedAtomWithParameterizedType(actual_type.clone());
        let resolved_type_1 = get_atom_types(&GroundingSpace::new().into(), &Atom::gnd(gnd_1));
        let resolved_type_2 = get_atom_types(&GroundingSpace::new().into(), &Atom::gnd(gnd_2));

        //Types of gnd_1 and gnd_2 are different in the space
        assert_ne!(resolved_type_1, resolved_type_2);

        //But the types are still equivalent
        assert_eq!(resolved_type_1.len(), 1);
        assert_eq!(resolved_type_2.len(), 1);
        assert!(resolved_type_1[0].is_valid());
        assert!(resolved_type_2[0].is_valid());
        assert!(atoms_are_equivalent(resolved_type_1[0].as_atom(), &actual_type));
        assert!(atoms_are_equivalent(resolved_type_2[0].as_atom(), &actual_type));
        assert!(atoms_are_equivalent(resolved_type_1[0].as_atom(), resolved_type_2[0].as_atom()));
    }

    #[test]
    fn get_atom_types_tuple() {
        let space = metta_space("
            (: a A)
            (: a AA)
            (: b B)
            (: b BB)
        ");
        assert_eq_no_order!(get_atom_types(&space, &metta!((a b))),
            vec![typ!((A B)), typ!((AA B)), typ!((A BB)), typ!((AA BB))]);
        assert_eq_no_order!(get_atom_types(&space, &metta!((a c))),
            vec![AtomType::undefined()]);
        assert_eq_no_order!(get_atom_types(&space, &metta!((c d))), vec![AtomType::undefined()]);
    }

    #[test]
    fn get_atom_types_function_call_and_tuple() {
        let space = metta_space("
            (: a (-> B C))
            (: a A)
            (: b B)
        ");
        assert_eq!(get_atom_types(&space, &metta!((a b))), vec![typ!((A B)), typ_app!(C)]);
    }

    #[test]
    fn get_atom_types_empty_expression() {
        let space = DynSpace::new(GroundingSpace::new());
        assert_eq!(get_atom_types(&space, &Atom::expr([])), vec![AtomType::undefined()]);
    }

    #[test]
    fn get_atom_types_function_call_simple() {
        let space = metta_space("
            (: f (-> B C))
            (: b B)
        ");
        assert_eq!(get_atom_types(&space, &atom("(f b)")), vec![typ_app!(C)]);
        assert_eq!(get_atom_types(&space, &atom("(f a)")), vec![typ_app!(C)]);
    }

    #[test]
    fn get_atom_types_function_call_meta_types() {
        let space = metta_space("
            (: f_atom (-> Atom D))
            (: f_expr (-> Expression D))
            (: f_var (-> Variable D))
            (: f_sym (-> Symbol D))
            (: f_gnd (-> Grounded D))
            (: b B)
        ");
        assert_eq!(get_atom_types(&space, &metta!((f_atom b))), vec![typ_app!(D)]);
        assert_eq!(get_atom_types(&space, &metta!((f_sym b))), vec![typ_app!(D)]);
        assert_eq!(get_atom_types(&space, &metta!((f_expr b))), vec![typ_err!((-> Expression D) , (Error (f_expr b) (BadArgType 1 Expression B)))]);
        assert_eq!(get_atom_types(&space, &metta!((f_var b))), vec![typ_err!((-> Variable D) , (Error (f_var b) (BadArgType 1 Variable B)))]);
        assert_eq!(get_atom_types(&space, &metta!((f_gnd b))), vec![typ_err!((-> Grounded D) , (Error (f_gnd b) (BadArgType 1 Grounded B)))]);

        assert_eq!(get_atom_types(&space, &metta!((f_atom $b))), vec![typ_app!(D)]);
        //assert_eq!(get_atom_types(&space, &metta!((f_sym $b))), vec![]);
        //assert_eq!(get_atom_types(&space, &metta!((f_expr $b))), vec![]);
        assert_eq!(get_atom_types(&space, &metta!((f_var $b))), vec![typ_app!(D)]);
        //assert_eq!(get_atom_types(&space, &metta!((f_gnd $b))), vec![]);

        assert_eq!(get_atom_types(&space, &metta!((f_atom (b)))), vec![typ_app!(D)]);
        // Here and below: when interpreter cannot find a function type for
        // expression it evaluates it. Thus any argument expression without
        // a function type can potentially suit as a legal argument.
        assert_eq!(get_atom_types(&space, &metta!((f_sym (b)))), vec![typ_err!((-> Symbol D) , (Error (f_sym (b)) (BadArgType 1 Symbol (B))))]);
        assert_eq!(get_atom_types(&space, &metta!((f_expr (b)))), vec![typ_app!(D)]);
        assert_eq!(get_atom_types(&space, &metta!((f_var (b)))), vec![typ_err!((-> Variable D) , (Error (f_var (b)) (BadArgType 1 Variable (B))))]);
        assert_eq!(get_atom_types(&space, &metta!((f_gnd (b)))), vec![typ_err!((-> Grounded D) , (Error (f_gnd (b)) (BadArgType 1 Grounded (B))))]);

        assert_eq!(get_atom_types(&space, &metta!((f_atom 1))), vec![typ_app!(D)]);
        assert_eq!(get_atom_types(&space, &metta!((f_sym 1))), vec![typ_err!((-> Symbol D) , (Error (f_sym 1) (BadArgType 1 Symbol Number)))]);
        assert_eq!(get_atom_types(&space, &metta!((f_expr 1))), vec![typ_err!((-> Expression D) , (Error (f_expr 1) (BadArgType 1 Expression Number)))]);
        assert_eq!(get_atom_types(&space, &metta!((f_var 1))), vec![typ_err!((-> Variable D) , (Error (f_var 1) (BadArgType 1 Variable Number)))]);
        assert_eq!(get_atom_types(&space, &metta!((f_gnd 1))), vec![typ_app!(D)]);
    }

    #[test]
    fn get_atom_types_function_call_incorrect_arguments() {
        let space = metta_space("
            (: a (-> C D))
            (: b B)
        ");
        assert_eq!(get_atom_types(&space, &atom("(a b)")), vec![typ_err!((-> C D), (Error (a b) (BadArgType 1 C B)))]);
    }

    #[test]
    fn get_atom_types_function_call_parameterized_types() {
        let space = metta_space("
            (: = (-> $t $t Type))
            (: Some (-> $p Type))
            (: foo (-> (Some P)))
            (: bar (-> $p (Some $p)))
            (: p X)
            (: p P)
        ");
        assert_eq!(get_atom_types(&space, &atom("(= (foo) (bar p))")),
            vec![typ_app!(Type)]);
    }

    #[test]
    fn check_type_parameterized_type_no_variable_bindings() {
        let space = metta_space("
            (: Pair (-> $a $b Type))
            (: A (Pair $c $d))
        ");

        assert!(check_type(&space, &atom("A"), &atom("(Pair $e $f)")));
        assert!(check_type(&space, &atom("A"), &atom("(Pair $f $f)")));
    }

    #[test]
    fn check_type_dependent_type_symbol_param() {
        let space = metta_space("
            (: === (-> $a $a Type))
            (: Refl (-> $x (=== $x $x)))

            (: TermSym A)
        ");

        assert!(check_type(&space, &atom("(Refl TermSym)"), &atom("(=== A A)")));
        assert!(!check_type(&space, &atom("(Refl TermSym)"), &atom("(=== A B)")));
        assert!(!check_type(&space, &atom("(Refl TermSym)"), &atom("(=== 42 A)")));
        assert!(!check_type(&space, &atom("(Refl TermSym)"), &atom("(=== A 42)")));
        assert!(check_type(&space, &atom("(Refl TermSym)"), &atom("(=== $a A)")));
        assert!(check_type(&space, &atom("(Refl TermSym)"), &atom("(=== A $a)")));
        assert!(check_type(&space, &atom("(Refl TermSym)"), &atom("(=== $a $a)")));
        assert!(check_type(&space, &atom("(Refl TermSym)"), &atom("(=== $a $b)")));
    }

    #[test]
    fn check_type_dependent_type_grounded_param() {
        let space = metta_space("
            (: === (-> $a $a Type))
            (: Refl (-> $x (=== $x $x)))

            (: TermGnd 42)
        ");

        assert!(check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== 42 42)")));
        assert!(!check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== 42 24)")));
        assert!(!check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== 42 A)")));
        assert!(!check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== A 42)")));
        assert!(check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== $a 42)")));
        assert!(check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== 42 $a)")));
        assert!(check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== $a $a)")));
        assert!(check_type(&space, &atom("(Refl TermGnd)"), &atom("(=== $a $b)")));
    }

    #[test]
    fn check_type_accept_meta_type() {
        let type_r = &atom("R");
        let space = metta_space("
            (: R Type)
            (: A Type)
            (: B Type)
            (: a A)
            (: b B)

            (: aF (-> A R))
            (: atomF (-> Atom R))
            (: exprF (-> Expression R))
            (: gndF (-> Grounded R))
            (: symF (-> Symbol R))
            (: varF (-> Variable R))
        ");

        assert!(check_type(&space, &atom("(aF a)"), type_r));
        assert!(!check_type(&space, &atom("(aF b)"), type_r));
        // TODO: (aF b) is incorrectly typed, but it is an Atom and check_type
        // returns True
        assert!(check_type(&space, &atom("(aF b)"), &ATOM_TYPE_ATOM));
        assert!(check_type(&space, &atom("(aF b)"), &ATOM_TYPE_EXPRESSION));
        assert!(!check_type(&space, &atom("(aF b)"), &ATOM_TYPE_SYMBOL));

        assert!(check_type(&space, &atom("(atomF a)"), type_r));
        assert!(check_type(&space, &atom("(atomF ())"), type_r));
        assert!(check_type(&space, &atom("(exprF ())"), type_r));
        assert!(!check_type(&space, &atom("(exprF a)"), type_r));
        assert!(check_type(&space, &atom("(gndF 1)"), type_r));
        assert!(!check_type(&space, &atom("(gndF a)"), type_r));
        assert!(check_type(&space, &atom("(symF a)"), type_r));
        assert!(!check_type(&space, &atom("(symF 1)"), type_r));
        assert!(check_type(&space, &atom("(varF $a)"), type_r));
        assert!(!check_type(&space, &atom("(varF a)"), type_r));
    }

    #[test]
    fn check_type_return_meta_type() {
        let type_r = &atom("R");
        let space = metta_space("
            (: R Type)
            (: A Type)
            (: B Type)
            (: a A)
            (: b B)

            (: atomR (-> A Atom))
            (: exprR (-> A Expression))
            (: gndR (-> A Grounded))
            (: symR (-> A Symbol))
            (: varR (-> A Variable))

            (: atomF (-> Atom R))
            (: exprF (-> Expression R))
            (: gndF (-> Grounded R))
            (: symF (-> Symbol R))
            (: varF (-> Variable R))
        ");

        assert!(check_type(&space, &atom("(atomF (atomR a))"), type_r));
        assert!(check_type(&space, &atom("(atomF (exprR a))"), type_r));
        assert!(check_type(&space, &atom("(atomF (gndR a))"), type_r));
        assert!(check_type(&space, &atom("(atomF (symR a))"), type_r));
        assert!(check_type(&space, &atom("(atomF (varR a))"), type_r));

        assert!(check_type(&space, &atom("(exprF (exprR a))"), type_r));
        // TODO: it is incorrectly typed, but (atomR a) is an Expression and
        // check_type returns True
        assert!(check_type(&space, &atom("(exprF (atomR a))"), type_r));

        assert!(check_type(&space, &atom("(gndF (gndR a))"), type_r));
        assert!(!check_type(&space, &atom("(gndF (atomR a))"), type_r));
        assert!(check_type(&space, &atom("(symF (symR a))"), type_r));
        assert!(!check_type(&space, &atom("(symF (atomR a))"), type_r));
        assert!(check_type(&space, &atom("(varF (varR a))"), type_r));
        assert!(!check_type(&space, &atom("(varF (atomR a))"), type_r));
    }

    #[test]
    fn validate_atom_accept_meta_type() {
        let space = metta_space("
            (: R Type)
            (: A Type)
            (: B Type)
            (: a A)
            (: b B)

            (: aF (-> A R))
            (: atomF (-> Atom R))
            (: exprF (-> Expression R))
            (: gndF (-> Grounded R))
            (: symF (-> Symbol R))
            (: varF (-> Variable R))
        ");

        assert!(validate_atom(&space, &atom("(aF a)")));
        assert!(!validate_atom(&space, &atom("(aF b)")));

        assert!(validate_atom(&space, &atom("(atomF a)")));
        assert!(validate_atom(&space, &atom("(atomF ())")));
        assert!(validate_atom(&space, &atom("(exprF ())")));
        assert!(!validate_atom(&space, &atom("(exprF a)")));
        assert!(validate_atom(&space, &atom("(gndF 1)")));
        assert!(!validate_atom(&space, &atom("(gndF a)")));
        assert!(validate_atom(&space, &atom("(symF a)")));
        assert!(!validate_atom(&space, &atom("(symF 1)")));
        assert!(validate_atom(&space, &atom("(varF $a)")));
        assert!(!validate_atom(&space, &atom("(varF a)")));
    }

    #[test]
    fn validate_atom_return_meta_type() {
        let space = metta_space("
            (: R Type)
            (: A Type)
            (: B Type)
            (: a A)
            (: b B)

            (: atomR (-> A Atom))
            (: exprR (-> A Expression))
            (: gndR (-> A Grounded))
            (: symR (-> A Symbol))
            (: varR (-> A Variable))

            (: atomF (-> Atom R))
            (: exprF (-> Expression R))
            (: gndF (-> Grounded R))
            (: symF (-> Symbol R))
            (: varF (-> Variable R))
        ");

        assert!(validate_atom(&space, &atom("(atomF (atomR a))")));
        assert!(validate_atom(&space, &atom("(atomF (exprR a))")));
        assert!(validate_atom(&space, &atom("(atomF (gndR a))")));
        assert!(validate_atom(&space, &atom("(atomF (symR a))")));
        assert!(validate_atom(&space, &atom("(atomF (varR a))")));

        assert!(validate_atom(&space, &atom("(exprF (exprR a))")));
        // TODO: (exprF (atomR a)) is incorrectly typed, but (atomR a)
        // is an Expression and validate_atom returns True
        assert!(validate_atom(&space, &atom("(exprF (atomR a))")));

        assert!(validate_atom(&space, &atom("(gndF (gndR a))")));
        assert!(!validate_atom(&space, &atom("(gndF (atomR a))")));
        assert!(validate_atom(&space, &atom("(symF (symR a))")));
        assert!(!validate_atom(&space, &atom("(symF (atomR a))")));
        assert!(validate_atom(&space, &atom("(varF (varR a))")));
        assert!(!validate_atom(&space, &atom("(varF (atomR a))")));
    }

    #[test]
    fn tuple_with_undefined_member() {
        let space = metta_space("(: F %Undefined%)");
        assert_eq!(get_atom_types_internal(&space, &atom("(F arg)")), vec![]);

        let gnd = GroundedAtomWithParameterizedType(ATOM_TYPE_UNDEFINED);
        assert_eq!(get_atom_types_internal(&space, &expr!({gnd} "a")), vec![]);
    }

}
