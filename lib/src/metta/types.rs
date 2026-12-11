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
use hyperon_atom::matcher::{Bindings, BindingsSet, MatchResultIter, apply_bindings_to_atom_move, atoms_are_equivalent};
use hyperon_space::{DynSpace, index::PrefixKey};

use std::borrow::Cow;
use std::cell::Cell;
use std::collections::{HashMap, HashSet};
use std::fmt::{Display, Debug};
use itertools::Itertools;
use hyperon_atom::gnd::number::Number;

/// Default bound on the depth of subtype derivations: 0, which means no bound. The search for
/// supertypes is bounded only when the user sets a bound, like the interpreter's stack depth.
pub const DEFAULT_TYPE_SEARCH_DEPTH: usize = 0;
thread_local! {
    static TYPE_SEARCH_DEPTH: Cell<usize> = const { Cell::new(DEFAULT_TYPE_SEARCH_DEPTH) };
}

pub(crate) struct TypeSearchScope(usize);
impl Drop for TypeSearchScope {
    fn drop(&mut self) { TYPE_SEARCH_DEPTH.with(|limit| limit.set(self.0)); }
}

pub(crate) fn type_search_depth() -> usize { TYPE_SEARCH_DEPTH.with(Cell::get) }

pub(crate) fn scoped_type_search_depth(depth: usize) -> TypeSearchScope {
    TypeSearchScope(TYPE_SEARCH_DEPTH.with(|limit| limit.replace(depth)))
}

fn type_search_limit_error(atom: Atom, depth: usize) -> Atom {
    Atom::expr([ERROR_SYMBOL, atom, Atom::expr([sym!("TypeSearchLimit"), Atom::gnd(Number::Integer(depth.min(i64::MAX as usize) as i64))])])
}

pub(crate) fn is_type_search_limit_error(error: &Atom) -> bool {
    match error {
        Atom::Expression(expr) => match expr.children() {
            [op, _, Atom::Expression(reason)] if *op == ERROR_SYMBOL =>
                reason.children().first() == Some(&sym!("TypeSearchLimit")),
            _ => false,
        },
        _ => false,
    }
}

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

/// Lazily enumerates types followed by their supertypes.
///
/// The enumeration proceeds in rounds. A round adds each supertype of the types found by the
/// previous round, unless the supertype was known before the round started. Two equal
/// supertypes found by the same round are both kept. A round is computed only when all the
/// types found before are consumed, so a check can stop as soon as it finds a matching type,
/// while a complete enumeration returns the same types in the same order as an eager search.
///
/// A supertype which repeats one of its own ancestors up to renaming of variables is not
/// added. Such a supertype comes from a declaration which introduces a fresh variable on each
/// use, for example `(:< A $x)`: adding it would only produce the same ancestors again under
/// new variable names, without end.
struct TypeClosure<'a> {
    space: &'a DynSpace,
    types: Vec<Atom>,
    /// For each type the index of the type it was derived from
    parents: Vec<Option<usize>>,
    yielded: usize,
    /// Index of the first type found by the last round
    round_start: usize,
    /// Number of the rounds which added types
    depth: usize,
    /// Maximum number of such rounds, 0 means no limit
    limit: usize,
    finished: bool,
}

impl<'a> TypeClosure<'a> {
    fn new(space: &'a DynSpace, types: Vec<Atom>) -> Self {
        let parents = vec![None; types.len()];
        Self { space, types, parents, yielded: 0, round_start: 0, depth: 0,
            limit: type_search_depth(), finished: false }
    }

    fn repeats_ancestor(&self, index: usize, typ: &Atom) -> bool {
        let mut ancestor = Some(index);
        while let Some(index) = ancestor {
            if atoms_are_equivalent(&self.types[index], typ) {
                return true;
            }
            ancestor = self.parents[index];
        }
        false
    }
}

impl Iterator for TypeClosure<'_> {
    type Item = Result<Atom, usize>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.finished { return None; }
        if self.yielded == self.types.len() {
            let mut found = Vec::new();
            for index in self.round_start..self.types.len() {
                for super_type in query_super_types(self.space, &self.types[index]) {
                    if !self.types.contains(&super_type) && !self.repeats_ancestor(index, &super_type) {
                        found.push((super_type, index));
                    }
                }
            }
            if found.is_empty() {
                self.finished = true;
                return None;
            }
            if self.limit > 0 && self.depth == self.limit {
                self.finished = true;
                return Some(Err(self.limit));
            }
            self.round_start = self.types.len();
            for (super_type, parent) in found {
                self.types.push(super_type);
                self.parents.push(Some(parent));
            }
            self.depth += 1;
        }
        let typ = self.types[self.yielded].clone();
        self.yielded += 1;
        Some(Ok(typ))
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

pub(crate) fn resolve_type<'a>(typ: &'a Atom, bindings: &Bindings) -> Cow<'a, Atom> {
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
    has_variable(typ) && may_compute(space, typ)
}

/// Whether a type is a call which may compute: of a grounded operation, or of
/// a function with an equation which may apply to it.
fn may_compute(space: &DynSpace, typ: &Atom) -> bool {
    let Atom::Expression(expr) = typ else { return false };
    let Some(head) = expr.children().first() else { return false };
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
        match_types_with_conversion(space, actual, formal, bindings, match_reducted_types,
            &|actual, formal| accepts_any_argument(space, actual, formal))
    };

    match (actual, meta, expected) {
        ([actual, actual_tail @ ..], [meta, meta_tail @ ..], [expected, expected_tail @ ..]) => {
            // A type variable which has a value stands for it: the argument's
            // type is compared with that value, which the variable keeps. A
            // value Atom or %Undefined% fits an argument which has a type, but
            // not an ill-typed one, which is evaluated.
            let expected_now = resolve_type(expected, &bindings);
            let wildcard_value = (*expected_now == ATOM_TYPE_UNDEFINED || *expected_now == ATOM_TYPE_ATOM)
                && actual.iter().any(AtomType::is_valid);
            // A type variable whose value is a meta-type demands that
            // meta-type as if it were written. An expression is evaluated for
            // it rather than held, so its own type is checked instead.
            let held_meta = match expected {
                Atom::Variable(var) if meta.first() != Some(&ATOM_TYPE_EXPRESSION) => bindings.resolve(var)
                    .filter(|typ| [ATOM_TYPE_ATOM, ATOM_TYPE_SYMBOL, ATOM_TYPE_VARIABLE, ATOM_TYPE_EXPRESSION, ATOM_TYPE_GROUNDED].contains(typ)),
                _ => None,
            };
            let undefined_or_meta = actual.is_empty()
                || *expected == ATOM_TYPE_UNDEFINED
                || meta.contains(expected)
                || wildcard_value
                || held_meta.is_some_and(|kind| meta.contains(&kind));
            let position = start_len - actual_tail.len();
            if undefined_or_meta {
                check_arg_types_internal(space, actual_tail, meta_tail, expected_tail, bindings, pending, types, fn_type_atom, atom, ret_typ, start_len);
                return;
            }
            // Error records carry the failing function's type, not a type of
            // the argument. Preserve errors when no valid type remains.
            if actual.iter().all(AtomType::is_error) {
                types.extend(actual.iter().cloned());
                return;
            }

            let mut matches = actual.iter()
                .filter(|typ| typ.is_valid())
                .flat_map(|typ| match_with_pending(space, typ.as_atom(), expected, &bindings, position, expected_tail, &pending, &direct))
                .peekable();
            if matches.peek().is_none() {
                for typ in actual.iter().filter(|typ| typ.is_valid()) {
                    let expected = apply_bindings_to_atom_move(expected.clone(), &bindings);
                    types.push(AtomType::error(fn_type_atom.clone(), bad_arg_type(atom, position, expected, typ.as_atom().clone())));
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

fn query_types_direct(space: &DynSpace, atom: &Atom) -> Vec<Atom> {
    let var_x = VariableAtom::new("X").make_unique();
    let types = query_has_type(space, atom, &Atom::Variable(var_x.clone()));
    let atom_x = Atom::Variable(var_x);
    types.into_iter().filter_map(|bindings| {
        let atom = apply_bindings_to_atom_move(atom_x.clone(), &bindings);
        if atom_x == atom || atom == ATOM_TYPE_UNDEFINED {
            None
        } else {
            Some(atom)
        }
    }).collect()
}

fn query_types(space: &DynSpace, atom: &Atom) -> Result<Vec<Atom>, usize> {
    TypeClosure::new(space, query_types_direct(space, atom)).collect()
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

    /// Whether this result reports an unfinished, depth-bounded type search.
    pub fn is_search_limit(&self) -> bool {
        self.get_error().map_or(false, is_type_search_limit_error)
    }

    fn search_limit(atom: &Atom, depth: usize) -> Self {
        Self::error(ATOM_TYPE_UNDEFINED, type_search_limit_error(atom.clone(), depth))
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

/// Query complete type information with an explicit subtype-derivation bound.
/// An unfinished closure yields only a `TypeSearchLimit` error, never a partial type list.
pub fn get_atom_types_with_limit(space: &DynSpace, atom: &Atom, max_depth: usize) -> Vec<AtomType> {
    let _scope = scoped_type_search_depth(max_depth);
    get_atom_types(space, atom)
}

/// Lazy type search for existential checks. Consumers must propagate the final
/// error if they have not established a match.
pub(crate) fn iter_atom_types<'a>(space: &'a DynSpace, atom: &Atom) -> Box<dyn Iterator<Item = AtomType> + 'a> {
    iter_atom_types_internal(space, atom, true)
}

fn iter_atom_types_internal<'a>(space: &'a DynSpace, atom: &Atom, undefined_if_empty: bool) -> Box<dyn Iterator<Item = AtomType> + 'a> {
    match atom {
        Atom::Symbol(_) => {
            let seeds = query_types_direct(space, atom);
            if seeds.is_empty() {
                return if undefined_if_empty {
                    Box::new(std::iter::once(AtomType::undefined()))
                } else {
                    Box::new(std::iter::empty())
                };
            }
            let atom = atom.clone();
            Box::new(TypeClosure::new(space, seeds).map(move |typ| match typ {
                Ok(typ) => AtomType::value(typ),
                Err(depth) => AtomType::search_limit(&atom, depth),
            }))
        },
        Atom::Expression(expr) if expr.children().is_empty() =>
            if undefined_if_empty {
                Box::new(std::iter::once(AtomType::undefined()))
            } else {
                Box::new(std::iter::empty())
            },
        Atom::Expression(expr) => Box::new(ExpressionTypes::new(space, atom, expr, undefined_if_empty)),
        _ if undefined_if_empty => Box::new(get_atom_types(space, atom).into_iter()),
        _ => Box::new(get_atom_types_internal(space, atom).into_iter()),
    }
}

struct ExprTypeInfo {
    op_func_types: Vec<AtomType>,
    arg_types: Vec<Vec<AtomType>>,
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
        Atom::Symbol(_) => match query_types(space, atom) {
            Ok(types) => types.into_iter().map(AtomType::value).collect(),
            Err(depth) => vec![AtomType::search_limit(atom, depth)],
        },
        // TODO: empty expression should have unit type (->), but type checking
        // code cannot handle functional type which doesn't return value
        Atom::Expression(expr) if expr.children().len() == 0 => vec![],
        Atom::Expression(expr) => ExpressionTypes::new(space, atom, expr, false).collect(),
    };
    log::debug!("get_atom_types_internal: return atom {} types {}", atom, types.iter().format(", "));
    if types.iter().any(AtomType::is_search_limit) {
        types.into_iter().filter(AtomType::is_search_limit).collect()
    } else { types }
}

/// Builds expression type information while enumerating tuple types in the
/// original Cartesian-product order. Function types are cached for the later
/// application phase, but do not prevent nearby tuple types from being yielded.
struct ExprTypeInfoBuilder<'a> {
    op_types: Box<dyn Iterator<Item = AtomType> + 'a>,
    arg_type_iters: Vec<Box<dyn Iterator<Item = AtomType> + 'a>>,
    op_value_types: Vec<AtomType>,
    op_func_types: Vec<AtomType>,
    arg_types: Vec<Vec<AtomType>>,
    index: Vec<usize>,
    exhausted: Vec<bool>,
    started: bool,
    finished: bool,
}

impl<'a> ExprTypeInfoBuilder<'a> {
    fn new(space: &'a DynSpace, expr: &ExpressionAtom) -> Self {
        let (op, args) = expr.children().split_first().unwrap();
        let arg_type_iters: Vec<_> = args.iter()
            .map(|arg| iter_atom_types_internal(space, arg, false)).collect();
        let arity = args.len() + 1;
        Self {
            op_types: iter_atom_types_internal(space, op, false),
            arg_type_iters,
            op_value_types: vec![],
            op_func_types: vec![],
            arg_types: (0..args.len()).map(|_| vec![]).collect(),
            index: vec![0; arity],
            exhausted: vec![false; arity],
            started: false,
            finished: false,
        }
    }

    fn arity(&self) -> usize { self.index.len() }

    fn next_value(&mut self, source: usize) -> Option<Result<AtomType, AtomType>> {
        loop {
            let typ = if source == 0 {
                self.op_types.next()
            } else {
                self.arg_type_iters[source - 1].next()
            };
            match typ {
                Some(typ) if typ.is_search_limit() => return Some(Err(typ)),
                Some(typ) if source == 0 && typ.is_function() => self.op_func_types.push(typ),
                Some(typ) => return Some(Ok(typ)),
                None => return None,
            }
        }
    }

    fn ensure_value(&mut self, source: usize, index: usize) -> Result<bool, AtomType> {
        let len = if source == 0 {
            self.op_value_types.len()
        } else {
            self.arg_types[source - 1].len()
        };
        if index < len { return Ok(true); }
        debug_assert_eq!(index, len);
        if self.exhausted[source] { return Ok(false); }
        match self.next_value(source) {
            Some(Ok(typ)) => {
                if source == 0 {
                    self.op_value_types.push(typ);
                } else {
                    self.arg_types[source - 1].push(typ);
                }
                Ok(true)
            },
            Some(Err(error)) => Err(error),
            None => {
                self.exhausted[source] = true;
                Ok(false)
            },
        }
    }

    fn next_tuple(&mut self) -> Option<Result<Atom, AtomType>> {
        if self.finished { return None; }
        let arity = self.arity();
        if !self.started {
            for source in 0..arity {
                match self.ensure_value(source, 0) {
                    Ok(true) => {},
                    Ok(false) => {
                        self.finished = true;
                        return None;
                    },
                    Err(error) => {
                        self.finished = true;
                        return Some(Err(error));
                    },
                }
            }
            self.started = true;
        } else {
            let mut source = arity;
            loop {
                if source == 0 {
                    self.finished = true;
                    return None;
                }
                source -= 1;
                let next = self.index[source] + 1;
                match self.ensure_value(source, next) {
                    Ok(true) => {
                        self.index[source] = next;
                        break;
                    },
                    Ok(false) => self.index[source] = 0,
                    Err(error) => {
                        self.finished = true;
                        return Some(Err(error));
                    },
                }
            }
        }
        let mut children = Vec::with_capacity(arity);
        children.push(self.op_value_types[self.index[0]].as_atom().clone());
        for source in 1..arity {
            children.push(self.arg_types[source - 1][self.index[source]].as_atom().clone());
        }
        Some(Ok(Atom::expr(children)))
    }

    fn finish(mut self) -> Result<ExprTypeInfo, Vec<AtomType>> {
        let mut errors = vec![];
        for source in 0..self.arity() {
            while let Some(typ) = self.next_value(source) {
                match typ {
                    Ok(typ) if source == 0 => self.op_value_types.push(typ),
                    Ok(typ) => self.arg_types[source - 1].push(typ),
                    Err(error) => errors.push(error),
                }
            }
        }
        if errors.is_empty() {
            Ok(ExprTypeInfo {
                op_func_types: self.op_func_types,
                arg_types: self.arg_types,
            })
        } else {
            Err(errors)
        }
    }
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

enum ExpressionTypeStage<'a> {
    Tuples,
    Declared(TypeClosure<'a>),
    Reseeded(TypeClosure<'a>),
    Applications(std::vec::IntoIter<AtomType>),
    Done,
}

/// Incremental expression type enumeration. Tuple combinations and the first
/// declared closure precede a second closure over all those types, exactly as in
/// the original eager implementation. The second closure's seed prefix is not
/// yielded twice. Application types come last.
struct ExpressionTypes<'a> {
    space: &'a DynSpace,
    atom: Atom,
    expr: ExpressionAtom,
    type_info: Option<ExprTypeInfoBuilder<'a>>,
    prefix: Vec<Atom>,
    stage: ExpressionTypeStage<'a>,
    yielded_any: bool,
    undefined_if_empty: bool,
}

impl<'a> ExpressionTypes<'a> {
    fn new(space: &'a DynSpace, atom: &Atom, expr: &ExpressionAtom, undefined_if_empty: bool) -> Self {
        Self {
            space,
            atom: atom.clone(),
            expr: expr.clone(),
            type_info: Some(ExprTypeInfoBuilder::new(space, expr)),
            prefix: vec![],
            stage: ExpressionTypeStage::Tuples,
            yielded_any: false,
            undefined_if_empty,
        }
    }

    fn terminal(&mut self, typ: AtomType) -> AtomType {
        self.stage = ExpressionTypeStage::Done;
        self.yielded_any = true;
        typ
    }

    fn search_limit(&mut self, depth: usize) -> AtomType {
        let atom = self.atom.clone();
        self.terminal(AtomType::search_limit(&atom, depth))
    }
}

impl Iterator for ExpressionTypes<'_> {
    type Item = AtomType;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            let stage = std::mem::replace(&mut self.stage, ExpressionTypeStage::Done);
            match stage {
                ExpressionTypeStage::Tuples => {
                    match self.type_info.as_mut().expect("expression type info").next_tuple() {
                        Some(Ok(typ)) => {
                            self.prefix.push(typ.clone());
                            self.stage = ExpressionTypeStage::Tuples;
                            self.yielded_any = true;
                            return Some(AtomType::value(typ));
                        },
                        Some(Err(error)) => return Some(self.terminal(error)),
                        None => {
                            let seeds = query_types_direct(self.space, &self.atom);
                            self.stage = ExpressionTypeStage::Declared(TypeClosure::new(self.space, seeds));
                        },
                    }
                },
                ExpressionTypeStage::Declared(mut closure) => {
                    match closure.next() {
                        Some(Ok(typ)) => {
                            self.stage = ExpressionTypeStage::Declared(closure);
                            self.yielded_any = true;
                            return Some(AtomType::value(typ));
                        },
                        Some(Err(depth)) => return Some(self.search_limit(depth)),
                        None => {
                            let mut seeds = std::mem::take(&mut self.prefix);
                            seeds.extend(closure.types);
                            let seed_count = seeds.len();
                            let mut reseeded = TypeClosure::new(self.space, seeds);
                            reseeded.yielded = seed_count;
                            self.stage = ExpressionTypeStage::Reseeded(reseeded);
                        },
                    }
                },
                ExpressionTypeStage::Reseeded(mut closure) => {
                    match closure.next() {
                        Some(Ok(typ)) => {
                            self.stage = ExpressionTypeStage::Reseeded(closure);
                            self.yielded_any = true;
                            return Some(AtomType::value(typ));
                        },
                        Some(Err(depth)) => return Some(self.search_limit(depth)),
                        None => {
                            let type_info = self.type_info.take().expect("expression type info");
                            match type_info.finish() {
                                Ok(type_info) => {
                                    let applications = get_application_types(self.space, &self.atom, &self.expr, type_info);
                                    self.stage = ExpressionTypeStage::Applications(applications.into_iter());
                                },
                                Err(errors) => {
                                    self.stage = ExpressionTypeStage::Applications(errors.into_iter());
                                },
                            }
                        },
                    }
                },
                ExpressionTypeStage::Applications(mut types) => {
                    if let Some(typ) = types.next() {
                        self.stage = ExpressionTypeStage::Applications(types);
                        self.yielded_any = true;
                        return Some(typ);
                    }
                    self.stage = ExpressionTypeStage::Done;
                },
                ExpressionTypeStage::Done => {
                    if self.undefined_if_empty && !self.yielded_any {
                        self.yielded_any = true;
                        return Some(AtomType::undefined());
                    }
                    return None;
                },
            }
        }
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
    // A type matches an identical type, even one containing a grounded atom
    // whose custom matching refuses itself, such as an empty space.
    if left == right {
        return Box::new(std::iter::once(matcher::Bindings::new()));
    }
    if !has_undefined_type(left) && !has_undefined_type(right) {
        return matcher::match_atoms(left, right);
    }
    // Each %Undefined% inside a type is an unknown type: it becomes a fresh
    // variable which matches any type without binding the other side to a
    // wildcard. Keep bindings of the types' own variables and the dependencies
    // needed to preserve their sharing; omit unrelated fresh variables.
    let vars: HashSet<VariableAtom> = left.iter().filter_type::<&VariableAtom>()
        .chain(right.iter().filter_type::<&VariableAtom>()).cloned().collect();
    let left = replace_undefined_types(left);
    let right = replace_undefined_types(right);
    Box::new(matcher::match_atoms(&left, &right)
        .map(move |bindings| bindings.narrow_vars(&vars)))
}

fn has_undefined_type(atom: &Atom) -> bool {
    atom.iter().any(|atom| *atom == ATOM_TYPE_UNDEFINED)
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

/// A parameter of type `Atom` or `%Undefined%` accepts any argument, and an
/// argument of type `Atom` fits a parameter type which is known: not a
/// variable, which takes Atom as its value by matching, not a narrower
/// meta-type, whose kind the argument's type does not tell, and not a call
/// which waits for a variable before it can compute.
fn accepts_any_argument(space: &DynSpace, actual: &Atom, formal: &Atom) -> bool {
    *formal == ATOM_TYPE_UNDEFINED || *formal == ATOM_TYPE_ATOM
        || (*actual == ATOM_TYPE_ATOM && !matches!(formal, Atom::Variable(_))
            && ![ATOM_TYPE_SYMBOL, ATOM_TYPE_VARIABLE, ATOM_TYPE_EXPRESSION, ATOM_TYPE_GROUNDED].contains(formal)
            && !open_call(space, formal))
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
    // A type variable which has a value stands for it: each type is compared
    // with that value, which the variable keeps.
    let left = resolve_type(left, bindings);
    let right = resolve_type(right, bindings);
    let (left, right) = (left.as_ref(), right.as_ref());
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
    // A check's own rule applies to types which do not match: to them as
    // written when they cannot compute, and otherwise to their normal forms.
    // Inside a conversion, types are not normalized, so a call which may
    // compute has no known form there.
    let accepted = |left: &Atom, right: &Atom| accepts(left, right)
        .then(|| Box::new(std::iter::once(bindings.clone())) as MatchResultIter);
    if CONVERTING.with(Cell::get)
        || (!matches!(left, Atom::Expression(_) | Atom::Variable(_))
            && !matches!(right, Atom::Expression(_) | Atom::Variable(_))) {
        return if accepts(left, right) && !may_compute(space, left) && !may_compute(space, right) {
            Some(Box::new(std::iter::once(bindings.clone())))
        } else {
            None
        };
    }
    let left_normal = reduce_type(space, &apply_bindings_to_atom_move(left.clone(), bindings));
    let right_normal = reduce_type(space, &apply_bindings_to_atom_move(right.clone(), bindings));
    if *left == left_normal && *right == right_normal {
        accepted(left, right)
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
    // Unresolved variables remain ordinary variables in inferred types and
    // diagnostics. Replacing them by independent %Undefined% occurrences
    // would erase equalities, and recognizing them by name could alter a
    // caller's own variables. Fresh identity, not spelling, ensures hygiene.
    let mut atom = atom.clone();
    atom.iter_mut().filter(|atom| **atom == ATOM_TYPE_UNDEFINED)
        .for_each(|atom| *atom = Atom::Variable(VariableAtom::new("unknown-type").make_unique()));
    atom
}

/// Checks if passed `atom` has the given `typ` in context of the given `space`.
/// This function can be used for a simple type check when there is no need
/// to know type parameters. It returns `false` when no match was established,
/// including an unfinished bounded search; use [`try_check_type`] to distinguish
/// that case from a completed negative result.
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
    try_check_type(space, atom, typ).unwrap_or(false)
}

/// Check a type without conflating exhausted search with a negative result.
/// The boolean `check_type` wrapper reports whether a type was established;
/// use this function when an indeterminate result needs to be distinguished.
pub fn try_check_type(space: &DynSpace, atom: &Atom, typ: &Atom) -> Result<bool, Atom> {
    if check_meta_type(atom, typ) { return Ok(true); }
    for actual in iter_atom_types(space, atom) {
        if actual.is_search_limit() { return Err(actual.into_error_unchecked()); }
        if actual.is_valid() && match_types_with_conversion(
            space, &make_variables_unique(actual.into_atom()), typ, &Bindings::new(), match_reducted_types,
            &|_, typ| check_meta_type(atom, typ)
        ).is_some() {
            return Ok(true);
        }
    }
    Ok(false)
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
/// check if function arguments have correct types. It returns `false` when
/// validity was not established, including an unfinished bounded search; use
/// [`try_validate_atom`] to distinguish that case from a completed rejection.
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
    try_validate_atom(space, atom).unwrap_or(false)
}

/// Validate without treating an unfinished search as a refutation.
pub fn try_validate_atom(space: &DynSpace, atom: &Atom) -> Result<bool, Atom> {
    let types = get_atom_types_internal(space, atom);
    if let Some(error) = types.iter().find(|typ| typ.is_search_limit()) {
        return Err(error.get_error().unwrap().clone());
    }
    Ok(types.iter().all(AtomType::is_valid))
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
        let wide_result = atom("(Vec (/ -9223372036854775808 -1))");
        assert_eq!(reduce_type(&space, &wide_result), atom("(Vec 9223372036854775808)"));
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
    fn unbound_supertype_variable_is_not_reexpanded_by_its_fresh_name() {
        let space = metta_space("(: a A) (:< A $z)");
        let types = get_atom_types(&space, &sym!("a"));
        assert_eq!(types.len(), 2);
        assert!(types.contains(&AtomType::value(sym!("A"))));
        assert!(types.iter().any(|typ| matches!(typ.as_atom(), Atom::Variable(_))));
        assert!(check_type(&space, &sym!("a"), &sym!("B")));
    }

    #[test]
    fn supertype_search_keeps_order_and_multiplicity_of_the_eager_search() {
        // D is found twice by the same round, once through B and once through C
        let space = metta_space("(: a A) (:< A B) (:< A C) (:< B D) (:< C D) (:< D A)");
        assert_eq!(get_atom_types(&space, &sym!("a")),
            vec![typ!(A), typ!(B), typ!(C), typ!(D), typ!(D)]);
        let space = metta_space("(: a A) (:< A C) (:< A B) (:< C D) (:< B D)");
        assert_eq!(get_atom_types(&space, &sym!("a")),
            vec![typ!(A), typ!(C), typ!(B), typ!(D), typ!(D)]);
        // Types which differ only by names of variables are kept when they are not
        // derived from one another
        let space = metta_space("(: a A) (:< A (Pair $x $x)) (:< A (Pair $x $y))");
        assert_eq!(get_atom_types(&space, &sym!("a")).len(), 3);
        let space = metta_space("(: a A) (:< A (Box $y)) (:< A B) (:< B (Box $z))");
        assert_eq!(get_atom_types(&space, &sym!("a")).len(), 4);
    }

    #[test]
    fn long_subtype_chain_is_enumerated_without_a_limit() {
        let mut program = String::from("(: a T0)");
        for i in 0..300 {
            program.push_str(&format!(" (:< T{} T{})", i, i + 1));
        }
        let space = metta_space(&program);
        assert_eq!(get_atom_types(&space, &sym!("a")).len(), 301);
        assert!(check_type(&space, &sym!("a"), &sym!("T300")));
        assert_eq!(get_atom_types_with_limit(&space, &sym!("a"), 64), vec![AtomType::search_limit(&sym!("a"), 64)]);
    }

    #[test]
    fn incomplete_type_closure_is_not_a_partial_answer() {
        let space = metta_space("(: a (F x)) (:< (F $x) (F (F $x)))");
        let types = get_atom_types_with_limit(&space, &sym!("a"), 3);
        assert_eq!(types, vec![AtomType::search_limit(&sym!("a"), 3)]);
        let _scope = scoped_type_search_depth(3);
        assert_eq!(try_check_type(&space, &sym!("a"), &expr!("F" ("F" "x"))), Ok(true));
        assert!(is_type_search_limit_error(&try_check_type(&space, &sym!("a"), &sym!("Unreachable")).unwrap_err()));
    }

    #[test]
    fn expression_type_search_is_lazy_without_changing_finite_results() {
        let space = metta_space("(: (p) (F x)) (:< (F $x) (F (F $x)))");
        let atom = metta!((p));
        assert_eq!(try_check_type(&space, &atom, &expr!("F" ("F" "x"))), Ok(true));
        {
            let _scope = scoped_type_search_depth(3);
            assert!(is_type_search_limit_error(
                &try_check_type(&space, &atom, &sym!("Unreachable")).unwrap_err()
            ));
        }

        let space = metta_space("(: g (F x)) (:< (F $x) (F (F $x)))");
        assert_eq!(try_check_type(&space, &metta!((g)), &metta!(((F (F x))))), Ok(true));

        let space = metta_space("(: (p) A) (:< A $z)");
        let types = get_atom_types(&space, &metta!((p)));
        assert_eq!(types.len(), 3);
        assert_eq!(types[0], typ!(A));
        assert!(types[1..].iter().all(|typ| matches!(typ.as_atom(), Atom::Variable(_))));
        assert_ne!(types[1], types[2]);

        let space = metta_space("(: (d) A) (:< A B) (:< A C) (:< B D) (:< C D) (:< D A)");
        assert_eq!(get_atom_types(&space, &metta!((d))),
            vec![typ!(A), typ!(B), typ!(C), typ!(D), typ!(D)]);
    }

    #[test]
    fn depth_limit_distinguishes_completion_from_frontier_exhaustion() {
        let space = metta_space("(: a A) (:< A B) (:< A C) (:< B D) (:< C D) (:< D A)");
        assert_eq!(get_atom_types_with_limit(&space, &sym!("a"), 1), vec![AtomType::search_limit(&sym!("a"), 1)]);
        assert_eq_no_order!(get_atom_types_with_limit(&space, &sym!("a"), 2),
            vec![typ!(A), typ!(B), typ!(C), typ!(D), typ!(D)]);
        let reordered = metta_space("(: a A) (:< D A) (:< C D) (:< B D) (:< A C) (:< A B)");
        assert_eq!(get_atom_types_with_limit(&reordered, &sym!("a"), 1), vec![AtomType::search_limit(&sym!("a"), 1)]);
        assert_eq_no_order!(get_atom_types_with_limit(&reordered, &sym!("a"), 2),
            vec![typ!(A), typ!(B), typ!(C), typ!(D), typ!(D)]);
        assert_eq!(get_atom_types_with_limit(&metta_space("(: a A) (:< A A)"), &sym!("a"), 0), vec![typ!(A)]);
    }

    #[test]
    fn nested_type_search_scope_restores_outer_policy() {
        let before = type_search_depth();
        let outer = scoped_type_search_depth(7);
        assert_eq!(type_search_depth(), 7);
        {
            let _inner = scoped_type_search_depth(2);
            assert_eq!(type_search_depth(), 2);
        }
        assert_eq!(type_search_depth(), 7);
        drop(outer);
        assert_eq!(type_search_depth(), before);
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
    fn bad_argument_type_applies_previous_parameter_bindings() {
        let space = metta_space("
            (: same (-> $t $t Bool))
            (: Cons (-> $a (List $a) (List $a)))
            (: SL (List String))
        ");
        for (call, expected_error) in [
            ("(same 1 True)", "(Error (same 1 True) (BadArgType 2 Number Bool))"),
            ("(Cons 2 SL)", "(Error (Cons 2 SL) (BadArgType 2 (List Number) (List String)))"),
        ] {
            let errors: Vec<_> = get_atom_types(&space, &atom(call)).into_iter()
                .map(AtomType::into_atom_or_error).collect();
            assert_eq!(errors, vec![Err(atom(expected_error))]);
        }
        assert_eq!(get_atom_types(&space, &atom("(same 1 2)")), vec![typ_app!(Bool)]);
    }

    #[test]
    fn get_atom_types_badly_typed_argument_does_not_match_type_variable() {
        let space = metta_space("
            (: a (-> C D))
            (: b B)
            (: f (-> $t E))
            (: g (-> %Undefined% E))
            (: h (-> Atom E))
            (: expr (-> Expression E))
            (: sym (-> Symbol E))
            (: higher (-> (-> C D) E))
            (: u U)
        ");
        let inner_error = typ_err!((-> C D), (Error (a b) (BadArgType 1 C B)));
        // a badly typed argument is not an argument of unknown type
        assert_eq!(get_atom_types(&space, &atom("(f (a b))")), vec![inner_error.clone()]);
        assert_eq!(get_atom_types(&space, &atom("(f (f (a b)))")), vec![inner_error.clone()]);
        assert!(!validate_atom(&space, &atom("(f (a b))")));
        assert!(!check_type(&space, &atom("(f (a b))"), &atom("E")));
        // a concrete arrow must not match the failing function's type either
        assert_eq!(get_atom_types(&space, &atom("(higher (a b))")), vec![inner_error.clone()]);
        assert_eq!(get_atom_types(&space, &atom("(higher a)")), vec![typ_app!(E)]);
        // a parameter of type %Undefined% is not checked
        assert_eq!(get_atom_types(&space, &atom("(g (a b))")), vec![typ_app!(E)]);
        // matching meta-types take the argument without evaluating it
        assert_eq!(get_atom_types(&space, &atom("(h (a b))")), vec![typ_app!(E)]);
        assert_eq!(get_atom_types(&space, &atom("(expr (a b))")), vec![typ_app!(E)]);
        assert_eq!(get_atom_types(&space, &atom("(sym (a b))")), vec![inner_error]);
        // arguments without type information still match
        assert_eq!(get_atom_types(&space, &atom("(f c)")), vec![typ_app!(E)]);
        assert_eq!(get_atom_types(&space, &atom("(f $x)")), vec![typ_app!(E)]);
        assert_eq!(get_atom_types(&space, &atom("(f u)")), vec![typ_app!(E)]);
    }

    #[test]
    fn get_atom_types_mixed_argument_types_use_only_valid_alternatives() {
        let space = metta_space("
            (: a (-> B C))
            (: a (-> D E))
            (: a (-> B F))
            (: b B)
            (: id (-> $t $t))
            (: f (-> $t R))
            (: higher (-> (-> D E) R))
            (: same (-> $t $t $t))
            (: c C)
        ");
        assert_eq_no_order!(get_atom_types(&space, &atom("(a b)")), vec![
            typ_app!(C), typ_app!(F),
            typ_err!((-> D E), (Error (a b) (BadArgType 1 D B))),
        ]);
        assert_eq_no_order!(get_atom_types(&space, &atom("(id (a b))")),
            vec![typ_app!(C), typ_app!(F)]);
        // distinct valid alternatives retain their multiplicity
        assert_eq!(get_atom_types(&space, &atom("(f (a b))")),
            vec![typ_app!(R), typ_app!(R)]);
        assert_eq_no_order!(get_atom_types(&space, &atom("(higher (a b))")), vec![
            typ_err!((-> (-> D E) R), (Error (higher (a b)) (BadArgType 1 (-> D E) C))),
            typ_err!((-> (-> D E) R), (Error (higher (a b)) (BadArgType 1 (-> D E) F))),
        ]);
        // bindings from earlier or later arguments still constrain the choice
        assert_eq!(get_atom_types(&space, &atom("(same c (a b))")), vec![typ_app!(C)]);
        let types = get_atom_types(&space, &atom("(same (a b) c)"));
        assert_eq!(types.into_iter().filter(AtomType::is_valid).collect::<Vec<_>>(),
            vec![typ_app!(C)]);
    }

    #[test]
    fn get_atom_types_function_call_argument_of_type_atom() {
        // An argument of type Atom fits a parameter type which is known, but
        // not a narrower meta-type, as when the call is interpreted. A
        // parameter type which is a variable takes Atom as its value.
        let space = metta_space("
            (: a Atom)
            (: f (-> Number R))
            (: Box (-> Type Type))
            (: box-number (Box Number))
            (: g (-> (Box $t) $t R))
            (: id (-> $t $t))
            (: wrap (-> $t (Box $t)))
            (: gnd (-> Grounded R))
        ");
        assert_eq!(get_atom_types(&space, &atom("(f a)")), vec![typ_app!(R)]);
        assert_eq!(get_atom_types(&space, &atom("(g box-number a)")), vec![typ_app!(R)]);
        assert_eq!(get_atom_types(&space, &atom("(wrap a)")), vec![typ_app!((Box Atom))]);
        assert!(get_atom_types(&space, &atom("(gnd (id a))")).iter().all(AtomType::is_error));
    }

    #[test]
    fn get_atom_types_atom_argument_and_computed_types() {
        // A type which computes is judged by its normal form: an argument of
        // type Atom does not fit a parameter type which computes to Grounded,
        // an argument whose type computes to Atom fits Number, and a
        // parameter type which waits for a variable is decided once it is set.
        // A parameter type which cannot compute is known with its variables.
        let space = metta_space("
            (: DynG (-> Type))
            (= (DynG) Grounded)
            (: DynA (-> Type))
            (= (DynA) Atom)
            (= (Id $x) $x)
            (: a Atom)
            (: b (DynA))
            (: Box (-> Type Type))
            (: box-gnd (Box Grounded))
            (: computed (-> (DynG) R))
            (: num (-> Number R))
            (: f (-> (Id $t) (Box $t) R))
            (: List (-> Type Type))
            (: lst-of (-> (List $t) (Box $t)))
            (: g (-> (DynG) R))
            (= (g $x) r)
            (: To-A (-> R Type))
            (= (To-A $x) A)
            (: item (To-A (g a)))
            (: take (-> A R))
            (: DynT (-> Type Type))
            (= (DynT A) Grounded)
            (: g-stuck (-> (DynT B) R))
            (= (g-stuck $x) r)
            (: item-stuck (To-A (g-stuck a)))
        ");
        let refused = |text: &str| {
            let types = get_atom_types(&space, &atom(text));
            !types.is_empty() && types.iter().all(AtomType::is_error)
        };
        assert!(refused("(computed a)"));
        assert_eq!(get_atom_types(&space, &atom("(num b)")), vec![typ_app!(R)]);
        assert!(refused("(f a box-gnd)"));
        // Types are not normalized inside a conversion, so there (DynG) is not
        // known: (g a) is refused while the type of item is computed too.
        assert!(refused("(g a)"));
        assert!(refused("(take item)"));
        // A call to which no equation applies, such as (DynT B), is known
        // there as anywhere.
        assert_eq!(get_atom_types(&space, &atom("(g-stuck a)")), vec![typ_app!(R)]);
        assert_eq!(get_atom_types(&space, &atom("(take item-stuck)")), vec![typ_app!(R)]);
        let boxed = get_atom_types(&space, &atom("(lst-of a)"));
        assert!(matches!(boxed.as_slice(), [typ] if typ.is_valid()
            && matches!(typ.as_atom(), Atom::Expression(e) if e.children()[0] == sym!("Box") && matches!(e.children()[1], Atom::Variable(_)))),
            "{:?}", boxed);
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
    fn match_reducted_types_undefined_inside_type() {
        let matched: Vec<Bindings> = match_reducted_types(&atom("(List %Undefined%)"), &atom("(List A)")).collect();
        assert_eq!(matched, vec![Bindings::new()]);
        let matched: Vec<Bindings> = match_reducted_types(&atom("(-> %Undefined% %Undefined%)"), &atom("(-> A B)")).collect();
        assert_eq!(matched, vec![Bindings::new()]);
        let matched: Vec<Bindings> = match_reducted_types(&atom("(-> Atom Atom)"), &atom("(-> A A)")).collect();
        assert_eq!(matched, vec![]);
        let matched: Vec<Bindings> = match_reducted_types(&atom("(Pair %Undefined% %Undefined%)"), &atom("(Pair A B)")).collect();
        assert_eq!(matched, vec![Bindings::new()]);
    }

    #[test]
    fn match_reducted_types_undefined_does_not_bind_variable() {
        let matched: Vec<Bindings> = match_reducted_types(&atom("(Pair %Undefined% A)"), &atom("(Pair $a $a)")).collect();
        assert_eq!(matched, vec![bind!{ a: expr!("A") }]);
        let matched: Vec<Bindings> = match_reducted_types(&atom("(Pair A %Undefined%)"), &atom("(Pair $a $a)")).collect();
        assert_eq!(matched, vec![bind!{ a: expr!("A") }]);
    }

    #[test]
    fn undefined_inside_argument_type_is_independent_of_order() {
        let space = metta_space("
            (: Pair (-> Type Type Type))
            (: pu (Pair %Undefined% N))
            (: up (Pair N %Undefined%))
            (: n N)
            (: s S)
            (: same (-> (Pair $a $a) $a R))
            (: first (-> (Pair $a $a) $a))
        ");
        assert!(validate_atom(&space, &atom("(same pu n)")));
        assert!(validate_atom(&space, &atom("(same up n)")));
        assert!(!validate_atom(&space, &atom("(same pu s)")));
        assert!(!validate_atom(&space, &atom("(same up s)")));
        assert_eq!(get_atom_types(&space, &atom("(first pu)")), vec![AtomType::application(atom("N"))]);
        assert_eq!(get_atom_types(&space, &atom("(first up)")), vec![AtomType::application(atom("N"))]);
    }

    #[test]
    fn unresolved_undefined_inside_type_is_a_type_variable() {
        let space = metta_space("
            (: List (-> Type Type))
            (: x (List %Undefined%))
            (: id (-> $a $a))
        ");
        let types = get_atom_types(&space, &atom("(id x)"));
        assert_eq!(types.len(), 1);
        assert!(atoms_are_equivalent(types[0].as_atom(), &atom("(List $element)")));
    }

    #[test]
    fn unresolved_unknown_keeps_sharing_in_result_types() {
        let space = metta_space("
            (: x (List %Undefined%))
            (: dup (-> $a (Pair $a $a)))
        ");
        let types = get_atom_types(&space, &atom("(dup x)"));
        assert_eq!(types.len(), 1);
        assert!(match_reducted_types(types[0].as_atom(),
            &atom("(Pair (List Number) (List String))")).next().is_none());
        assert!(match_reducted_types(types[0].as_atom(),
            &atom("(Pair (List Number) (List Number))")).next().is_some());
    }

    #[test]
    fn user_undefined_named_variable_is_not_rewritten() {
        let space = metta_space("(: named (-> Number (List $%Undefined%)))");
        let types = get_atom_types(&space, &atom("(named 1)"));
        let expected = atom("(List $user)");
        assert!(atoms_are_equivalent(types[0].as_atom(), &expected));
    }

    #[test]
    fn tuple_with_undefined_member() {
        let space = metta_space("(: F %Undefined%)");
        assert_eq!(get_atom_types_internal(&space, &atom("(F arg)")), vec![]);

        let gnd = GroundedAtomWithParameterizedType(ATOM_TYPE_UNDEFINED);
        assert_eq!(get_atom_types_internal(&space, &expr!({gnd} "a")), vec![]);
    }

}
