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
//!
//! Types are dependent; `docs/metta.md` states the rules under "Typing":
//! - An argument position `(: $x T)` names what the function receives, so
//!   `(: Refl (-> (: $x $a) (Equal $x $x)))` gives `(Refl 42)` the type
//!   `(Equal 42 42)` (see [split_binder] and [received_argument]).
//! - Types are equal up to evaluation with their variables held, where an
//!   evaluation counts when its results are all one atom:
//!   `(Vec $t (+ 1 1))` matches `(Vec $t 2)` (see `match_types_with_conversion`).
//! - A variable has one type wherever it occurs in an atom, tuples included
//!   (see [variable_type]), and a declared row types an expression only when
//!   the expression is an instance of the row's subject. A variable head is
//!   also read as an application of the function it may be bound to.
//! - An equation `(= pattern body)` is typed when the body has the pattern's
//!   type with the pattern's variables held fixed, and `let` is typed as the
//!   application of a function `(-> (: $x A) T)` to its value.
//! - While the interpreter checks the atoms it passes and returns, a free
//!   variable is an unknown atom without a type (see `ValueTyping`), as it is
//!   without dependent types.

use super::*;
use hyperon_atom::matcher::{Bindings, BindingsSet, MatchResultIter, apply_bindings_to_atom_move, atoms_are_equivalent};
use hyperon_space::{DynSpace, index::PrefixKey};

use std::borrow::Cow;
use std::cell::{Cell, RefCell};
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

fn query_super_types(space: &DynSpace, sub_type: &Atom, context: Option<&TypingContext>) -> Vec<Atom> {
    // TODO: query should check that sub type is a type and not another typed symbol
    let var_x = VariableAtom::new("X").make_unique();
    let super_types = space.borrow().query(&isa_query(&sub_type, &Atom::Variable(var_x.clone())));
    let atom_x = Atom::Variable(var_x);
    super_types.into_iter()
        .filter(|bindings| context.map_or(true, |context| context.permits_tuple_heads(space, bindings)))
        .map(|bindings| apply_bindings_to_atom_move(atom_x.clone(), &bindings))
        .collect()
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
    /// Contexts of seed types that were derived as open tuples.
    tuple_contexts: Vec<(usize, TypingContext)>,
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
        Self { space, types, parents, tuple_contexts: vec![], yielded: 0, round_start: 0, depth: 0,
            limit: type_search_depth(), finished: false }
    }

    fn tuple_context(&self, mut index: usize) -> Option<&TypingContext> {
        if self.tuple_contexts.is_empty() { return None; }
        while let Some(parent) = self.parents[index] {
            index = parent;
        }
        self.tuple_contexts.binary_search_by_key(&index, |(seed, _)| *seed).ok()
            .map(|index| &self.tuple_contexts[index].1)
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
                for super_type in query_super_types(self.space, &self.types[index], self.tuple_context(index)) {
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

/// The type variable standing for the type of the term variable `var`. Every
/// occurrence of `var` in a typed atom has this one type, so an atom is typed
/// only if its variables' uses agree: `(= (f $x) $x)` with `(: f (-> A B))`
/// gives `$x` the type `A` on the left and needs `B` on the right.
pub fn variable_type(var: &VariableAtom) -> VariableAtom {
    let name = var.name();
    let (base, id) = match name.split_once('#') {
        Some((base, id)) => (base.to_string(), id.parse().unwrap_or(0)),
        None => (name, 0),
    };
    VariableAtom::new_id(format!("{}:type", base), id)
}

/// Splits an argument position of a function type into its binder and its
/// type. A dependent position `(: $x T)` names the argument: `$x` stands for
/// the argument itself in the positions after it and in the result type, so
/// `(-> (: $x T) (P $x))` is the dependent function type `Π (x : T). P x`.
pub fn split_binder(arg_type: &Atom) -> (Option<&VariableAtom>, &Atom) {
    if let Atom::Expression(expr) = arg_type {
        if let [colon, Atom::Variable(binder), typ] = expr.children() {
            if *colon == HAS_TYPE_SYMBOL {
                return (Some(binder), typ);
            }
        }
    }
    (None, arg_type)
}

fn contains_binder(atom: &Atom) -> bool {
    matches!(atom, Atom::Expression(expr)
        if split_binder(atom).0.is_some() || expr.children().iter().any(contains_binder))
}

/// Check and freshen the binders of a type. A domain sees the outer scope and
/// earlier binders of its telescope. A name belonging to a later binder is
/// not an implicit type parameter in that domain.
fn scope_type(typ: Atom) -> Result<Atom, (Atom, Atom)> {
    if !contains_binder(&typ) {
        return Ok(typ);
    }

    fn scope<'a>(atom: &'a Atom, bound: &mut Vec<(&'a VariableAtom, VariableAtom)>,
            pending: &mut Vec<&'a VariableAtom>) -> Result<Atom, Atom> {
        match atom {
            Atom::Variable(var) => {
                if let Some((_, fresh)) = bound.iter().rev().find(|(name, _)| *name == var) {
                    Ok(Atom::Variable(fresh.clone()))
                } else if pending.contains(&var) {
                    Err(Atom::expr([sym!("InvalidDependentScope"), atom.clone()]))
                } else {
                    Ok(atom.clone())
                }
            },
            Atom::Expression(expr) if is_func(atom) => {
                let [arrow, domains @ .., result] = expr.children() else { unreachable!() };
                let (bound_start, pending_start) = (bound.len(), pending.len());
                pending.extend(domains.iter().filter_map(|domain| split_binder(domain).0));
                let mut children = Vec::with_capacity(expr.children().len());
                children.push(arrow.clone());
                for formal in domains {
                    let (binder, domain) = split_binder(formal);
                    let domain = scope(domain, bound, pending)?;
                    children.push(match binder {
                        Some(binder) => {
                            let fresh = binder.clone().make_unique();
                            bound.push((binder, fresh.clone()));
                            Atom::expr([HAS_TYPE_SYMBOL, Atom::Variable(fresh), domain])
                        },
                        None => domain,
                    });
                }
                children.push(scope(result, bound, pending)?);
                bound.truncate(bound_start);
                pending.truncate(pending_start);
                Ok(Atom::expr(children))
            },
            Atom::Expression(expr) => expr.children().iter()
                .map(|part| scope(part, bound, pending)).collect::<Result<Vec<_>, _>>().map(Atom::expr),
            _ => Ok(atom.clone()),
        }
    }

    scope(&typ, &mut Vec::new(), &mut Vec::new())
        .map_err(|reason| (typ, reason))
}

pub(crate) fn declaration_scope_error(atom: &Atom) -> Option<Atom> {
    if let Atom::Expression(expr) = atom {
        if let [tag, _, typ] = expr.children() {
            if *tag == HAS_TYPE_SYMBOL {
                return scope_type(typ.clone()).err()
                    .map(|(typ, reason)| Atom::expr([ERROR_SYMBOL, typ, reason]));
            }
        }
    }
    None
}

fn check_arg_types(space: &DynSpace, args: &[Atom], actual: &[Vec<AtomType>], meta: &[Vec<Atom>], types: &mut Vec<AtomType>, expected: &[Atom], ret_typ: &Atom, atom: &Atom, fn_type_atom: &Atom, typed_vars: &[VariableAtom], context: TypingContext) -> () {
    if actual.len() != expected.len() {
        types.push(AtomType::error(fn_type_atom.clone(), Atom::expr([ERROR_SYMBOL, atom.clone(), INCORRECT_NUMBER_OF_ARGUMENTS_SYMBOL])));
    } else {
        check_arg_types_internal(space, args, actual, meta, expected, context, Vec::new(), types, fn_type_atom, atom, ret_typ, actual.len(), typed_vars);
    }
}

/// How a dependent position's binder names what the function receives,
/// which the interpreter keeps when it evaluates the arguments.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Naming {
    /// A value the checker knows: the argument must evaluate to it.
    Value,
    /// An unknown value: the value the argument evaluates to becomes it.
    Unknown,
    /// The argument as the function receives it: nothing is left to check.
    Written,
    /// A neutral term, which conversion takes to its value, for the check
    /// only: when the call runs, the later types take the value received in
    /// its place, and the result type must convert at the value as at it.
    Neutral,
}

/// What a dependent position's binder names: what the function receives,
/// with how it names it. The checker and the interpreter, which checks a
/// call before it evaluates the arguments, both bind the binder to it. A
/// position whose domain is written `Atom` or `Expression` holds the
/// argument, and the binder names it as written. Every other position
/// receives the argument's value. A closed argument which computes nothing
/// is its own value, and the value of another closed argument is what
/// evaluating it at the type its position demands, as the call will, gives:
/// results which are all one atom without variables. A variable may stand
/// for syntax which computes once it has a value, so where a later type
/// reads the binder's syntax, an argument with variables has an unknown
/// value. Elsewhere it is named as written, a neutral term which conversion
/// takes to its value, where conversion evaluates it as the call does. A
/// variable of a pattern being typed, or one which an equation's pattern or
/// a let's value gives a type other than `Atom` or `Expression`, stands for
/// a value as the checker types it, and so does an argument over such
/// variables which computes nothing. An expression whose evaluation does
/// not depend on its demand qualifies (see [demand_free]), and so does any
/// other variable which every later type mentions where its parameter's
/// type is the position's domain (see [demand_agrees]). Otherwise the
/// binder names an unknown value of the position's type (see
/// [ReceivedValue]). `bindings` are those of the argument's typing, and
/// apply to the argument too.
pub(crate) fn received_argument<'a>(space: &DynSpace, arg: &Atom, domain: &Atom, binder: &VariableAtom,
        later: impl Iterator<Item = &'a Atom>, bindings: &Bindings) -> (Atom, Naming) {
    let arg = apply_bindings_to_atom_move(arg.clone(), bindings);
    if *domain == ATOM_TYPE_ATOM || *domain == ATOM_TYPE_EXPRESSION {
        return (arg, Naming::Written);
    }
    let later: Vec<Cow<Atom>> = later.map(|typ| resolve_type(split_binder(typ).1, bindings))
        .filter(|typ| mentions(typ, binder)).collect();
    let evaluated = match &arg {
        Atom::Expression(expr) => !expr.is_evaluated(),
        Atom::Variable(_) => true,
        _ => false,
    };
    if !evaluated || later.is_empty() {
        return (arg, Naming::Written);
    }
    let unknown = || (Atom::gnd(ReceivedValue::new(arg.clone(), resolve_type(domain, bindings).into_owned())), Naming::Unknown);
    // The demand the call evaluates the argument with: the position's type,
    // where a type variable whose value is a meta-type demands nothing.
    let demand = resolve_type(domain, bindings);
    let demand = if matches!(domain, Atom::Variable(_)) && is_meta_type(&demand) {
        Cow::Owned(ATOM_TYPE_UNDEFINED)
    } else {
        demand
    };
    if has_variable(&arg) {
        if later.iter().any(|typ| reads_syntax(space, typ, binder)) {
            return unknown();
        }
        let value_variable = |var: &VariableAtom| typing_patterns() || given_type(&variable_type(var))
            .is_some_and(|typ| typ != ATOM_TYPE_ATOM && typ != ATOM_TYPE_EXPRESSION);
        let values = arg.iter().filter_type::<&VariableAtom>().all(value_variable);
        let neutral = match &arg {
            Atom::Variable(_) => values || demand_agrees(space, &later, binder, &demand),
            _ => (values && !computes(space, &arg)) || demand_free(space, &arg),
        };
        return if neutral { (arg.clone(), Naming::Neutral) } else { unknown() };
    }
    if !computes(space, &arg) {
        return (arg, Naming::Value);
    }
    if has_variable(&demand) {
        return unknown();
    }
    match evaluate_argument(space, &arg, &demand).filter(|value| !has_variable(value)) {
        Some(value) => (value, Naming::Value),
        None => unknown(),
    }
}

/// Whether conversion evaluates what a dependent position's binder names at
/// the demand the call evaluates the argument at: whether each later type
/// mentions the binder only as an argument of a head with one type, whose
/// parameter there has the position's domain as its type.
fn demand_agrees(space: &DynSpace, later: &[Cow<Atom>], binder: &VariableAtom, domain: &Atom) -> bool {
    fn agrees(space: &DynSpace, typ: &Atom, binder: &VariableAtom, domain: &Atom) -> bool {
        let Atom::Expression(expr) = typ else { return !matches!(typ, Atom::Variable(var) if var == binder) };
        let children = expr.children();
        let Some(head) = children.first() else { return true };
        if mentions(head, binder) {
            return false;
        }
        let mut types = iter_term_types(space, head).map(|typ| head_type(space, typ));
        let fn_type = match (types.next(), types.next()) {
            (Some(typ), None) if typ.is_valid() => Some(typ.into_atom()),
            _ => None,
        };
        children.iter().enumerate().skip(1).all(|(position, child)| match child {
            Atom::Variable(var) if var == binder => matches!(&fn_type, Some(Atom::Expression(fn_type))
                if fn_type.children().len() == children.len() + 1
                    && fn_type.children().first() == Some(&ARROW_SYMBOL)
                    && split_binder(&fn_type.children()[position]).1 == domain),
            _ => agrees(space, child, binder, domain),
        })
    }
    later.iter().all(|typ| agrees(space, typ, binder, domain))
}

/// Whether evaluating an expression gives the same results at every demand:
/// its head has one type, a function type of its arity whose result is a
/// type which neither has variables nor computes, nor is `%Undefined%` or
/// `Expression`, through which the interpreter passes on the caller's
/// demand. Then the demand neither chooses among types nor checks the
/// results, and the demands of the arguments are those of the type.
fn demand_free(space: &DynSpace, expr: &Atom) -> bool {
    let Atom::Expression(call) = expr else { return false };
    let Some(head) = call.children().first() else { return false };
    if !matches!(head, Atom::Symbol(_) | Atom::Grounded(_)) {
        return false;
    }
    let mut types = iter_term_types(space, head).map(|typ| head_type(space, typ));
    match (types.next(), types.next()) {
        (Some(typ), None) => typ.is_valid() && matches!(typ.as_atom(), Atom::Expression(fn_type)
            if fn_type.children().first() == Some(&ARROW_SYMBOL)
                && fn_type.children().len() == call.children().len() + 1
                && fn_type.children().last().is_some_and(|result| {
                    let result = reduce_type(space, result);
                    !has_variable(&result) && result != ATOM_TYPE_UNDEFINED
                        && result != ATOM_TYPE_EXPRESSION && !computes(space, &result)
                })),
        _ => false,
    }
}

fn mentions(atom: &Atom, var: &VariableAtom) -> bool {
    atom.iter().filter_type::<&VariableAtom>().any(|v| v == var)
}

/// Whether evaluating an atom may compute: whether it, or a part of it which
/// its head does not hold, is a call which may compute.
pub(crate) fn computes(space: &DynSpace, atom: &Atom) -> bool {
    if may_compute(space, atom) {
        return true;
    }
    let Atom::Expression(expr) = atom else { return false };
    let children = expr.children();
    let Some(head) = children.first() else { return false };
    // A position is held only where every type of the head holds it.
    let types: Vec<AtomType> = iter_term_types(space, head).map(|typ| head_type(space, typ))
        .filter(AtomType::is_valid).collect();
    let held = |position: usize| !types.is_empty() && types.iter().all(|typ| matches!(typ.as_atom(), Atom::Expression(fn_type)
        if fn_type.children().len() == children.len() + 1
            && fn_type.children().first() == Some(&ARROW_SYMBOL)
            && [ATOM_TYPE_ATOM, ATOM_TYPE_EXPRESSION].contains(split_binder(&fn_type.children()[position]).1)));
    children.iter().enumerate().any(|(position, child)| (position == 0 || !held(position)) && computes(space, child))
}

/// The unknown value of an argument which a dependent position's binder
/// names where the checker cannot know it. It is one atom of the position's
/// type, which no step decides anything about, as a held variable: it is
/// equal only to itself, so a check which reads it holds only where it holds
/// for every value. It shows as `(value-of argument)`. A call whose check
/// met one evaluates with it open (see [open_unknowns]).
#[derive(Clone, Debug)]
pub(crate) struct ReceivedValue {
    id: usize,
    argument: Atom,
    typ: Atom,
}

/// How many unknown values have been made: each one's number.
static UNKNOWNS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// How many unknown values have been made so far.
pub(crate) fn unknowns_made() -> usize {
    UNKNOWNS.load(std::sync::atomic::Ordering::Relaxed)
}

impl ReceivedValue {
    pub(crate) fn new(argument: Atom, typ: Atom) -> Self {
        Self { id: UNKNOWNS.fetch_add(1, std::sync::atomic::Ordering::Relaxed), argument, typ }
    }
}

/// Opens the unknown values which a call's check made, `since` counting
/// those made before it (see [unknowns_made]), in the call's types and
/// bindings once the check has chosen it: each becomes a fresh variable, one
/// for all occurrences of it, which evaluating the call binds to the value
/// it has. The check held for every value of them, so no value contradicts
/// it. An unknown made earlier, such as one in a type which `get-type`
/// returned and the program demands, stays unknown.
pub(crate) fn open_unknowns(mut op_type: Atom, mut ret_type: Atom, mut bindings: Bindings, since: usize) -> (Atom, Atom, Bindings) {
    if unknowns_made() == since {
        return (op_type, ret_type, bindings);
    }
    let made = |part: &Atom| part.as_gnd::<ReceivedValue>().map(|value| value.id).filter(|id| *id >= since);
    let mut opened: Vec<(usize, Atom)> = Vec::new();
    let mut open = |atom: &mut Atom| {
        if !atom.iter().any(|part| made(part).is_some()) {
            return;
        }
        atom.iter_mut().for_each(|part| if let Some(id) = made(part) {
            *part = match opened.iter().find(|(opened, _)| *opened == id) {
                Some((_, var)) => var.clone(),
                None => {
                    let var = Atom::Variable(VariableAtom::new("value").make_unique());
                    opened.push((id, var.clone()));
                    var
                },
            };
        });
    };
    open(&mut op_type);
    open(&mut ret_type);
    bindings.map_values(&mut open);
    (op_type, ret_type, bindings)
}

impl PartialEq for ReceivedValue {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
    }
}

impl Display for ReceivedValue {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "(value-of {})", self.argument)
    }
}

impl Grounded for ReceivedValue {
    fn type_(&self) -> Atom {
        self.typ.clone()
    }
}

thread_local! {
    /// The steps left to the outermost bounded evaluation, a conversion or an
    /// argument's evaluation, and to every evaluation nested in it.
    static STEPS_LEFT: RefCell<Option<std::rc::Rc<Cell<usize>>>> = const { RefCell::new(None) };
    /// How many argument evaluations are nested in one another now.
    static ARGUMENT_DEPTH: Cell<usize> = const { Cell::new(0) };
}

/// Runs a bounded evaluation within the steps left to the one it is nested
/// in, or else within `CONVERSION_STEPS`, which evaluations nested in it then
/// share, so that all of them together stay within that bound.
fn within_steps<T>(run: impl FnOnce(&Cell<usize>) -> T) -> T {
    struct Reset(bool);
    impl Drop for Reset {
        fn drop(&mut self) {
            if self.0 {
                STEPS_LEFT.with(|steps| *steps.borrow_mut() = None);
            }
        }
    }
    let (steps, outermost) = STEPS_LEFT.with(|steps| {
        let mut steps = steps.borrow_mut();
        match steps.as_ref() {
            Some(left) => (left.clone(), false),
            None => {
                let left = std::rc::Rc::new(Cell::new(CONVERSION_STEPS));
                *steps = Some(left.clone());
                (left, true)
            },
        }
    });
    let _reset = Reset(outermost);
    run(&steps)
}

/// Argument evaluations nest when an argument calls a function whose binder
/// itself names an evaluated argument; deeper ones give no value.
const ARGUMENT_DEPTH_LIMIT: usize = 8;

/// The value of a closed argument at `demand`, as the call evaluates it, by
/// the bounded pure evaluation conversion uses, in the space as it is when
/// the call is checked: the atom which every result is, when there is at
/// least one. Types met on the way compare as they do in the call, and the
/// evaluation shares the steps of any evaluation it is nested in (see
/// [within_steps]).
fn evaluate_argument(space: &DynSpace, arg: &Atom, demand: &Atom) -> Option<Atom> {
    struct Depth;
    impl Drop for Depth {
        fn drop(&mut self) {
            ARGUMENT_DEPTH.with(|depth| depth.set(depth.get() - 1));
        }
    }
    if ARGUMENT_DEPTH.with(Cell::get) >= ARGUMENT_DEPTH_LIMIT {
        return None;
    }
    ARGUMENT_DEPTH.with(|depth| depth.set(depth.get() + 1));
    let _depth = Depth;
    let evaluate = Atom::expr([METTA_SYMBOL, arg.clone(), demand.clone(), Atom::gnd(space.clone())]);
    let answers = within_steps(|steps| super::interpreter::interpret_conversion(space.clone(), &evaluate, steps));
    one_answer(answers.as_deref())
}

/// The atom which every answer is, when there is at least one and none is
/// an error.
fn one_answer(answers: Option<&[Atom]>) -> Option<Atom> {
    match answers {
        Some([answer, rest @ ..]) if *answer != EMPTY_SYMBOL && !atom_is_error(answer)
            && rest.iter().all(|other| other == answer) => Some(answer.clone()),
        _ => None,
    }
}

/// Whether `typ` reads the syntax of what `binder` names: whether the binder
/// occurs in an argument which a type constructor's parameter of type `Atom`
/// or `Expression` holds as written, or in the head of an expression, which
/// decides which of its arguments are held. A head which is a variable, or
/// an expression or grounded atom of no known function type, may stand for
/// a constructor which holds all of them.
fn reads_syntax(space: &DynSpace, typ: &Atom, binder: &VariableAtom) -> bool {
    let Atom::Expression(expr) = typ else { return false };
    if !mentions(typ, binder) || expr.children().is_empty() {
        return false;
    }
    let holds = held_positions(space, expr);
    expr.children().iter().enumerate().any(|(position, child)| mentions(child, binder)
        && (position == 0 || holds(position) || reads_syntax(space, child, binder)))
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
        _ => iter_term_types(space, head).map(|typ| head_type(space, typ)).filter(AtomType::is_valid)
            .map(AtomType::into_atom).filter(|typ| matches!(typ, Atom::Expression(fn_type)
                if fn_type.children().first() == Some(&ARROW_SYMBOL))).collect(),
    };
    let unknown_head = matches!(head, Atom::Variable(_))
        || (*head != ARROW_SYMBOL && !matches!(head, Atom::Symbol(_)) && fn_types.is_empty());
    move |position: usize| unknown_head || fn_types.iter().any(|typ| matches!(typ, Atom::Expression(fn_type)
        if fn_type.children().len() == arity + 1
            && [ATOM_TYPE_ATOM, ATOM_TYPE_EXPRESSION].contains(split_binder(&fn_type.children()[position]).1)))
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
        Cow::Owned(instantiate_context_type(typ, bindings))
    }
}

fn is_dependent_arrow(typ: &Atom) -> bool {
    if let Atom::Expression(expr) = typ {
        if let [head, domains @ .., _] = expr.children() {
            return *head == ARROW_SYMBOL && domains.iter().any(|domain| split_binder(domain).0.is_some());
        }
    }
    false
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
        parameter: instantiate_context_type(whole.0, whole.2),
        argument: instantiate_context_type(whole.1, whole.2),
        at: whole.2.clone(),
    }])];
    let deferred = if formal_now == actual_now {
        None
    } else if is_dependent_arrow(&formal_now) || is_dependent_arrow(&actual_now) {
        // Only the whole-type matcher opens arrow binders as rigid
        // indices. Splitting the arrow could bind a local index or let it
        // escape in a solution for an implicit parameter.
        ((!free_type_variables(&formal_now).is_empty() || !free_type_variables(&actual_now).is_empty())
            && (open_by_conversion(space, &formal_now) || open_by_conversion(space, &actual_now)))
            .then(postpone)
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
fn check_arg_types_internal(space: &DynSpace, args: &[Atom], actual: &[Vec<AtomType>], meta: &[Vec<Atom>], expected: &[Atom], context: TypingContext, pending: Vec<Pending>, types: &mut Vec<AtomType>, fn_type_atom: &Atom, atom: &Atom, ret_typ: &Atom, start_len: usize, typed_vars: &[VariableAtom]) -> () {
    log::trace!("check_arg_types: actual: {}, expected: {}",
        actual.iter().format_with(", ", |v, f| f(&format_args!("{}", v.iter().format(", ")))),
        expected.iter().format(", "));
    let direct = |actual: &Atom, formal: &Atom, bindings: &Bindings| {
        match_types_with_conversion(space, actual, formal, bindings, match_reducted_types, &accepts_any_argument)
    };

    match (args, actual, meta, expected) {
        ([arg, args_tail @ ..], [actual, actual_tail @ ..], [meta, meta_tail @ ..], [expected, expected_tail @ ..]) => {
            // A dependent position binds its variable to what the function
            // receives (see [received_argument]), once the argument's typing
            // has given the position's type its values.
            let (binder, expected) = split_binder(expected);
            let bindings = &context.bindings;
            // A meta-type asks for an atom's kind, which a variable has only
            // once it is bound: it leaves a variable argument unchecked, and
            // the variable keeps the type its other uses give it.
            // A type variable whose value is a meta-type demands that
            // meta-type as if it were written. An expression is evaluated for
            // it rather than held, so its own type is checked instead.
            let held_meta = match expected {
                Atom::Variable(var) if !matches!(arg, Atom::Expression(_)) =>
                    bindings.resolve(var).filter(is_meta_type),
                _ => None,
            };
            let meta_parameter = meta.contains(expected)
                || (matches!(arg, Atom::Variable(_)) && is_meta_type(expected))
                || held_meta.is_some_and(|kind| meta.contains(&kind));
            // A type variable which has a value stands for it. A value Atom or
            // %Undefined% takes an argument which has a type without asking
            // anything of it, but not an ill-typed one, which is evaluated.
            let expected_now = resolve_type(expected, bindings);
            let wildcard_value = (*expected_now == ATOM_TYPE_UNDEFINED || *expected_now == ATOM_TYPE_ATOM)
                && actual.iter().any(AtomType::is_valid);
            let undefined_or_meta = actual.is_empty()
                || *expected == ATOM_TYPE_UNDEFINED
                || meta_parameter
                || wildcard_value;
            // Error records carry the failing function's type, not a type of
            // the argument. Preserve errors when no valid type remains, while
            // leaving unchecked and matching meta-type parameters unchanged.
            if !undefined_or_meta && actual.iter().all(AtomType::is_error) {
                types.extend(actual.iter().cloned());
                return;
            }
            let position = start_len - actual_tail.len();
            // An argument's typing brings the types it gave its variables, but
            // a meta-typed parameter takes its argument unevaluated, as data,
            // whose own typing constrains nothing.
            let ways: Vec<(TypingContext, Vec<Pending>)> = if meta_parameter {
                vec![(context.clone(), Vec::new())]
            } else if undefined_or_meta {
                unchecked_argument_contexts(space, actual, &context).into_iter().map(|c| (c, Vec::new())).collect()
            } else {
                let mut ways = Vec::new();
                for typ in actual.iter().filter(|typ| typ.is_valid()) {
                    for (b, more) in match_with_pending(space, typ.as_atom(), expected, bindings, position, expected_tail, &pending, &direct) {
                        ways.extend(context.join(space, &typ.context, b).map(|c| (c, more.clone())));
                    }
                }
                ways
            };
            if ways.is_empty() {
                for typ in actual.iter().filter(|typ| typ.is_valid()) {
                    let expected = apply_bindings_to_atom_move(expected.clone(), bindings);
                    // A variable's type is reported as its uses so far determine it.
                    let actual = apply_bindings_to_atom_move(typ.as_atom().clone(), bindings);
                    types.push(AtomType::error(fn_type_atom.clone(), bad_arg_type(atom, position, expected, actual)));
                }
            } else {
                for (mut context, more) in ways {
                    if let Some(binder) = binder {
                        let (received, _) = received_argument(space, arg, expected, binder,
                            expected_tail.iter().chain(std::iter::once(ret_typ)), &context.bindings);
                        let Ok(bindings) = context.bindings.clone().add_var_binding(binder, received) else { continue };
                        context.bindings = bindings;
                    }
                    let pending = pending.iter().cloned().chain(more).collect();
                    check_arg_types_internal(space, args_tail, actual_tail, meta_tail, expected_tail, context, pending, types, fn_type_atom, atom, ret_typ, start_len, typed_vars);
                }
            }
        },
        ([], [], [], []) => {
            let TypingContext { bindings, tuple_heads } = context;
            let solved = if pending.is_empty() {
                itertools::Either::Left(std::iter::once(Ok(bindings)))
            } else {
                itertools::Either::Right(solve_pending(space, pending, bindings, &direct).into_iter())
            };
            for solved in solved {
                let bindings = match solved {
                    Ok(bindings) => bindings,
                    Err((open, _)) => {
                        types.push(AtomType::error(fn_type_atom.clone(), bad_arg_type(atom, open.position, open.parameter, open.argument)));
                        continue;
                    },
                };
                let mut context = TypingContext { bindings, tuple_heads: tuple_heads.clone() };
                if context.check_tuple_heads(space) {
                    // A dependent result must keep the application's indices
                    // in scope even when unification chose a fresh declaration
                    // variable as their group's representative.
                    if !context.bindings.is_empty() {
                        context.bindings.prefer_variable_representatives(
                            atom.iter().filter_type::<&VariableAtom>());
                    }
                    let typ = instantiate_context_type(ret_typ, &context.bindings);
                    types.push(AtomType::application(typ).with_context(context.project(typed_vars)));
                } else {
                    types.push(conflicting_tuple_type(atom));
                }
            }
        },
        _ => unreachable!(),
    };
    log::trace!("check_arg_types: actual: {}, expected: {}",
        actual.iter().format_with(", ", |v, f| f(&format_args!("{}", v.iter().format(", ")))),
        expected.iter().format(", "));
}

/// The types the bindings give the typed variables, each resolved, so that a
/// type shares its unknowns with the application's result type by name.
fn resolved_variable_types(bindings: &Bindings, typed_vars: &[VariableAtom]) -> Bindings {
    typed_vars.iter().fold(Bindings::new(), |result, var| {
        let typ = apply_bindings_to_atom_move(Atom::Variable(var.clone()), bindings);
        let typ = if typ == Atom::Variable(var.clone()) {
            // Keep a link to a declaration variable when one is present.
            // Otherwise this variable is already the root of the local
            // aliases. Giving it one of its own aliases would create a cycle.
            match bindings.vars().find(|other| !typed_vars.contains(*other)
                && apply_bindings_to_atom_move(Atom::Variable((*other).clone()), bindings) == typ) {
                Some(other) => Atom::Variable(other.clone()),
                None => return result,
            }
        } else { typ };
        result.clone().add_var_binding(var, typ).unwrap_or(result)
    })
}

/// The bindings an unchecked argument position passes on: the types its
/// typings gave its variables, once for each distinct way, and the current
/// bindings when a typing gave none or the argument has no valid typing.
fn unchecked_argument_contexts(space: &DynSpace, actual: &[AtomType], context: &TypingContext) -> Vec<TypingContext> {
    let mut result = Vec::new();
    for typ in actual.iter().filter(|typ| typ.is_valid() && !typ.context.is_empty()) {
        for joined in context.join(space, &typ.context, context.bindings.clone()) {
            if !result.contains(&joined) { result.push(joined); }
        }
    }
    let unconstrained = actual.iter().any(|typ| typ.is_valid() && typ.context.is_empty())
        || actual.iter().all(|typ| !typ.is_valid());
    if unconstrained && !result.contains(context) {
        result.push(context.clone());
    }
    result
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

/// Whether the space may hold a declaration `(: (head …) …)` of an expression
/// with `size` parts. A definite no comes from the atom index.
fn may_have_declaration(space: &DynSpace, head: &Atom, size: usize) -> bool {
    if !matches!(head, Atom::Symbol(_)) {
        return true;
    }
    space.borrow().may_match_prefix(&[
        PrefixKey::StartExpr(3),
        PrefixKey::Symbol(&HAS_TYPE_SYMBOL),
        PrefixKey::StartExpr(size),
        PrefixKey::Symbol(head),
    ])
}

fn query_types_direct(space: &DynSpace, atom: &Atom) -> Vec<Atom> {
    // Most expressions have no declaration of their own; the index says so
    // without holding the expression's variables for a query.
    if let Atom::Expression(expr) = atom {
        if let Some(head) = expr.children().first() {
            if !may_have_declaration(space, head, expr.children().len()) {
                return Vec::new();
            }
        }
    }
    let var_x = VariableAtom::new("X").make_unique();
    // A declared row `(: subject type)` types the atom only when the atom is
    // an instance of the subject, so the atom's own variables are held fixed:
    // otherwise `($u $v)` would take the type of any row such as
    // `(: (@kind function) DocKindFunction)`, by choosing its variables.
    let held = Held::all(atom);
    let types = query_has_type(space, &held.hold(atom), &Atom::Variable(var_x.clone()));
    let atom_x = Atom::Variable(var_x);
    types.into_iter().filter_map(|bindings| {
        let atom = held.release(apply_bindings_to_atom_move(atom_x.clone(), &bindings));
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

#[derive(Clone, Debug, PartialEq)]
struct TypingContext {
    bindings: Bindings,
    // A tuple reading remains valid only while its head is data.
    tuple_heads: Vec<Atom>,
}

impl Default for TypingContext {
    fn default() -> Self {
        Self { bindings: Bindings::new(), tuple_heads: Vec::new() }
    }
}

impl TypingContext {
    fn is_empty(&self) -> bool {
        self.bindings.is_empty() && self.tuple_heads.is_empty()
    }

    fn join<'a>(&'a self, space: &'a DynSpace, other: &'a Self, bindings: Bindings)
        -> impl Iterator<Item = Self> + 'a {
        merge_type_contexts(space, bindings, &other.bindings).into_iter()
            .filter(|bindings| !bindings.has_loops())
            .filter_map(move |bindings| {
                let tuple_heads = self.tuple_heads.iter().chain(&other.tuple_heads).cloned().collect();
                let joined = Self { bindings, tuple_heads };
                joined.check_tuple_heads(space).then_some(joined)
            })
    }

    fn check_tuple_heads(&self, space: &DynSpace) -> bool {
        self.permits_tuple_heads(space, &self.bindings)
    }

    fn permits_tuple_heads(&self, space: &DynSpace, bindings: &Bindings) -> bool {
        self.tuple_heads.iter().all(|head| tuple_head_is_data(space, head, bindings))
    }

    fn project(mut self, typed_vars: &[VariableAtom]) -> Self {
        self.tuple_heads = self.tuple_heads.iter()
            .map(|head| instantiate_context_type(head, &self.bindings))
            .filter(has_type_variables).collect();
        self.bindings = resolved_variable_types(&self.bindings, typed_vars);
        self
    }
}

fn has_type_variables(atom: &Atom) -> bool {
    atom.iter().any(|part| matches!(part, Atom::Variable(_)))
}

fn tuple_head_is_data(space: &DynSpace, head: &Atom, bindings: &Bindings) -> bool {
    let resolved = instantiate_context_type(head, bindings);
    !is_func(&resolved)
        && (resolved == *head || !is_func(&reduce_type(space, &resolved)))
}

fn conflicting_tuple_type(atom: &Atom) -> AtomType {
    AtomType::error(ATOM_TYPE_UNDEFINED, conflicting_variable_types_error(atom))
}

fn conflicting_variable_types_error(atom: &Atom) -> Atom {
    Atom::expr([ERROR_SYMBOL, atom.clone(), sym!("ConflictingVariableTypes")])
}

#[derive(Debug, Clone)]
pub struct AtomType {
    typ: Atom,
    is_function: bool,
    info: TypeInfo,
    context: TypingContext,
}

/// Two typings are equal when they give the same type the same way; how the
/// typed atom's variables were typed is not part of the type.
impl PartialEq for AtomType {
    fn eq(&self, other: &Self) -> bool {
        self.typ == other.typ && self.is_function == other.is_function && self.info == other.info
    }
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
            context: TypingContext::default(),
        }
    }

    #[inline]
    pub fn value(typ: Atom) -> Self {
        let typ = match scope_type(typ) {
            Ok(typ) => typ,
            Err((typ, reason)) =>
                return Self::error(typ.clone(), Atom::expr([ERROR_SYMBOL, typ, reason])),
        };
        let is_function = is_func(&typ);
        Self {
            typ,
            is_function,
            info: TypeInfo::Value,
            context: TypingContext::default(),
        }
    }

    #[inline]
    pub fn application(typ: Atom) -> Self {
        let is_function = is_func(&typ);
        Self {
            typ,
            is_function,
            info: TypeInfo::Application,
            context: TypingContext::default(),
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
            },
            context: TypingContext::default(),
        }
    }

    fn with_context(mut self, context: TypingContext) -> Self {
        self.context = context;
        self
    }

    /// The types given to the typed atom's variables, as bindings of their
    /// type variables.
    pub fn variables(&self) -> &Bindings {
        &self.context.bindings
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
        // A lone variable is of unknown type. Its uses as arguments share one
        // type variable, which application checking refines and each typing
        // carries in its variables' bindings (see `variable_type`).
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

/// The typings of a term in which a variable has its variable's type, so a
/// tuple of variables has the tuple of their types. While the interpreter
/// checks values, a variable has no type (see [ValueTyping]).
fn iter_term_types<'a>(space: &'a DynSpace, part: &Atom) -> Box<dyn Iterator<Item = AtomType> + 'a> {
    match part {
        Atom::Variable(var) if !typing_values() => {
            let type_var = variable_type(var);
            let typ = given_type(&type_var).unwrap_or(Atom::Variable(type_var));
            Box::new(std::iter::once(AtomType::value(typ)))
        },
        _ => iter_atom_types_internal(space, part, false),
    }
}

thread_local! {
    static VALUE_TYPING: Cell<bool> = Cell::new(false);
}

/// Typing of the values the interpreter passes and returns. A variable which
/// is still free when a value is checked stands for an unknown atom, not for
/// a variable of the program: it has no type, and its occurrences constrain
/// nothing, so `(if (== $x ($x $y)) ...)` compares a variable with a term
/// containing it. `get-type`, automatic type checking and the checks of
/// equations and `let` type a program's variables by their uses. The scope
/// lasts while the guard lives; the interpreter holds it while it consumes
/// the types of an expression's head and arguments, or of a result.
pub(crate) struct ValueTyping(bool);

impl ValueTyping {
    pub(crate) fn enter() -> Self {
        Self(VALUE_TYPING.with(|typing| typing.replace(true)))
    }
}

impl Drop for ValueTyping {
    fn drop(&mut self) {
        VALUE_TYPING.with(|typing| typing.set(self.0));
    }
}

fn typing_values() -> bool {
    VALUE_TYPING.with(Cell::get)
}

thread_local! {
    static PATTERN_TYPING: Cell<bool> = Cell::new(false);
}

/// Typing of an equation's or a let's pattern, which is matched rather than
/// evaluated: a variable-headed part of it is a tuple, not an application.
struct PatternTyping(bool);

impl PatternTyping {
    fn enter() -> Self {
        Self(PATTERN_TYPING.with(|typing| typing.replace(true)))
    }
}

impl Drop for PatternTyping {
    fn drop(&mut self) {
        PATTERN_TYPING.with(|typing| typing.set(self.0));
    }
}

fn typing_patterns() -> bool {
    PATTERN_TYPING.with(Cell::get)
}

thread_local! {
    static GIVEN_TYPES: RefCell<Vec<(VariableAtom, Atom)>> = RefCell::new(Vec::new());
}

/// Typing of a body whose variables have the types that an equation's
/// pattern, or a let's value, gives them: the body is checked against those
/// types, and its uses of a variable are compared with its type rather than
/// set it. Keyed by each variable's type variable.
struct GivenTypes(usize);

impl GivenTypes {
    fn enter(types: Vec<(VariableAtom, Atom)>) -> Self {
        GIVEN_TYPES.with(|given| {
            let mut given = given.borrow_mut();
            let start = given.len();
            given.extend(types);
            Self(start)
        })
    }
}

impl Drop for GivenTypes {
    fn drop(&mut self) {
        GIVEN_TYPES.with(|given| given.borrow_mut().truncate(self.0));
    }
}

fn given_type(type_var: &VariableAtom) -> Option<Atom> {
    GIVEN_TYPES.with(|given| given.borrow().iter().rev()
        .find(|(var, _)| var == type_var).map(|(_, typ)| typ.clone()))
}

/// The types of `body` while its variables have the `given` types.
fn body_types_given(space: &DynSpace, body: &Atom, given: Vec<(VariableAtom, Atom)>) -> Vec<AtomType> {
    let _given = GivenTypes::enter(given);
    let _typing = Flag::enter(&TYPING_GIVEN);
    term_types(space, body)
}

thread_local! {
    static TYPING_GIVEN: Cell<bool> = Cell::new(false);
    static DIAGNOSING: Cell<bool> = Cell::new(false);
}

/// A scope in which a thread-local flag is set. `TYPING_GIVEN` is set while
/// a body is typed with given types: a nested body refuted there reports its
/// errors, and the outermost refuted body diagnoses. `DIAGNOSING` is set
/// while that diagnosis types a body on its own: nested bodies are then typed
/// on their own too, so the diagnosis does not branch.
struct Flag(&'static std::thread::LocalKey<Cell<bool>>, bool);

impl Flag {
    fn enter(flag: &'static std::thread::LocalKey<Cell<bool>>) -> Self {
        Self(flag, flag.with(|value| value.replace(true)))
    }
}

impl Drop for Flag {
    fn drop(&mut self) {
        self.0.with(|value| value.set(self.1));
    }
}

/// The types of `body` with the `given` types, typed once for each distinct
/// `given` within one equation or let.
fn body_types_given_once(space: &DynSpace, body: &Atom, given: Vec<(VariableAtom, Atom)>,
        cache: &mut Vec<(Vec<(VariableAtom, Atom)>, std::rc::Rc<Vec<AtomType>>)>) -> std::rc::Rc<Vec<AtomType>> {
    if let Some((_, types)) = cache.iter().find(|(known, _)| *known == given) {
        return types.clone();
    }
    let types = std::rc::Rc::new(body_types_given(space, body, given.clone()));
    cache.push((given, types.clone()));
    types
}

/// The types of `body` on its own, to show why a body refuted with given
/// types has none with them.
fn body_types_diagnosed(space: &DynSpace, body: &Atom) -> Vec<AtomType> {
    let _diagnosing = Flag::enter(&DIAGNOSING);
    term_types(space, body)
}

fn pattern_types(space: &DynSpace, pattern: &Atom) -> Vec<AtomType> {
    let _patterns = PatternTyping::enter();
    term_types(space, pattern)
}

/// Builds expression type information while enumerating tuple types in the
/// original Cartesian-product order. Function types are cached for the later
/// application phase, but do not prevent nearby tuple types from being yielded.
struct ExprTypeInfoBuilder<'a> {
    space: &'a DynSpace,
    op_types: Box<dyn Iterator<Item = AtomType> + 'a>,
    // `=`, `let` and `let*` are typed by their own rules, which type their
    // parts themselves: their arguments' ordinary types are looked up only if
    // a tuple reading needs them, and are not collected for an application.
    special_form: bool,
    deferred_args: Vec<Atom>,
    arg_type_iters: Vec<Option<Box<dyn Iterator<Item = AtomType> + 'a>>>,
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
        let arity = args.len() + 1;
        let special_form = is_special_form(expr);
        Self {
            space,
            op_types: Box::new(iter_term_types(space, op).map(move |typ| head_type(space, typ))),
            special_form,
            deferred_args: if special_form { args.to_vec() } else { Vec::new() },
            arg_type_iters: args.iter()
                .map(|arg| (!special_form).then(|| iter_term_types(space, arg))).collect(),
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

    /// Find a context that satisfies every part of the current tuple typing.
    fn current_context(&self, space: &DynSpace, atom: &Atom) -> Result<TypingContext, AtomType> {
        let head = &self.op_value_types[self.index[0]];
        let parts = std::iter::once(head)
            .chain((1..self.arity()).map(|source| &self.arg_types[source - 1][self.index[source]]));
        let mut contexts: smallvec::SmallVec<[TypingContext; 1]> =
            smallvec::smallvec![TypingContext::default()];
        for part in parts {
            if part.is_error() { return Err(part.clone()); }
            if part.context.is_empty() { continue; }
            let mut joined = smallvec::SmallVec::<[TypingContext; 1]>::new();
            for context in contexts {
                joined.extend(context.join(space, &part.context, context.bindings.clone()));
            }
            contexts = joined;
            if contexts.is_empty() { return Err(conflicting_tuple_type(atom)); }
        }
        let mut contexts = contexts.into_iter();
        if !typing_patterns() && has_type_variables(head.as_atom()) {
            let Some(mut context) = contexts.find(|context|
                tuple_head_is_data(space, head.as_atom(), &context.bindings))
                else { return Err(conflicting_tuple_type(atom)); };
            context.tuple_heads.push(head.as_atom().clone());
            return Ok(context);
        }
        Ok(contexts.next().expect("compatible tuple context"))
    }

    fn next_value(&mut self, source: usize) -> Option<Result<AtomType, AtomType>> {
        loop {
            let typ = if source == 0 {
                self.op_types.next()
            } else {
                let (space, args) = (self.space, &self.deferred_args);
                self.arg_type_iters[source - 1].get_or_insert_with(|| iter_term_types(space, &args[source - 1])).next()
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
        let sources = if self.special_form { 1 } else { self.arity() };
        for source in 0..sources {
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
/// The expressions `get_application_types` types by their own rules rather
/// than as applications of their heads' types; the two must agree.
fn is_special_form(expr: &ExpressionAtom) -> bool {
    match expr.children() {
        [op, _, _] if *op == EQUAL_SYMBOL => true,
        [op, _, _, _] if is_symbol(op, "let") => true,
        [op, Atom::Expression(_), _] if is_symbol(op, "let*") => true,
        _ => false,
    }
}

fn get_application_types(space: &DynSpace, atom: &Atom, expr: &ExpressionAtom, type_info: ExprTypeInfo) -> Vec<AtomType> {
    match expr.children() {
        [op, pattern, body] if *op == EQUAL_SYMBOL =>
            return equation_types(space, atom, pattern, body, &type_info.op_func_types),
        [op, pattern, value, body] if is_symbol(op, "let") =>
            return let_types(space, atom, pattern, value, body),
        [op, Atom::Expression(binds), body] if is_symbol(op, "let*") =>
            return get_atom_types(space, &nested_lets(binds.children(), body)),
        _ => {},
    }
    let args = get_args(expr);
    let meta_arg_types: Vec<Vec<Atom>> = args.iter().map(|a| vec![get_meta_type(a), ATOM_TYPE_ATOM]).collect();
    let arg_types = type_info.arg_types;
    let typed_vars: Vec<VariableAtom> = atom.iter().filter_type::<&VariableAtom>()
        .map(variable_type).unique().collect();
    let mut types = Vec::with_capacity(type_info.op_func_types.len() + 1);
    for fn_type in type_info.op_func_types.into_iter() {
        if fn_type.is_error() {
            types.push(fn_type);
            continue;
        }
        let (expected, ret_typ) = get_arg_types(&fn_type);
        let fn_type_atom = fn_type.as_atom();
        check_arg_types(space, args, &arg_types, meta_arg_types.as_slice(), &mut types, expected, ret_typ, atom, fn_type_atom, &typed_vars, fn_type.context.clone());
    }
    // A variable head may be bound to a function: `($f $x)` is also the
    // application of `$f`, whose type is then an arrow from the arguments'
    // types to an unknown result. A type its other uses give `$f` decides
    // between the readings. A pattern is matched rather than evaluated, so
    // it has only the tuple reading.
    let unknown_head = |head: &VariableAtom| given_type(&variable_type(head)).map_or(true, |typ|
        matches!(typ, Atom::Variable(_)) || typ == ATOM_TYPE_UNDEFINED || typ == ATOM_TYPE_ATOM);
    if let (Some(Atom::Variable(head)), false, false) = (expr.children().first(), typing_patterns(), typing_values()) {
        // A variable applied to itself would need a type containing itself,
        // which no type is: that application's result is simply unknown.
        if args.iter().any(|arg| arg.iter().filter_type::<&VariableAtom>().any(|var| var == head)) {
            types.push(AtomType::application(ATOM_TYPE_UNDEFINED));
            return types;
        }
      // A head with a given type is applied by that type alone.
      if unknown_head(head) {
        let unknown = |name: &str| Atom::Variable(VariableAtom::new(name).make_unique());
        let expected: Vec<Atom> = args.iter().map(|_| unknown("arg")).collect();
        let ret_typ = unknown("result");
        let mut arrow = vec![ARROW_SYMBOL];
        arrow.extend(expected.iter().cloned());
        arrow.push(ret_typ.clone());
        let fn_type_atom = Atom::expr(arrow);
        if let Ok(bindings) = Bindings::new().add_var_binding(variable_type(head), fn_type_atom.clone()) {
            let context = TypingContext { bindings, ..Default::default() };
            check_arg_types(space, args, &arg_types, meta_arg_types.as_slice(), &mut types, &expected, &ret_typ, atom, &fn_type_atom, &typed_vars, context);
        }
      }
    }
    log::trace!("get_application_types: function application {} types {}", atom, types.iter().format(", "));
    types
}

/// A head's type, as a function type when it converts to one: with
/// `(= (Endo $t) (-> $t $t))`, a head declared `(Endo Nat)` applies as
/// `(-> Nat Nat)`. Only a reducible type which is not an arrow as written is
/// evaluated, so the usual heads cost nothing.
pub fn head_type(space: &DynSpace, typ: AtomType) -> AtomType {
    if !typ.is_valid() || typ.is_function() || !is_reducible_type(typ.as_atom()) {
        return typ;
    }
    let normal = reduce_type(space, typ.as_atom());
    if is_func(&normal) {
        AtomType::value(normal).with_context(typ.context)
    } else {
        typ
    }
}

fn term_types(space: &DynSpace, term: &Atom) -> Vec<AtomType> {
    match term {
        Atom::Variable(_) => iter_term_types(space, term).collect(),
        _ => get_atom_types(space, term),
    }
}

fn distinct_variables(atom: &Atom) -> Vec<VariableAtom> {
    atom.iter().filter_type::<&VariableAtom>().cloned().unique().collect()
}

fn free_type_variables(typ: &Atom) -> Vec<VariableAtom> {
    fn visit<'a>(atom: &'a Atom, bound: &mut Vec<&'a VariableAtom>, free: &mut Vec<&'a VariableAtom>) {
        match atom {
            Atom::Variable(var) if !bound.contains(&var) => free.push(var),
            Atom::Expression(expr) if is_func(atom) => {
                let [_, domains @ .., result] = expr.children() else { unreachable!() };
                let start = bound.len();
                for formal in domains {
                    let (binder, domain) = split_binder(formal);
                    visit(domain, bound, free);
                    bound.extend(binder);
                }
                visit(result, bound, free);
                bound.truncate(start);
            },
            Atom::Expression(expr) => expr.children().iter().for_each(|part| visit(part, bound, free)),
            _ => {},
        }
    }

    if !contains_binder(typ) {
        return distinct_variables(typ);
    }
    let mut free = Vec::new();
    visit(typ, &mut Vec::new(), &mut free);
    free.into_iter().unique().cloned().collect()
}

fn instantiate_context_type(typ: &Atom, bindings: &Bindings) -> Atom {
    if bindings.is_empty() {
        return typ.clone();
    }
    if !contains_binder(typ) {
        return apply_bindings_to_atom_move(typ.clone(), bindings);
    }
    // The declared binders have fresh identities. Apply context bindings to
    // free variables before comparing, so an arrow reaches the rigid check
    // with its binders intact even if it was hidden behind a type variable.
    let values: Vec<_> = free_type_variables(typ).into_iter().filter_map(|var|
        bindings.resolve(&var).map(|value| (var, value))).collect();
    replace_variables(typ, &values)
}

/// For a diagnostic: the first of `type_vars` which `left` and `right` both
/// constrain, to types which do not match, with those two types.
fn conflicting_variable_type(space: &DynSpace, type_vars: &[VariableAtom], left: &Bindings, right: &Bindings,
        bindings: &Bindings, compared: impl Fn(&Atom) -> Atom) -> Option<(Atom, Atom)> {
    type_vars.iter().find_map(|type_var| {
        let unknown = Atom::Variable(type_var.clone());
        let in_left = apply_bindings_to_atom_move(unknown.clone(), left);
        let in_right = apply_bindings_to_atom_move(unknown.clone(), right);
        let conflict = in_left != unknown && in_right != unknown
            && match_types_with_conversion(space, &compared(&in_left), &compared(&in_right), bindings, match_reducted_types, &no_other_rule).is_none();
        conflict.then(|| (in_left, in_right))
    })
}

fn merge_type_contexts(space: &DynSpace, left: Bindings, right: &Bindings) -> BindingsSet {
    left.merge_with(right, |current, left, right|
        match_types_with_conversion(space, left, right, current, match_reducted_types, &no_other_rule).into_iter().flatten().collect())
}

/// The types an equation's side gives its variables, each as a binding of
/// the variable's type variable, omitting variables it leaves unconstrained.
fn side_variable_types(vars: &[VariableAtom], typing: &AtomType) -> Vec<(VariableAtom, Atom)> {
    vars.iter().filter_map(|var| {
        let type_var = variable_type(var);
        let typ = apply_bindings_to_atom_move(Atom::Variable(type_var.clone()), typing.variables());
        if typ == Atom::Variable(type_var.clone()) { None } else { Some((type_var, typ)) }
    }).collect()
}

/// An equation `(= pattern body)` is typed, with the result type of `=`'s
/// declaration, when the body has the pattern's type. The pattern's
/// variables, and the type variables of the pattern's
/// typing, are held fixed while the body is checked: the body must work for every
/// value of them, as the declaration promises. So with
/// `(: notid (-> $t $t))` the equation `(= (notid $x) 5)` is not typed, and
/// with `(: bad (-> (: $x Nat) (Equal $x $x)))` neither is
/// `(= (bad $n) (Refl Z))`. Variables the pattern leaves untyped are gradual.
fn equation_types(space: &DynSpace, atom: &Atom, pattern: &Atom, body: &Atom, equality_types: &[AtomType]) -> Vec<AtomType> {
    let pattern_types = pattern_types(space, pattern);
    // The body is typed on its own only where that is needed: when the
    // pattern gives its variables no types, or to show why it has no type
    // with the types the pattern gives them.
    let isolated = std::cell::OnceCell::new();
    let body_types = || isolated.get_or_init(|| term_types(space, body));
    let diagnosed = std::cell::OnceCell::new();
    let body_types_diagnosed = || diagnosed.get_or_init(|| body_types_diagnosed(space, body));
    let errors = |body_types: &Vec<AtomType>| -> Vec<AtomType> { pattern_types.iter().chain(body_types.iter())
        .filter(|typ| typ.is_error()).cloned().collect() };
    if !pattern_types.iter().any(AtomType::is_valid) {
        return errors(body_types());
    }
    let no_types = Vec::new();
    let nested = TYPING_GIVEN.with(Cell::get);
    let diagnosing = DIAGNOSING.with(Cell::get);
    let mut given_cache = Vec::new();
    let mut body_checked = false;
    let written_atom = std::cell::OnceCell::new();
    let holds_result = || *written_atom.get_or_init(|| result_written_as_atom(space, pattern));
    let pattern_vars = distinct_variables(pattern);
    let body_vars = distinct_variables(body);
    let body_type_vars: Vec<VariableAtom> = body_vars.iter().map(variable_type).collect();
    // An equation defines a function on the patterns its declaration types.
    // A pattern typed only as data, a tuple or a declared expression, says
    // how data rewrites; with variables in it, it is not checked, as before
    // variables had types.
    let data_pattern = !pattern_vars.is_empty();
    for pattern_type in pattern_types.iter().filter(|typ| typ.is_valid() && !(data_pattern && !typ.is_application())) {
        let mut mismatches = Vec::new();
        let mut checked = false;
        let variable_types = side_variable_types(&pattern_vars, pattern_type);
        // The pattern's variables and the unknowns of its typing are held fixed.
        let type_vars: HashSet<VariableAtom> = pattern_vars.iter().map(variable_type).collect();
        let mut unknowns = pattern_vars.clone();
        for typ in std::iter::once(pattern_type.as_atom()).chain(variable_types.iter().map(|(_, typ)| typ)) {
            unknowns.extend(free_type_variables(typ).into_iter().filter(|var| !type_vars.contains(var)));
        }
        let held = Held::new(unknowns);
        let expected = held.hold(pattern_type.as_atom());
        let bind_types = |types: Vec<(VariableAtom, Atom)>| types.into_iter()
            .try_fold(Bindings::new(), |bindings, (var, typ)| bindings.add_var_binding(var, held.hold(&typ)));
        let fixed = bind_types(variable_types.clone());
        let Ok(fixed) = fixed else { continue };
        body_checked = true;
        // A meta-typed result asks for the body's kind, as a meta-typed
        // parameter asks for its argument's. The body still runs, so it is
        // typed as any other body is, unless the declaration writes the
        // result as Atom: the call then returns the body as written, which
        // is typed on its own, as data.
        if is_meta_type(pattern_type.as_atom()) && check_meta_type(body, pattern_type.as_atom()) {
            checked = true;
        }
        let held_body = checked && *pattern_type.as_atom() == ATOM_TYPE_ATOM && holds_result();
        // The body is checked with the types the pattern gives its variables.
        // If it has no type with them, it is refuted, and its typing on its
        // own only shows the conflict.
        // Only the variables the body uses are given types.
        let given: Vec<(VariableAtom, Atom)> = if diagnosing || held_body { Vec::new() } else { variable_types.iter()
            .filter(|(var, _)| body_type_vars.contains(var))
            .map(|(var, typ)| (var.clone(), held.hold(typ))).collect() };
        let given_body_types = if given.is_empty() { None }
            else { Some(body_types_given_once(space, body, given, &mut given_cache)) };
        let refuted = given_body_types.as_ref().is_some_and(|types| !types.iter().any(AtomType::is_valid));
        let body_types_here: &Vec<AtomType> = match &given_body_types {
            Some(types) if !refuted => types.as_ref(),
            // Refuted inside another body's given typing: its errors show
            // why, and the outermost refuted body diagnoses.
            Some(_) if nested => &no_types,
            _ => {
                let isolated = if refuted { body_types_diagnosed() } else { body_types() };
                if !isolated.iter().any(AtomType::is_valid) {
                    return errors(isolated);
                }
                isolated
            },
        };
        for body_type in body_types_here.iter().filter(|typ| typ.is_valid() && !checked) {
            let body_variable_types = side_variable_types(&body_vars, body_type);
            let Ok(body_context) = bind_types(body_variable_types.clone()) else { continue };
            let actual = held.hold(body_type.as_atom());
            let contexts: Vec<Bindings> = merge_type_contexts(space, fixed.clone(), &body_context).into_iter().collect();
            let mut tuple_conflict = false;
            if contexts.iter().flat_map(|bindings| match_types_with_conversion(space, &actual, &expected, bindings, match_reducted_types, &no_other_rule).into_iter().flatten())
                .any(|bindings| {
                    let permit = body_type.context.tuple_heads.iter()
                        .all(|head| tuple_head_is_data(space, &held.hold(head), &bindings));
                    tuple_conflict |= !permit;
                    permit
                }) {
                // A refuted body fits only on its own: its errors with the
                // given types show why it does not.
                if refuted {
                    continue;
                }
                checked = true;
                break;
            }
            if tuple_conflict {
                mismatches.push(conflicting_variable_types_error(atom));
                continue;
            }
            // Show a variable the body uses at another type than the pattern
            // gives it, or else the two sides' types as their join resolves
            // them, so a call's result type shows as the type it computes.
            let as_bindings = |types: &[(VariableAtom, Atom)]| types.iter()
                .try_fold(Bindings::new(), |bindings, (var, typ)| bindings.add_var_binding(var, typ));
            let conflict = if contexts.is_empty() {
                match (as_bindings(&variable_types), as_bindings(&body_variable_types)) {
                    (Ok(in_pattern), Ok(in_body)) => conflicting_variable_type(space,
                        &body_vars.iter().map(variable_type).collect::<Vec<_>>(),
                        &in_pattern, &in_body, &Bindings::new(), |typ| held.hold(typ)),
                    _ => None,
                }
            } else { None };
            let shown_context = as_bindings(&body_variable_types).ok()
                .and_then(|in_body| merge_type_contexts(space, pattern_type.variables().clone(), &in_body)
                    .into_iter().find(|bindings| !bindings.has_loops()))
                .unwrap_or_else(|| pattern_type.variables().clone());
            let (shown_expected, shown) = conflict.unwrap_or_else(|| (
                apply_bindings_to_atom_move(pattern_type.as_atom().clone(), &shown_context),
                apply_bindings_to_atom_move(body_type.as_atom().clone(), &shown_context)));
            mismatches.push(held.release(Atom::expr([ERROR_SYMBOL, atom.clone(), Atom::expr([BAD_ARG_TYPE_SYMBOL,
                Atom::gnd(Number::Integer(2)), shown_expected, shown])])));
        }
        if refuted && mismatches.is_empty() {
            mismatches.extend(given_body_types.iter().flat_map(|types| types.iter()).cloned()
                .filter_map(|typ| typ.into_error()).map(|error| held.release(error)));
        }
        // The equation is visible through every callable declaration of its
        // head. One successful overload cannot justify a failing one.
        if !checked || refuted {
            return mismatches.into_iter().map(|error| AtomType::error(ATOM_TYPE_UNDEFINED, error)).collect();
        }
    }
    // A body which no declaration of its head checks, such as one that
    // rewrites data, is typed on its own: its errors still show.
    if !body_checked && !body_types().iter().any(AtomType::is_valid) {
        return errors(body_types());
    }
    let results: Vec<AtomType> = equality_types.iter()
        .map(|typ| AtomType::application(get_arg_types(typ).1.clone())).collect();
    if results.is_empty() { vec![AtomType::application(ATOM_TYPE_UNDEFINED)] } else { results }
}

/// Whether an arrow of the pattern's head for its number of arguments
/// writes the result as `Atom`, so that a call returns the body as written.
/// The arrows are the head's types as a call finds them: declared,
/// inherited from a supertype, or computed.
fn result_written_as_atom(space: &DynSpace, pattern: &Atom) -> bool {
    let Atom::Expression(expr) = pattern else { return false };
    let Some(head) = expr.children().first() else { return false };
    iter_term_types(space, head).map(|typ| head_type(space, typ)).filter(AtomType::is_valid)
        .any(|typ| matches!(typ.as_atom(), Atom::Expression(fn_type)
            if fn_type.children().len() == expr.children().len() + 1
                && fn_type.children().first() == Some(&ARROW_SYMBOL)
                && fn_type.children().last() == Some(&ATOM_TYPE_ATOM)))
}

fn is_symbol(atom: &Atom, name: &str) -> bool {
    matches!(atom, Atom::Symbol(symbol) if symbol.name() == name)
}

/// `(let* ((p1 v1) (p2 v2) ...) body)` is `(let p1 v1 (let p2 v2 ... body))`.
fn nested_lets(binds: &[Atom], body: &Atom) -> Atom {
    binds.iter().rev().fold(body.clone(), |inner, bind| match bind {
        Atom::Expression(pair) if pair.children().len() == 2 =>
            Atom::expr([Atom::sym("let"), pair.children()[0].clone(), pair.children()[1].clone(), inner]),
        _ => inner,
    })
}

/// `(let pattern value body)` is the application of a function
/// `(-> (: $x A) T)` to the value: the pattern has the value's type `A`, and
/// the let has the body's type `T`. A variable pattern stands for the value
/// in `T`, so `(let $x 42 (Refl $x))` has the type `(Equal 42 42)`. The
/// variables of another pattern stand for parts of the value's result, and
/// are unknown in `T`. And `(let $x a (needB $x))` with `(: a A)` and
/// `(: needB (-> B B))` has no type.
fn let_types(space: &DynSpace, atom: &Atom, pattern: &Atom, value: &Atom, body: &Atom) -> Vec<AtomType> {
    let typed_vars: Vec<VariableAtom> = atom.iter().filter_type::<&VariableAtom>()
        .map(variable_type).unique().collect();
    let pattern_values: Vec<(VariableAtom, Atom)> = match pattern {
        Atom::Variable(var) => vec![(var.clone(), value.clone())],
        _ => distinct_variables(pattern).into_iter().map(|var| (var, ATOM_TYPE_UNDEFINED)).collect(),
    };
    let value_types = term_types(space, value);
    let pattern_types = pattern_types(space, pattern);
    // The body is typed on its own only where that is needed: when the value
    // gives the pattern's variables no ground types, or to show an error.
    let isolated = std::cell::OnceCell::new();
    let body_types = || isolated.get_or_init(|| term_types(space, body));
    let diagnosed = std::cell::OnceCell::new();
    let body_types_diagnosed = || diagnosed.get_or_init(|| body_types_diagnosed(space, body));
    let no_types = Vec::new();
    let nested = TYPING_GIVEN.with(Cell::get);
    let diagnosing = DIAGNOSING.with(Cell::get);
    let mut given_cache = Vec::new();
    let body_type_vars: Vec<VariableAtom> = distinct_variables(body).iter().map(variable_type).collect();
    let mut types = Vec::new();
    let mut mismatch = None;
    let mut tuple_conflict = false;
    let mut given_errors = Vec::new();
    for value_type in value_types.iter().filter(|typ| typ.is_valid()) {
        // A meta-typed value is known by its kind only, which says nothing of
        // its parts: a pattern of that kind fits it, and the pattern's
        // variables stay unknown.
        let by_kind = !matches!(pattern, Atom::Variable(_)) && is_meta_type(value_type.as_atom());
        let fits_kind = *value_type.as_atom() == ATOM_TYPE_ATOM || get_meta_type(pattern) == *value_type.as_atom();
        let unknown_parts: Vec<(VariableAtom, Atom)> = if by_kind {
            distinct_variables(pattern).iter().map(|var| (variable_type(var), ATOM_TYPE_UNDEFINED)).collect()
        } else {
            vec![]
        };
        for pattern_type in pattern_types.iter().filter(|typ| typ.is_valid()) {
            let bound = value_type.context.join(space, &pattern_type.context, value_type.variables().clone())
                .flat_map(|context| -> Vec<TypingContext> {
                    if by_kind {
                        return if fits_kind && context.check_tuple_heads(space) { vec![context] } else { vec![] };
                    }
                    match_types_with_conversion(space, pattern_type.as_atom(), value_type.as_atom(), &context.bindings, match_reducted_types, &no_other_rule)
                        .into_iter().flatten().filter_map(|bindings| {
                            let bound = TypingContext { bindings, tuple_heads: context.tuple_heads.clone() };
                            bound.check_tuple_heads(space).then_some(bound)
                        }).collect()
                }).collect::<Vec<_>>();
            if bound.is_empty() {
                mismatch.get_or_insert_with(|| (1, pattern_type.as_atom().clone(), value_type.as_atom().clone()));
            }
            for context in bound {
                let b = &context.bindings;
                // The body is checked with the ground types the value gives the
                // pattern's variables. A type with variables leaves them to
                // be unified with the body's uses, which share them.
                // Only the variables the body uses are given types.
                let given: Vec<(VariableAtom, Atom)> = if diagnosing { Vec::new() } else { distinct_variables(pattern).iter().filter_map(|var| {
                    let type_var = variable_type(var);
                    if !body_type_vars.contains(&type_var) {
                        return None;
                    }
                    let typ = apply_bindings_to_atom_move(Atom::Variable(type_var.clone()), b);
                    (!typ.iter().any(|part| matches!(part, Atom::Variable(_)))).then_some((type_var, typ))
                }).collect() };
                let given_body_types = if given.is_empty() { None }
                    else { Some(body_types_given_once(space, body, given, &mut given_cache)) };
                let refuted = given_body_types.as_ref().is_some_and(|types| !types.iter().any(AtomType::is_valid));
                if refuted {
                    given_errors.extend(given_body_types.iter().flat_map(|types| types.iter()).filter(|typ| typ.is_error()).cloned());
                }
                let body_types_here: &Vec<AtomType> = match &given_body_types {
                    Some(types) if !refuted => types.as_ref(),
                    // Refuted inside another body's given typing: its errors
                    // show why, and the outermost refuted body diagnoses.
                    Some(_) if nested => &no_types,
                    Some(_) => body_types_diagnosed(),
                    None => body_types(),
                };
                for body_type in body_types_here.iter().filter(|typ| typ.is_valid()) {
                    let merged: Vec<_> = context.join(space, &body_type.context, b.clone()).collect();
                    if merged.is_empty() && mismatch.is_none() {
                        // Report a pattern variable the body uses at another type.
                        mismatch = conflicting_variable_type(space,
                            &distinct_variables(pattern).iter().map(variable_type).collect::<Vec<_>>(),
                            b, body_type.variables(), b, Atom::clone)
                            .map(|(from_value, in_body)| (3, from_value, in_body));
                        tuple_conflict |= !context.tuple_heads.is_empty() || !body_type.context.tuple_heads.is_empty();
                    }
                    for context in merged.into_iter().filter(|_| !refuted) {
                        let typ = replace_variables(&apply_bindings_to_atom_move(body_type.as_atom().clone(), &context.bindings), &pattern_values);
                        let typ = replace_variables(&typ, &unknown_parts);
                        let context = context.project(&typed_vars);
                        let typ = AtomType::application(typ).with_context(context);
                        if !types.iter().any(|other: &AtomType| *other == typ &&
                            ((other.context.tuple_heads.is_empty() && typ.context.tuple_heads.is_empty())
                             || other.context == typ.context)) {
                            types.push(typ);
                        }
                    }
                }
            }
        }
    }
    if !types.is_empty() {
        return types;
    }
    let body_errors: Vec<AtomType> = match (diagnosed.get(), isolated.get()) {
        (Some(types), _) | (None, Some(types)) => types.clone(),
        (None, None) if nested && !given_errors.is_empty() => Vec::new(),
        (None, None) => body_types().clone(),
    };
    let errors: Vec<AtomType> = value_types.into_iter().chain(pattern_types).chain(body_errors)
        .filter(AtomType::is_error).collect();
    let errors = if errors.is_empty() && mismatch.is_none() { given_errors } else { errors };
    match mismatch {
        Some((index, expected, actual)) if errors.is_empty() => vec![AtomType::error(ATOM_TYPE_UNDEFINED,
            Atom::expr([ERROR_SYMBOL, atom.clone(), Atom::expr([BAD_ARG_TYPE_SYMBOL, Atom::gnd(Number::Integer(index)), expected, actual])]))],
        None if errors.is_empty() && tuple_conflict => vec![conflicting_tuple_type(atom)],
        _ => errors,
    }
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
    tuple_contexts: Vec<(usize, TypingContext)>,
    stage: ExpressionTypeStage<'a>,
    tuple_failure: Option<AtomType>,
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
            tuple_contexts: vec![],
            stage: ExpressionTypeStage::Tuples,
            tuple_failure: None,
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
                            self.stage = ExpressionTypeStage::Tuples;
                            let context = match self.type_info.as_ref().expect("expression type info")
                                .current_context(self.space, &self.atom) {
                                Ok(context) => context,
                                Err(error) => {
                                    self.tuple_failure.get_or_insert(error);
                                    continue;
                                },
                            };
                            let typ = apply_bindings_to_atom_move(typ, &context.bindings);
                            self.yielded_any = true;
                            let typed_vars: Vec<VariableAtom> = self.atom.iter().filter_type::<&VariableAtom>()
        .map(variable_type).unique().collect();
                            let context = context.project(&typed_vars);
                            if !context.tuple_heads.is_empty() {
                                self.tuple_contexts.push((self.prefix.len(), context.clone()));
                            }
                            self.prefix.push(typ.clone());
                            return Some(AtomType::value(typ).with_context(context));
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
                            reseeded.tuple_contexts = std::mem::take(&mut self.tuple_contexts);
                            self.stage = ExpressionTypeStage::Reseeded(reseeded);
                        },
                    }
                },
                ExpressionTypeStage::Reseeded(mut closure) => {
                    match closure.next() {
                        Some(Ok(typ)) => {
                            let mut typ = AtomType::value(typ);
                            if let Some(context) = closure.tuple_context(closure.yielded - 1) {
                                typ = typ.with_context(context.clone());
                            }
                            self.stage = ExpressionTypeStage::Reseeded(closure);
                            self.yielded_any = true;
                            return Some(typ);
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
                    if !self.yielded_any {
                        // A failed tuple candidate matters only if search
                        // produced no other answer or error for this term.
                        if let Some(error) = self.tuple_failure.take() {
                            return Some(self.terminal(error));
                        }
                        if self.undefined_if_empty {
                            return Some(self.terminal(AtomType::undefined()));
                        }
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
    if matches!((left, right), (Atom::Expression(_), Atom::Expression(_)))
        && (contains_binder(left) || contains_binder(right)) {
        let (left, right) = open_type_pair(left, right, &mut Vec::new(), &mut Vec::new());
        // An implicit type variable is outside the opened telescope. Its
        // solution cannot refer to a local index of that telescope.
        return Box::new(match_type_terms(&left, &right).filter(|bindings| bindings.iter()
            .all(|(_, value)| !value.iter().any(|part| part.as_gnd::<RigidTypeIndex>().is_some()))));
    }
    match_type_terms(left, right)
}

#[derive(Clone, Debug, PartialEq)]
struct RigidTypeIndex(VariableAtom);

/// Open corresponding arrow binders with the same rigid index. An arrow
/// matched as a whole by a variable keeps its binder syntax.
fn open_type_pair(left: &Atom, right: &Atom, left_values: &mut Vec<(VariableAtom, Atom)>,
        right_values: &mut Vec<(VariableAtom, Atom)>) -> (Atom, Atom) {
    if let (Atom::Expression(left_expr), Atom::Expression(right_expr)) = (left, right) {
        let left_items = left_expr.children();
        let right_items = right_expr.children();
        if left_items.len() == right_items.len() {
            if is_func(left) && is_func(right) {
                let (left_start, right_start) = (left_values.len(), right_values.len());
                let mut left_open = vec![ARROW_SYMBOL];
                let mut right_open = vec![ARROW_SYMBOL];
                let last = left_items.len() - 1;
                for (left, right) in left_items[1..last].iter().zip(&right_items[1..last]) {
                    let (left_binder, left_domain) = split_binder(left);
                    let (right_binder, right_domain) = split_binder(right);
                    let (left, right) = open_type_pair(left_domain, right_domain, left_values, right_values);
                    left_open.push(left);
                    right_open.push(right);
                    if left_binder.is_some() || right_binder.is_some() {
                        let index = Atom::value(RigidTypeIndex(VariableAtom::new("index").make_unique()));
                        left_values.extend(left_binder.map(|binder| (binder.clone(), index.clone())));
                        right_values.extend(right_binder.map(|binder| (binder.clone(), index)));
                    }
                }
                let (left, right) = open_type_pair(&left_items[last], &right_items[last], left_values, right_values);
                left_open.push(left);
                right_open.push(right);
                left_values.truncate(left_start);
                right_values.truncate(right_start);
                return (Atom::expr(left_open), Atom::expr(right_open));
            }
            let (left, right): (Vec<_>, Vec<_>) = left_items.iter().zip(right_items)
                .map(|(l, r)| open_type_pair(l, r, left_values, right_values)).unzip();
            return (Atom::expr(left), Atom::expr(right));
        }
    }
    (replace_variables(left, left_values), replace_variables(right, right_values))
}

fn match_type_terms(left: &Atom, right: &Atom) -> matcher::MatchResultIter {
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

fn replace_variables(atom: &Atom, values: &[(VariableAtom, Atom)]) -> Atom {
    let mut atom = atom.clone();
    atom.iter_mut().for_each(|sub| if let Atom::Variable(var) = sub {
        if let Some((_, value)) = values.iter().rev().find(|(replaced, _)| replaced == var) {
            *sub = value.clone();
        }
    });
    atom
}

/// Variables held fixed: each stands for one unknown atom, which matching
/// and conversion may not choose. A held variable is replaced by a fresh
/// symbol, and `release` puts the variable back.
struct Held(Vec<(VariableAtom, Atom)>);

thread_local! {
    /// The symbols of the variables held now. A held variable is known by
    /// its symbol's identity, so an ordinary symbol spelled the same way
    /// keeps its meaning.
    static HELD_SYMBOLS: RefCell<Vec<Atom>> = RefCell::new(Vec::new());
}

/// Whether the atom is the symbol of a variable held now.
pub(crate) fn is_held_symbol(atom: &Atom) -> bool {
    (matches!(atom, Atom::Symbol(_)) && HELD_SYMBOLS.with(|held| held.borrow().contains(atom)))
        || atom.as_gnd::<ReceivedValue>().is_some()
}

impl Drop for Held {
    fn drop(&mut self) {
        HELD_SYMBOLS.with(|held| held.borrow_mut().retain(|symbol| !self.0.iter().any(|(_, s)| s == symbol)));
    }
}

impl Held {
    fn new(vars: impl IntoIterator<Item = VariableAtom>) -> Self {
        let held = Self(vars.into_iter().unique().map(|var| {
            let symbol = Atom::sym(format!("held:{}", VariableAtom::new("v").make_unique().name()));
            (var, symbol)
        }).collect());
        HELD_SYMBOLS.with(|symbols| symbols.borrow_mut().extend(held.0.iter().map(|(_, symbol)| symbol.clone())));
        held
    }

    /// Holds every variable of `atom`.
    fn all(atom: &Atom) -> Self {
        Self::new(atom.iter().filter_type::<&VariableAtom>().cloned())
    }

    fn hold(&self, atom: &Atom) -> Atom {
        replace_variables(atom, &self.0)
    }

    fn release(&self, mut atom: Atom) -> Atom {
        atom.iter_mut().for_each(|sub| if let Some((var, _)) = self.0.iter().find(|(_, symbol)| symbol == sub) {
            *sub = Atom::Variable(var.clone());
        });
        atom
    }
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

/// A comparison which accepts no types without matching beyond rule 8's.
fn no_other_rule(_: &Atom, _: &Atom) -> bool {
    false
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
///
/// `bindings` are applied to the types' free variables only, so a dependent
/// arrow keeps its binders even when the application bound them. A value of
/// type Atom is an atom of unknown type and kind: it matches any type, as in
/// the interpreter, but not a narrower meta-type. A match that would make a
/// variable part of its own value is no match. The type checks made while
/// normalizing compare types as written, so conversion does not recurse.
pub(crate) fn match_types_with_conversion(
    space: &DynSpace,
    left: &Atom,
    right: &Atom,
    bindings: &Bindings,
    match_syntax: fn(&Atom, &Atom) -> MatchResultIter,
    accepts: &dyn Fn(&Atom, &Atom) -> bool,
) -> Option<MatchResultIter> {
    let left = resolve_type(left, bindings);
    let right = resolve_type(right, bindings);
    let match_under_bindings = |left: &Atom, right: &Atom| {
        let mut candidates = match_syntax(left, right);
        if bindings.is_empty() {
            let mut candidates = candidates.filter(|b| !b.has_loops()).peekable();
            candidates.peek()?;
            return Some(Box::new(candidates) as MatchResultIter);
        }

        // A failed or single-candidate comparison can use the bindings by
        // reference. Keep later merges lazy, as they can call custom matchers.
        while let Some(candidate) = candidates.next() {
            let first: Vec<Bindings> = candidate.merge(bindings).into_iter().filter(|b| !b.has_loops()).collect();
            if first.is_empty() {
                continue;
            }
            if candidates.size_hint().1 == Some(0) {
                return Some(Box::new(first.into_iter()) as MatchResultIter);
            }
            let bindings = bindings.clone();
            let rest = candidates.flat_map(move |candidate| candidate.merge(&bindings))
                .filter(|b| !b.has_loops());
            return Some(Box::new(first.into_iter().chain(rest)) as MatchResultIter);
        }
        None
    };
    if let Some(matched) = match_under_bindings(&left, &right) {
        return Some(matched);
    }
    // An atom of type Atom fits a type which is known: as written when it
    // cannot compute, and otherwise as its normal form. Inside a conversion,
    // types are not normalized, so a call which may compute has no known form
    // there; and a call which waits for a variable before it can compute is
    // not known yet.
    let fits = |left: &Atom, right: &Atom| atom_fits(left, right)
        && !open_call(space, left) && !open_call(space, right);
    let accepted = || Some(Box::new(std::iter::once(bindings.clone())) as MatchResultIter);
    if CONVERTING.with(Cell::get) || (!is_reducible_type(&left) && !is_reducible_type(&right)) {
        return if fits(&left, &right) && !may_compute(space, &left) && !may_compute(space, &right) { accepted() } else { None };
    }
    let left_normal = reduce_type(space, &left);
    let right_normal = reduce_type(space, &right);
    if *left == left_normal && *right == right_normal {
        if fits(&left, &right) { accepted() } else { None }
    } else if accepts(&left_normal, &right_normal) || fits(&left_normal, &right_normal) {
        accepted()
    } else {
        match_under_bindings(&left_normal, &right_normal)
    }
}

/// A value of type Atom is an atom of unknown type and kind: it fits any
/// type, as in the interpreter, but not a narrower meta-type.
fn atom_fits(left: &Atom, right: &Atom) -> bool {
    // A type which is still a variable takes Atom as its value by matching.
    let known = |typ: &Atom| !is_meta_type(typ) && !matches!(typ, Atom::Variable(_));
    (*left == ATOM_TYPE_ATOM && known(right)) || (*right == ATOM_TYPE_ATOM && known(left))
}

fn is_reducible_type(typ: &Atom) -> bool {
    matches!(typ, Atom::Expression(expr) if !expr.children().is_empty())
}

/// The normal form of a type: its result when evaluated in `space` with its
/// variables held fixed. A held variable stands for one unknown atom, and no
/// step may decide anything about it: a computation that would compare it,
/// match it against a pattern, or choose among equations that some values of
/// it would select differently stays as written, and the steps around it go
/// on. With `(= (plus Z $m) $m)` and `(= (plus (S $k) $m) (S (plus $k $m)))`,
/// `(plus (S $n) Z)` becomes `(S (plus $n Z))` and `(plus Z $m)` becomes `$m`,
/// while `(plus $n Z)` stays; with `(= (F $x) (if (== $x True) Nat Bool))`,
/// `(F $b)` becomes neither `Nat` nor `Bool`. Only an evaluation whose
/// results are all one atom gives a normal form, so the two occurrences of
/// `(superpose (1 2))` in a type cannot become 1 and 2. A type whose
/// evaluation calls a grounded function other than a comparison or
/// arithmetic, has no result, results which differ or only errors, or
/// exceeds the step budget is left as written, and its own parts are brought
/// to normal form in the same way, except its head and the arguments which
/// the head may hold, which stay as written.
pub(crate) fn reduce_type(space: &DynSpace, typ: &Atom) -> Atom {
    if !is_reducible_type(typ) || CONVERTING.with(|state| state.replace(true)) {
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
    if let Some(normal) = evaluate_held(space, typ) {
        return normal;
    }
    // The parts are reduced as an application of the head receives them: the
    // head, and each argument which it may hold, stay as written.
    let holds = held_positions(space, expr);
    Atom::expr(expr.children().iter().enumerate()
        .map(|(position, child)| if position == 0 || holds(position) {
            child.clone()
        } else {
            reduce_type_parts(space, child)
        })
        .collect::<Vec<_>>())
}

/// The atom which every result of evaluating an atom, with its variables held
/// fixed, is, at no demand, when there is one.
fn evaluate_held(space: &DynSpace, atom: &Atom) -> Option<Atom> {
    let held = Held::all(atom);
    let evaluate = Atom::expr([METTA_SYMBOL, held.hold(atom), ATOM_TYPE_UNDEFINED, Atom::gnd(space.clone())]);
    // A conversion shares the steps of an evaluation it is nested in, and the
    // evaluations nested in it share its own.
    let answers = within_steps(|steps| super::interpreter::interpret_conversion(space.clone(), &evaluate, steps));
    one_answer(answers.as_deref()).map(|answer| held.release(answer))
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

pub(crate) fn is_meta_type(typ: &Atom) -> bool {
    [ATOM_TYPE_ATOM, ATOM_TYPE_SYMBOL, ATOM_TYPE_VARIABLE, ATOM_TYPE_GROUNDED, ATOM_TYPE_EXPRESSION].contains(typ)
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
    fn get_atom_types_dependent_function_call() {
        let space = metta_space("
            (: Fact Type)
            (: fact Fact)
            (: other Fact)
            (: WitnessOf (-> $p Type))
            (: goodWitness (WitnessOf fact))
            (: otherWitness (WitnessOf other))
            (: remember (-> (: $p Fact) (WitnessOf $p)))
            (: use (-> (: $p Fact) (: $w (WitnessOf $p)) (Checked $p $w)))
            (: hold (-> (: $x Atom) (Held $x)))
        ");
        // The result type mentions the argument itself.
        assert_eq!(get_atom_types(&space, &atom("(remember fact)")), vec![typ_app!((WitnessOf fact))]);
        assert_eq!(get_atom_types(&space, &atom("(remember other)")), vec![typ_app!((WitnessOf other))]);
        // A later position is checked under the earlier positions' arguments.
        assert_eq!(get_atom_types(&space, &atom("(use fact goodWitness)")), vec![typ_app!((Checked fact goodWitness))]);
        assert!(get_atom_types(&space, &atom("(use fact otherWitness)")).iter().all(AtomType::is_error));
        // A meta-typed dependent position accepts any atom and still names it.
        assert_eq!(get_atom_types(&space, &atom("(hold (foo bar))")), vec![typ_app!((Held (foo bar)))]);
    }

    #[test]
    fn get_atom_types_up_to_conversion() {
        let space = metta_space("
            (: Nat Type) (: Z Nat)
            (: Bool Type) (: True Bool)
            (: F (-> Bool Type))
            (= (F True) Nat)
            (: h (-> (F True) Nat))
            (: VecN (-> $t Number Type))
            (: NilN (VecN $t 0))
            (: ConsN (-> $t (VecN $t $x) (VecN $t (+ $x 1))))
            (: needs2 (-> (VecN $t 2) Bool))
        ");
        // A declared argument type is compared after evaluating it.
        assert_eq!(get_atom_types(&space, &atom("(h Z)")), vec![typ_app!(Nat)]);
        // An index computed by a grounded operation is compared as its value.
        assert_eq!(get_atom_types(&space, &atom("(needs2 (ConsN 1 (ConsN 2 NilN)))")), vec![typ_app!(Bool)]);
        assert!(get_atom_types(&space, &atom("(needs2 (ConsN 1 NilN))")).iter().all(AtomType::is_error));
    }

    #[test]
    fn get_atom_types_variables_share_their_type() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: A Type) (: B Type)
            (: f (-> A B))
            (: g (-> A A))
            (: Nat Type) (: Z Nat) (: S (-> Nat Nat))
            (: Vec (-> $t Nat Type))
            (: Nil (Vec $t Z))
            (: Cons (-> $t (Vec $t $n) (Vec $t (S $n))))
            (: drop (-> (Vec $t (S $n)) (Vec $t $n)))
            (: keep (-> (Vec $t (S $n)) (Vec $t (S $n))))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // An equation's sides have one type, with each variable typed by its uses.
        assert!(!valid("(= (f $x) $x)"));
        assert!(valid("(= (g $x) $x)"));
        assert!(valid("(= (f $x) (f $x))"));
        // A constructor pattern refines the types of its variables.
        assert!(valid("(= (drop (Cons $h $tl)) $tl)"));
        assert!(!valid("(= (keep (Cons $h $tl)) $tl)"));
        // A lone variable is still of an unknown type.
        assert_eq!(get_atom_types(&space, &atom("$x")), vec![AtomType::undefined()]);
    }

    #[test]
    fn conversion_is_pure_and_deterministic() {
        let space = metta_space("
            (: Bool Type) (: True Bool) (: Nat Type) (: Z Nat)
            (: F (-> Bool Type))
            (= (F True) Nat)
            (: k (-> (F $b) Nat))
            (: Equal (-> $t $t Type))
            (: Refl (-> (: $x $a) (Equal $x $x)))
            (= (choice) 1)
            (= (choice) 2)
            (: wants12 (-> (Equal 1 2) Bool))
        ");
        // Conversion does not choose $b = True to make (F $b) reduce.
        assert!(get_atom_types(&space, &atom("(k Z)")).iter().all(AtomType::is_error));
        // A type with several results does not reduce, so (Equal 1 2) is not reached.
        assert!(get_atom_types(&space, &atom("(wants12 (Refl (choice)))")).iter().all(AtomType::is_error));
    }

    #[test]
    fn equations_hold_their_pattern_fixed() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Nat Type) (: Z Nat)
            (: Equal (-> $t $t Type))
            (: Refl (-> (: $x $a) (Equal $x $x)))
            (: dep (-> (: $x Nat) (Equal $x $x)))
            (: poly (-> $t $t))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // The body must hold for every value of the pattern's variables ...
        assert!(valid("(= (dep $n) (Refl $n))"));
        assert!(!valid("(= (dep $n) (Refl Z))"));
        // ... and for every instance of its declared type variables.
        assert!(valid("(= (poly $x) $x)"));
        assert!(!valid("(= (poly $x) 5)"));
    }

    #[test]
    fn telescopes_use_earlier_binders() {
        let space = metta_space("
            (: Z Nat) (: S (-> Nat Nat)) (: witness (Index Z))
            (: good (-> (: $n Nat) (Index $n) Bool))
            (: late (-> (Index $n) (: $n Nat) Bool))
            (: self (-> (: $n (Index $n)) Bool))
            (: circular (Index circular))
        ");
        let types = |text: &str| get_atom_types(&space, &atom(text));
        assert_eq!(types("(good Z witness)"), vec![typ_app!(Bool)]);
        assert!(types("(good (S Z) witness)").iter().all(AtomType::is_error));
        assert!(types("(late witness Z)").iter().all(AtomType::is_error));
        assert!(types("(self circular)").iter().all(AtomType::is_error));
    }

    #[test]
    fn comparing_arrow_types_holds_their_indices_fixed() {
        let space = metta_space("
            (: Z Nat)
            (: Refl (-> (: $n Nat) (Equal $n $n)))
            (: indexed (-> (-> (: $m Nat) (Equal $m $m)) Bool))
            (: constant (-> (-> (: $m Nat) (Equal Z Z)) Bool))
            (: escaping (-> (-> Nat $t) $t))
        ");
        let types = |text: &str| get_atom_types(&space, &atom(text));
        assert_eq!(types("(indexed Refl)"), vec![typ_app!(Bool)]);
        assert!(types("(constant Refl)").iter().all(AtomType::is_error));
        assert!(types("(escaping Refl)").iter().all(AtomType::is_error));
    }

    #[test]
    fn an_equation_checks_every_callable_overload() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: a A) (: b B)
            (: f (-> A A)) (: f (-> A B))
            (: disjoint (-> A A)) (: disjoint (-> B B))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        assert!(!valid("(= (f $x) $x)"));
        assert!(valid("(= (disjoint a) a)"));
        assert!(valid("(= (disjoint b) b)"));
    }

    #[test]
    fn equations_can_forward_dependent_functions() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Z Nat)
            (: Refl (-> (: $n Nat) (Equal $n $n)))
            (: identity (-> (-> (: $n Nat) (Equal $n $n)) (-> (: $m Nat) (Equal $m $m))))
            (: get-refl (-> (-> (: $m Nat) (Equal $m $m))))
            (: wrong (-> (-> (: $n Nat) (Equal $n $n)) (-> (: $m Nat) (Equal Z Z))))
            (: require-constant (-> (-> (: $m Nat) (Equal Z Z)) Bool))
            (: wrong-argument (-> (-> (: $n Nat) (Equal $n $n)) Bool))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        assert!(valid("(= (identity $f) $f)"));
        assert!(valid("(= (get-refl) Refl)"));
        assert!(!valid("(= (wrong $f) $f)"));
        assert!(!valid("(= (wrong-argument $f) (require-constant $f))"));
    }

    #[test]
    fn a_body_is_typed_with_the_types_given_to_its_variables() {
        // (T &accept) matches both (T AType) and (T BType), which do not match
        // each other. A body's uses of $x are compared with the type that the
        // pattern or the let's value gives $x, and do not replace it.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            !(bind! &accept (new-space))
            !(add-atom &accept AType)
            !(add-atom &accept BType)
            (: T (-> Atom Type))
            (: v-acc (T &accept))
            (: v-a (T AType))
            (: use-a (-> (T AType) R))
            (: use-acc (-> (T &accept) R))
            (: use-b (-> (T BType) R))
            (: seq (-> R $a $a))
            (: g-keep-acc (-> (T &accept) (T BType)))
            (: g-keep-a (-> (T AType) (T BType)))
            (: g-expr-acc (-> (T &accept) Expression))
            (: g-expr-a (-> (T AType) Expression))
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (use-b (let $x v-acc (seq (use-a $x) $x))))
            !(get-type (use-b (let $x v-a (seq (use-acc $x) $x))))
            !(get-type (= (g-keep-acc $x) (seq (use-a $x) $x)))
            !(get-type (= (g-keep-a $x) (seq (use-acc $x) $x)))
            !(get-type (= (g-expr-acc $x) (seq (use-a $x) (seq (use-b $x) $x))))
            !(get-type (= (g-expr-a $x) (seq (use-a $x) (seq (use-b $x) $x))))
            !(get-type (= (g-expr-a $x) (use-b $x)))
        ")).unwrap();
        assert_eq!(result, vec![vec![sym!("R")], vec![], vec![ATOM_TYPE_UNDEFINED], vec![],
            vec![ATOM_TYPE_UNDEFINED], vec![], vec![]]);
    }

    #[test]
    fn a_binder_names_what_the_function_receives() {
        // A family over Atom reads its index's syntax. A position which
        // evaluates its argument passes the argument's value, so its binder
        // names that value; a position written Atom passes the argument as
        // written. A domain variable evaluates the argument too.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: Nat Type)
            (: Z Nat)
            (: plus (-> Nat Nat Nat))
            (= (plus Z $m) $m)
            (: Held (-> Atom Type))
            (: MkHeld (-> (: $x Atom) (Held $x)))
            (: f (-> (: $n Nat) (Held $n)))
            (= (f $n) (MkHeld $n))
            (: f-held (-> (: $n Atom) (Held $n)))
            (= (f-held $n) (MkHeld $n))
            (: wrap (-> (: $x $a) (Held $x)))
            (= (wrap $x) (MkHeld $x))
            (: unpack (-> (: $n Nat) (Held $n) Nat))
            (= (unpack $n (MkHeld $n)) $n)
            (: apply (-> (: $F (-> Atom Type)) (: $n Nat) ($F $n)))
            (= (apply $F $n) (MkHeld $n))
            (: QA Type)
            (: QB Type)
            (: q QA)
            (: b QB)
            (: pick (-> Atom QA))
            (: pick (-> Nat QB))
            (= (pick (plus Z Z)) q)
            (= (pick Z) b)
            (: fb (-> (: $n QB) (Held $n)))
            (= (fb $n) (MkHeld $n))
            (: either (-> Atom Nat))
            (= (either $x) Z)
            (= (either $x) Z)
            (: Alias (-> Type))
            (= (Alias) QB)
            (: pick-alias (-> Atom (Alias)))
            (: pick-alias (-> Nat QB))
            (: qb QB)
            (= (pick-alias (plus Z Z)) qb)
            (= (pick-alias Z) b)
            (: If (-> Bool Type Type Type))
            (= (If True $t $e) $t)
            (= (If False $t $e) $e)
            (: f-dep (-> (: $c Bool) (: $x (If $c Nat Bool)) (Held $x)))
            (= (f-dep $c $x) (MkHeld $x))
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (f (plus Z Z)))
            !(f (plus Z Z))
            !(get-type (f-held (plus Z Z)))
            !(f-held (plus Z Z))
            !(get-type (wrap (plus Z Z)))
            !(wrap (plus Z Z))
            !(get-type (f (unpack Z (f (plus Z Z)))))
            !(f (unpack Z (f (plus Z Z))))
            !(get-type (apply Held (plus Z Z)))
            !(get-type (fb (pick (plus Z Z))))
            !(fb (pick (plus Z Z)))
            !(get-type (fb (pick-alias (plus Z Z))))
            !(fb (pick-alias (plus Z Z)))
            !(get-type (f-dep True (plus Z Z)))
            !(f-dep True (plus Z Z))
        ")).unwrap();
        assert_eq!(result, vec![
            vec![expr!("Held" "Z")], vec![expr!("MkHeld" "Z")],
            vec![expr!("Held" ("plus" "Z" "Z"))], vec![expr!("MkHeld" ("plus" "Z" "Z"))],
            vec![expr!("Held" "Z")], vec![expr!("MkHeld" "Z")],
            // A binder's argument which calls another such function.
            vec![expr!("Held" "Z")], vec![expr!("MkHeld" "Z")],
            // A family which an earlier binder names.
            vec![expr!("Held" "Z")],
            // The value at the position's type, which chooses pick's overload.
            vec![expr!("Held" "b")], vec![expr!("MkHeld" "b")],
            // The value compares types as the call does: pick-alias's first
            // type, whose result computes to QB, applies and holds plus. The
            // argument has both of pick-alias's result types.
            vec![expr!("Held" "qb"), expr!("Held" "qb")], vec![expr!("MkHeld" "qb")],
            // A position whose type computes.
            vec![expr!("Held" "Z")], vec![expr!("MkHeld" "Z")],
        ]);
        // An argument whose results are one atom has that value.
        let same = runner.run(SExprParser::new("
            !(get-type (f (either (plus Z Z))))
            !(f (either (plus Z Z)))
        ")).unwrap();
        assert_eq!(same, vec![vec![expr!("Held" "Z")], vec![expr!("MkHeld" "Z"), expr!("MkHeld" "Z")]]);
        // An argument with two values has an unknown value. A check which
        // reads it holds only where it holds for every value, at run time as
        // in get-type, and when the call runs, the binder is the value each
        // answer received. Where no type reads the syntax, the unknown value
        // also stands for an argument which conversion cannot take to one
        // value, and an unknown head may hold its arguments.
        runner.run(SExprParser::new("
            (: S (-> Nat Nat))
            (: R Type)
            (: ok R)
            (: two (-> Atom Nat))
            (= (two $x) Z)
            (= (two $x) (S Z))
            (: want-written (-> (Held (two z)) R))
            (= (want-written $h) ok)
            (: want-any (-> (Held $y) R))
            (= (want-any $h) ok)
            (: use (-> (: $n Nat) (Held $n) R))
            (= (use $n $h) ok)
            (: lie (-> (: $n Nat) (Held $n)))
            (= (lie $n) (MkHeld (S (S Z))))
            (: Vec (-> Nat Type))
            (: MkVec (-> (: $n Nat) (Vec $n)))
            (: pack (-> (: $n Nat) (Vec $n)))
            (= (pack $n) (MkVec $n))
            (: apply-later (-> (: $n Nat) (: $F (-> Atom Type)) ($F $n)))
            (= (apply-later $n $F) (MkHeld $n))
        ")).unwrap();
        let unknown = runner.run(SExprParser::new("
            !(get-type (f (two z)))
            !(get-type (want-written (f (two z))))
            !(get-type (want-any (f (two z))))
            !(want-any (f (two z)))
            !(id (f (two z)))
            !(get-type (use (two z) (MkHeld Z)))
            !(get-type (pack (two z)))
            !(pack (two z))
            !(get-type (pack (plus Z (S Z))))
            !(get-type (apply-later (plus Z Z) Held))
            !(apply-later (plus Z Z) Held)
            !(get-type (f (plus $m Z)))
            !(get-type (apply-later (plus $m Z) Held))
        ")).unwrap();
        let is_unknown = |typ: &Atom, head: &str| matches!(typ, Atom::Expression(typ)
            if typ.children()[0] == Atom::sym(head) && typ.children()[1].as_gnd::<ReceivedValue>().is_some());
        assert!(matches!(unknown[0].as_slice(), [typ] if is_unknown(typ, "Held")), "{:?}", unknown[0]);
        assert_eq!(unknown[1], Vec::<Atom>::new());
        assert_eq!(unknown[2], vec![sym!("R")]);
        assert_eq!(unknown[3], vec![sym!("ok"), sym!("ok")]);
        assert_eq_no_order!(unknown[4], vec![expr!("MkHeld" "Z"), expr!("MkHeld" ("S" "Z"))]);
        assert_eq!(unknown[5], Vec::<Atom>::new());
        assert!(matches!(unknown[6].as_slice(), [typ] if is_unknown(typ, "Vec")), "{:?}", unknown[6]);
        assert_eq_no_order!(unknown[7], vec![expr!("MkVec" "Z"), expr!("MkVec" ("S" "Z"))]);
        assert_eq!(unknown[8], vec![expr!("Vec" ("S" "Z"))]);
        assert_eq!(unknown[9], vec![expr!("Held" "Z")]);
        assert_eq!(unknown[10], vec![expr!("MkHeld" "Z")]);
        // The value of an argument with variables waits for them, also
        // under a variable head which a later argument makes Held.
        assert!(matches!(unknown[11].as_slice(), [typ] if is_unknown(typ, "Held")), "{:?}", unknown[11]);
        assert!(matches!(unknown[12].as_slice(), [typ] if is_unknown(typ, "Held")), "{:?}", unknown[12]);
        // Each answer's result is checked at the value it received.
        let lie = runner.run(SExprParser::new("!(lie (two z))")).unwrap();
        assert_eq_no_order!(lie[0], vec![
            expr!("Error" ("MkHeld" ("S" ("S" "Z"))) ("BadType" ("Held" "Z") ("Held" ("S" ("S" "Z"))))),
            expr!("Error" ("MkHeld" ("S" ("S" "Z"))) ("BadType" ("Held" ("S" "Z")) ("Held" ("S" ("S" "Z"))))),
        ]);
        // The interpreter checks the call as get-type does, so a later
        // argument cannot choose the unknown value.
        let refused = runner.run(SExprParser::new("!(use (two z) (MkHeld Z))")).unwrap();
        assert!(matches!(refused[0].as_slice(), [error] if atom_is_error(error)), "{:?}", refused[0]);
        // A call opens only the unknowns its own check made: one which the
        // program holds, from a type get-type returned, stays unknown.
        let held = runner.run(SExprParser::new("
            !(let $t (get-type (f (two z))) (let $r (metta (MkHeld $q) $t &self) (unify $r (MkHeld Z) yes no)))
        ")).unwrap();
        assert_eq!(held, vec![vec![sym!("no")]]);
        // Also when the call's own check makes an unknown: the demand's
        // unknown, which the result's first part must be, is not Z.
        runner.run(SExprParser::new("
            (: MkTagged (-> $a $b (Tagged $a $b)))
            (: tag (-> (: $n Nat) (Tagged $k (Held $n))))
            (= (tag $n) (MkTagged (MkHeld Z) (MkHeld $n)))
        ")).unwrap();
        let tagged = runner.run(SExprParser::new("
            !(let $t (get-type (f (two z))) (metta (tag (two z)) (Tagged $t $s) &self))
        ")).unwrap();
        assert!(!tagged[0].is_empty() && tagged[0].iter().all(atom_is_error), "{:?}", tagged[0]);
        // An operator's type which has an unknown is opened with the call.
        runner.run(SExprParser::new("
            (: use-held (-> (Held $m) R))
            (= (use-held $h) ok)
            (: make-use (-> (: $n Nat) (-> (Held $n) R)))
            (= (make-use $n) use-held)
        ")).unwrap();
        let operator = runner.run(SExprParser::new("
            !(get-type ((make-use (two z)) (MkHeld $q)))
            !((make-use (two z)) (MkHeld $q))
        ")).unwrap();
        assert_eq!(operator, vec![vec![sym!("R")], vec![sym!("ok"), sym!("ok")]]);
        // A position of a meta-type other than Atom and Expression evaluates
        // its argument too, so its binder takes the value received.
        runner.run(SExprParser::new("
            (: two-symbols (-> Atom Symbol))
            (= (two-symbols $x) a)
            (= (two-symbols $x) b)
            (: lie-symbol (-> (: $s Symbol) (Held $s)))
            (= (lie-symbol $s) (MkHeld c))
        ")).unwrap();
        let symbol = runner.run(SExprParser::new("!(lie-symbol (two-symbols z))")).unwrap();
        assert_eq_no_order!(symbol[0], vec![
            expr!("Error" ("MkHeld" "c") ("BadType" ("Held" "a") ("Held" "c"))),
            expr!("Error" ("MkHeld" "c") ("BadType" ("Held" "b") ("Held" "c"))),
        ]);
        // Where no type reads the binder, a known value is its name too,
        // also when conversion would not take the argument to it: two equal
        // results, or an overload which the position's demand chooses.
        runner.run(SExprParser::new("
            (: Bool2 Type)
            (: T2 Bool2)
            (: Poly (-> $t Type))
            (: MkPoly (-> (: $x $t) (Poly $x)))
            (: pack-poly (-> (: $n Nat) (Poly $n)))
            (= (pack-poly $n) (MkPoly $n))
            (: k (-> Nat Bool2))
            (: k (-> Atom Nat))
            (= (k (plus Z Z)) Z)
            (= (k Z) T2)
        ")).unwrap();
        let known = runner.run(SExprParser::new("
            !(get-type (pack (either (plus Z Z))))
            !(pack (either (plus Z Z)))
            !(get-type (pack-poly (k (plus Z Z))))
            !(pack-poly (k (plus Z Z)))
        ")).unwrap();
        assert_eq!(known, vec![
            vec![expr!("Vec" "Z")], vec![expr!("MkVec" "Z"), expr!("MkVec" "Z")],
            vec![expr!("Poly" "Z")], vec![expr!("MkPoly" "Z")],
        ]);
        // A type which holds an unknown value holds at the value received:
        // the call's (Fam (G Z)) is Nat, which (G Z) gives twice, and the
        // pending (G u) keeps its own type from reducing.
        runner.run(SExprParser::new("
            (: Fam (-> Nat Type))
            (= (Fam $y) Nat)
            (: G (-> Nat Nat))
            (= (G Z) Z)
            (= (G Z) Z)
            (: fam (-> (: $n Nat) (Fam (G $n))))
            (= (fam $n) Z)
        ")).unwrap();
        let family = runner.run(SExprParser::new("
            !(get-type (fam (two z)))
            !(fam (two z))
        ")).unwrap();
        assert!(matches!(family[0].as_slice(), [Atom::Expression(typ)]
            if typ.children()[0] == sym!("Fam") && is_unknown(&typ.children()[1], "G")), "{:?}", family[0]);
        assert_eq!(family[1], vec![sym!("Z"), sym!("Z")]);
        // The value a check computed must be the value received: an earlier
        // argument which changes the space cannot leave the binder stale.
        runner.run(SExprParser::new("
            (: val (-> Nat))
            (= (val) Z)
            (: bump (-> R))
            (= (bump) (let $u (add-atom &self (= (val) (S Z))) ok))
            (: use-after (-> R (: $n Nat) (Held $n) R))
            (= (use-after $u $n $h) ok)
        ")).unwrap();
        let stale = runner.run(SExprParser::new("!(collapse (use-after (bump) (val) (MkHeld Z)))")).unwrap();
        assert!(matches!(stale[0].as_slice(), [Atom::Expression(answers)]
            if answers.children().iter().filter(|answer| **answer == sym!("ok")).count() == 1),
            "{:?}", stale[0]);
        // So must an argument which computed nothing when checked.
        runner.run(SExprParser::new("
            (: lazy (-> Nat))
            (: bump-lazy (-> R))
            (= (bump-lazy) (let $u (add-atom &self (= (lazy) (S Z))) ok))
        ")).unwrap();
        let lazy = runner.run(SExprParser::new("!(use-after (bump-lazy) (lazy) (MkHeld (lazy)))")).unwrap();
        assert!(matches!(lazy[0].as_slice(), [error] if atom_is_error(error)), "{:?}", lazy[0]);
        // The value is compared as an atom, not matched: a space is itself
        // once, whatever it contains.
        runner.run(SExprParser::new("
            (: wrap-grounded (-> (: $x Grounded) (Held $x)))
            (= (wrap-grounded $x) (MkHeld $x))
            (: empty-space (-> Grounded))
            (: full-space (-> Grounded))
            !(let $s (new-space) (add-atom &self (= (empty-space) $s)))
            !(let $s (new-space) (let $a (add-atom $s A) (let $b (add-atom $s B) (add-atom &self (= (full-space) $s)))))
        ")).unwrap();
        let spaces = runner.run(SExprParser::new("
            !(collapse (wrap-grounded (empty-space)))
            !(collapse (wrap-grounded (full-space)))
        ")).unwrap();
        for answers in spaces {
            assert!(matches!(answers.as_slice(), [Atom::Expression(answers)]
                if matches!(answers.children(), [answer] if !atom_is_error(answer))), "{:?}", answers);
        }
        // A demand which a later argument fixes, a value with variables, and
        // an argument with variables whose evaluation depends on its demand
        // have unknown values; an argument with variables whose evaluation
        // does not stays as written.
        runner.run(SExprParser::new("
            (: any-q (-> $any))
            (= (any-q) q)
            (= (any-q) b)
            (: Box (-> %Undefined% Type))
            (: MkBox (-> (: $x %Undefined%) (Box $x)))
            (: box-late (-> (: $n $t) $t (Box $n)))
            (= (box-late $n $w) (MkBox $n))
            (: grab (-> Nat $any))
            (= (grab $n) q)
            (: box-qb (-> (: $n QB) (Box $n)))
            (: Pair Type)
            (: MkPair (-> $a Pair))
            (: make-pair (-> Pair))
            (= (make-pair) (MkPair $x))
            (: held-pair (-> (: $p Pair) (Held $p)))
            (= (held-pair $p) (MkHeld $p))
            (: ignore (-> (: $n Nat) R))
            (= (ignore $n) ok)
        ")).unwrap();
        let unknowns = runner.run(SExprParser::new("
            !(get-type (box-late (any-q) b))
            !(box-late (any-q) b)
            !(get-type (held-pair (make-pair)))
            !(get-type (box-qb (grab $m)))
            !(get-type (pack (plus $m Z)))
            !(get-type (f (S $k)))
            !(ignore (plus Z Z))
        ")).unwrap();
        assert!(matches!(unknowns[0].as_slice(), [typ] if is_unknown(typ, "Box")), "{:?}", unknowns[0]);
        assert_eq!(unknowns[1], vec![expr!("MkBox" "b")]);
        assert!(matches!(unknowns[2].as_slice(), [typ] if is_unknown(typ, "Held")), "{:?}", unknowns[2]);
        assert!(matches!(unknowns[3].as_slice(), [typ] if is_unknown(typ, "Box")), "{:?}", unknowns[3]);
        assert_eq!(unknowns[4], vec![expr!("Vec" ("plus" m "Z"))]);
        // An argument with variables may compute once they have values, so
        // where a later type reads it, its value is unknown; a binder no later
        // type mentions is not checked.
        assert!(matches!(unknowns[5].as_slice(), [typ] if is_unknown(typ, "Held")), "{:?}", unknowns[5]);
        assert_eq!(unknowns[6], vec![sym!("ok")]);
        // A neutral term keeps its name when another argument gives its
        // variables values; it is not a value to check. A caller's variable
        // keeps its name where conversion evaluates it as the call does, so
        // a later argument's type may give it a value.
        runner.run(SExprParser::new("
            (: trigger (-> Atom R))
            (= (trigger 0) ok)
            (: trigger-sum (-> Atom R))
            (= (trigger-sum (+ 1 1)) ok)
            (: inc (-> Number Number))
            (= (inc $x) (+ $x 1))
            (: NumBox (-> Number Type))
            (: MkNumBox (-> (: $x Number) (NumBox $x)))
            (: num-box (-> R (: $n Number) (NumBox $n)))
            (= (num-box $r $n) (MkNumBox $n))
            (: vec-first (-> (: $a Nat) (Vec $a) (: $b Nat) (Vec $b) R))
            (= (vec-first $a $va $b $vb) ok)
            (: vec-last (-> (: $b Nat) (Vec $b) (: $a Nat) (Vec $a) R))
            (= (vec-last $b $vb $a $va) ok)
            (: Data Type)
            (: V (-> Number Data))
            (: held-data (-> R (: $p Data) (Held $p)))
            (= (held-data $r $p) (MkHeld $p))
            (: pick-u (-> Number %Undefined%))
            (= (pick-u $x) q)
            (= (pick-u $x) b)
            (: box-after (-> R (: $n QB) (Box $n)))
            (= (box-after $r $n) (MkBox $n))
            (: vec-held (-> (: $a Nat) (Vec $a) (: $b Nat) (Held $b) R))
            (= (vec-held $a $va $b $hb) ok)
        ")).unwrap();
        let neutral = runner.run(SExprParser::new("
            !(num-box (trigger $x) (inc $x))
            !(vec-first $k (MkVec Z) (plus $k Z) (MkVec Z))
            !(vec-last (plus $k Z) (MkVec Z) $k (MkVec Z))
            !(get-type (held-data (trigger-sum $x) (V $x)))
            !(held-data (trigger-sum $x) (V $x))
            !(get-type (box-after (trigger $x) (pick-u $x)))
            !(box-after (trigger $x) (pick-u $x))
            !(get-type (vec-held $k (MkVec Z) (plus $k Z) (MkHeld Z)))
        ")).unwrap();
        assert_eq!(neutral[0], vec![expr!("MkNumBox" {Number::Integer(1)})]);
        assert_eq!(neutral[1], vec![sym!("ok")]);
        assert_eq!(neutral[2], vec![sym!("ok")]);
        assert!(matches!(neutral[3].as_slice(), [typ] if is_unknown(typ, "Held")), "{:?}", neutral[3]);
        assert_eq!(neutral[4], vec![expr!("MkHeld" ("V" {Number::Integer(2)}))]);
        assert!(matches!(neutral[5].as_slice(), [typ] if is_unknown(typ, "Box")), "{:?}", neutral[5]);
        assert_eq!(neutral[6], vec![expr!("MkBox" "b")]);
        assert_eq!(neutral[7], vec![sym!("R")]);
        // A value which holds a computation computes nothing, and is checked.
        runner.run(SExprParser::new("
            (: Quote (-> Atom Nat))
            (: bump-quote (-> R))
            (= (bump-quote) (let $u (add-atom &self (= (Quote $x) Z)) ok))
        ")).unwrap();
        let quoted = runner.run(SExprParser::new("
            !(use-after (bump-quote) (Quote (plus Z Z)) (MkHeld (Quote (plus Z Z))))
        ")).unwrap();
        assert!(matches!(quoted[0].as_slice(), [error] if atom_is_error(error)), "{:?}", quoted[0]);
        // A binder which no later type mentions names nothing to check.
        runner.run(SExprParser::new("
            (: later-lazy (-> Nat))
            (: bump-later (-> R))
            (= (bump-later) (let $u (add-atom &self (= (later-lazy) (S Z))) ok))
            (: ignore-after (-> R (: $n Nat) R))
            (= (ignore-after $r $n) ok)
        ")).unwrap();
        let ignored = runner.run(SExprParser::new("!(ignore-after (bump-later) (later-lazy))")).unwrap();
        assert_eq!(ignored, vec![vec![sym!("ok")]]);
        // A head computes nothing at a position only where each of its types
        // holds it, and a value the check knew stays a value to check, though
        // it may look like a call.
        runner.run(SExprParser::new("
            (: Poly (-> Atom QB))
            (: Poly (-> Nat Nat))
            (: lazy-d (-> Atom Nat))
            (= (lazy-d (Quote 0)) Z)
            (: bump-d (-> R))
            (= (bump-d) (let $u (add-atom &self (= (lazy-d (Quote 1)) (S Z))) ok))
        ")).unwrap();
        let known = runner.run(SExprParser::new("
            !(get-type (f (Poly (plus Z Z))))
            !(f (Poly (plus Z Z)))
        ")).unwrap();
        assert_eq!(known, vec![vec![expr!("Held" ("Poly" "Z"))], vec![expr!("MkHeld" ("Poly" "Z"))]]);
        let looks = runner.run(SExprParser::new("
            !(use-after (bump-d) (lazy-d (Quote 1)) (MkHeld (lazy-d (Quote 1))))
        ")).unwrap();
        assert!(matches!(looks[0].as_slice(), [error] if atom_is_error(error)), "{:?}", looks[0]);
        // A caller's variable is no unknown of the check's: one which no
        // later type reads keeps its name, and one which a later type reads
        // is unknown, since an earlier argument may give it syntax to compute.
        runner.run(SExprParser::new("!(bind! &empty-arg (new-space))")).unwrap();
        runner.run(SExprParser::new("
            (: trigger-space (-> Atom R))
            (= (trigger-space &empty-arg) ok)
            (: held-space (-> R (: $s Grounded) (Held $s)))
            (= (held-space $r $s) (MkHeld $s))
            (: num-after (-> R (: $x Number) (NumBox $x)))
            (= (num-after $r $x) (MkNumBox $x))
            (: held-after (-> R (: $x Number) (Held $x) R))
            (= (held-after $r $x $h) ok)
        ")).unwrap();
        let callers = runner.run(SExprParser::new("
            !(collapse (held-space (trigger-space $k) $k))
            !(num-after (trigger-sum $k) $k)
            !(get-type (held-after (trigger-sum $k) $k (MkHeld (+ 1 1))))
        ")).unwrap();
        assert!(matches!(callers[0].as_slice(), [Atom::Expression(answers)]
            if matches!(answers.children(), [answer] if !atom_is_error(answer))), "{:?}", callers[0]);
        assert_eq!(callers[1], vec![expr!("MkNumBox" {Number::Integer(2)})]);
        assert_eq!(callers[2], Vec::<Atom>::new());
        // A caller's variable which conversion evaluates at a demand other
        // than the call's is unknown, since an earlier argument may give it a
        // computation whose results depend on the demand.
        runner.run(SExprParser::new("
            (: trigger-any (-> Atom R))
            (= (trigger-any (any-q)) ok)
        ")).unwrap();
        let acquired = runner.run(SExprParser::new("
            !(get-type (box-after (trigger-any $x) $x))
            !(box-after (trigger-any $x) $x)
        ")).unwrap();
        assert!(matches!(acquired[0].as_slice(), [typ] if is_unknown(typ, "Box")), "{:?}", acquired[0]);
        assert_eq!(acquired[1], vec![expr!("MkBox" "b")]);
        // An aliased unknown bound to a space is compared, not matched.
        runner.run(SExprParser::new("!(bind! &has-z (new-space))")).unwrap();
        runner.run(SExprParser::new("
            !(add-atom &has-z Z)
            (: get-via (-> Atom %Undefined%))
            (= (get-via &has-z) Z)
            (: pair-self (-> (: $s %Undefined%) (Held $s) R))
            (= (pair-self $s $h) ok)
        ")).unwrap();
        let aliased = runner.run(SExprParser::new("!(collapse (pair-self (get-via $y) (MkHeld $y)))")).unwrap();
        assert!(matches!(aliased[0].as_slice(), [Atom::Expression(answers)]
            if answers.children().iter().all(atom_is_error)), "{:?}", aliased[0]);
        // An argument is named as the check's bindings make it: a variable
        // which an earlier argument's type gave syntax is that syntax.
        runner.run(SExprParser::new("
            (: hold-then (-> (: $a Atom) (Held $a) (: $b Nat) (Held $b) R))
            (= (hold-then $a $h $b $g) ok)
        ")).unwrap();
        let resolved = runner.run(SExprParser::new("
            !(get-type (hold-then $k (MkHeld (plus Z Z)) $k (MkHeld Z)))
            !(hold-then $k (MkHeld (plus Z Z)) $k (MkHeld Z))
        ")).unwrap();
        assert_eq!(resolved, vec![vec![sym!("R")], vec![sym!("ok")]]);
        // The argument which is the unknown itself needs no binding.
        let itself = runner.run(SExprParser::new("
            !(get-type (pair-self $y (MkHeld $y)))
            !(pair-self $y (MkHeld $y))
        ")).unwrap();
        assert_eq!(itself, vec![vec![sym!("R")], vec![sym!("ok")]]);
        // A variable which a let or a pattern binds may stand for syntax: its
        // name is unknown where a later type reads it.
        runner.run(SExprParser::new("
            (: pass (-> Atom Atom))
            (= (pass $x) $x)
            (: Wrap (-> Number Data))
            (: held-number (-> (: $p Number) (Held $p)))
            (= (held-number $p) (MkHeld $p))
            (: want-sum (-> (Held (+ 1 1)) R))
            (= (want-sum $h) ok)
            (: need-plus (-> (Held (plus Z Z)) R))
            (= (need-plus $h) ok)
        ")).unwrap();
        let captured = runner.run(SExprParser::new("
            !(get-type (let (Wrap $x) (pass (Wrap (+ 1 1))) (want-sum (held-number $x))))
            !(get-type (need-plus (let $x (plus Z Z) (f $x))))
        ")).unwrap();
        assert_eq!(captured, vec![Vec::<Atom>::new(), Vec::<Atom>::new()]);
        // An argument over the pattern's variables which computes nothing is
        // its own value, also under a constructor with a polymorphic type.
        runner.run(SExprParser::new("
            (: List (-> Type Type))
            (: Cons2 (-> $t (List $t) (List $t)))
            (: EqL (-> (List Nat) (List Nat) Type))
            (: ReflL (-> (: $l (List Nat)) (EqL $l $l)))
            (: same-list (-> (: $x Nat) (: $xs (List Nat)) (EqL (Cons2 $x $xs) (Cons2 $x $xs))))
        ")).unwrap();
        let listed = runner.run(SExprParser::new("
            !(get-type (= (same-list $x $xs) (ReflL (Cons2 $x $xs))))
        ")).unwrap();
        assert!(!listed[0].is_empty() && !listed[0].iter().any(atom_is_error), "{:?}", listed[0]);
        // A neutral term must evaluate as the call demands to the value
        // received: a variable which acquires a computation with two values
        // gives no answer at either.
        runner.run(SExprParser::new("
            (: pick-number (-> Number))
            (= (pick-number) 1)
            (= (pick-number) 2)
            (: trigger-pick (-> Atom R))
            (= (trigger-pick (pick-number)) ok)
            (: NumHeld (-> Number Type))
            (: MkNumHeld (-> (: $x Atom) (NumHeld $x)))
            (: use-pick (-> R (: $n Number) (NumHeld $n) R))
            (= (use-pick $r $n $v) ok)
        ")).unwrap();
        let picked = runner.run(SExprParser::new("!(collapse (use-pick (trigger-pick $x) $x (MkNumHeld $x)))")).unwrap();
        assert!(matches!(picked[0].as_slice(), [Atom::Expression(answers)]
            if !answers.children().is_empty() && answers.children().iter().all(atom_is_error)), "{:?}", picked[0]);
        // A domain which is a type variable whose value is a meta-type is
        // evaluated at no demand, so it agrees with no parameter of that
        // meta-type, and its value is unknown.
        runner.run(SExprParser::new("
            (: Tag (-> Type Type))
            (: MkTag (-> (: $t Type) (Tag $t)))
            (: SymBox (-> Symbol Type))
            (: MkSymBox (-> (: $x Symbol) (SymBox $x)))
            (: sym-or-num (-> %Undefined%))
            (= (sym-or-num) q)
            (= (sym-or-num) 42)
            (: trigger-sn (-> Atom R))
            (= (trigger-sn (sym-or-num)) ok)
            (: poly-sym (-> (Tag $t) R (: $x $t) (SymBox $x)))
            (= (poly-sym $tag $r $x) (MkSymBox q))
        ")).unwrap();
        let meta = runner.run(SExprParser::new("
            !(get-type (poly-sym (MkTag Symbol) (trigger-sn $k) $k))
            !(collapse (poly-sym (MkTag Symbol) (trigger-sn $k) $k))
        ")).unwrap();
        assert!(matches!(meta[0].as_slice(), [typ] if is_unknown(typ, "SymBox")), "{:?}", meta[0]);
        assert!(matches!(meta[1].as_slice(), [Atom::Expression(answers)]
            if answers.children() == [expr!("MkSymBox" "q")]), "{:?}", meta[1]);
    }

    #[test]
    fn an_equation_body_shows_its_errors() {
        // A body which no declaration of its head checks is typed on its own,
        // and a mismatch shows the types the declaration gives, not the
        // variables held fixed while the body is checked.
        let space = metta_space("
            (: f (-> Number Number))
            (: Union (-> Type Type Type))
            (= (Union $t1 $t2) $t1)
            (= (Union $t1 $t2) $t2)
            (: random (-> $t1 $t2 (Union $t1 $t2)))
            (: expr-of (-> Expression))
            (: expr-of-number (-> Number Expression))
            (: atom-of-number (-> Number Atom))
            (: A Type)
            (: B Type)
            (: use-b (-> B R))
            (: make-code (-> A Atom))
            (: make-expr (-> A Expression))
            (: Box (-> Type Type))
            (: tag (Box Atom))
            (: make-like (-> (Box $t) A $t))
            (: CodeFn Type)
            (:< CodeFn (-> A Atom))
            (: make-inherited CodeFn)
            (: AliasFn (-> Type))
            (= (AliasFn) (-> A Atom))
            (: make-aliased (AliasFn))
        ");
        let errors = |text: &str| -> Vec<Atom> {
            let types = get_atom_types(&space, &atom(text));
            assert!(!types.is_empty() && types.iter().all(AtomType::is_error), "{}: {:?}", text, types);
            types.into_iter().filter_map(AtomType::into_error).collect()
        };
        errors("(= (rewrite $x) (f $x 1))");
        // A meta-typed result decides the result by the body's kind, and the
        // body, which still runs, is typed as any other body is.
        errors("(= (expr-of) (f 1 1))");
        errors("(= (expr-of-number $x) (f $x 1))");
        errors("(= (atom-of-number $x) (f $x 1))");
        assert!(get_atom_types(&space, &atom("(= (expr-of-number $x) (f $x))")).iter().any(AtomType::is_valid));
        // A result written Atom returns the body as written, without running
        // it, so the body is typed on its own; a result which is Atom only
        // by its variable runs the body.
        assert!(get_atom_types(&space, &atom("(= (make-code $x) (use-b $x))")).iter().any(AtomType::is_valid));
        assert!(get_atom_types(&space, &atom("(= (make-inherited $x) (use-b $x))")).iter().any(AtomType::is_valid));
        assert!(get_atom_types(&space, &atom("(= (make-aliased $x) (use-b $x))")).iter().any(AtomType::is_valid));
        errors("(= (make-expr $x) (use-b $x))");
        errors("(= (make-like tag $x) (use-b $x))");
        let held = |part: &Atom| matches!(part, Atom::Symbol(symbol) if symbol.name().starts_with("held:"));
        assert!(errors("(= (random $a $b) $a)").iter().all(|error| !error.iter().any(held)));
    }

    #[test]
    fn conversion_can_compare_indices_and_select_cases() {
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: zero Nat)
            (= (F-eq $n) (if (== $n 0) Nat Bool))
            (= (F-case $n) (case $n ((0 Nat) ($_ Bool))))
            (: want-eq (-> (F-eq 0) Accepted))
            (: want-case (-> (F-case 0) Accepted))
            (: wrong-branch (-> (F-eq 1) Accepted))
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (want-eq zero))
            !(get-type (want-case zero))
            !(get-type (wrong-branch zero))
        "));
        assert_eq!(result, Ok(vec![vec![sym!("Accepted")], vec![sym!("Accepted")], vec![]]));
    }

    #[test]
    fn conversion_takes_steps_that_hold_for_every_value() {
        // An equation applies to a type with variables when it applies for
        // every value of them and no other one does for some: (plus (S $n) Z)
        // is (S (plus $n Z)), (plus Z $m) is $m, and (plus $n Z) stays.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: Nat Type)
            (: Z Nat)
            (: S (-> Nat Nat))
            (: plus (-> Nat Nat Nat))
            (= (plus Z $m) $m)
            (= (plus (S $k) $m) (S (plus $k $m)))
            (: Equal (-> Nat Nat Type))
            (: Refl (-> (: $x Nat) (Equal $x $x)))
            (: cong-S (-> (Equal $a $b) (Equal (S $a) (S $b))))
            (: plus-zero (-> (: $n Nat) (Equal (plus $n Z) $n)))
            (: plus-assoc (-> (: $n Nat) (: $m Nat) (: $k Nat)
              (Equal (plus (plus $n $m) $k) (plus $n (plus $m $k)))))
            (: Vec (-> Type Nat Type))
            (: Nil (Vec $t Z))
            (: Cons (-> $t (Vec $t $n) (Vec $t (S $n))))
            (: append (-> (Vec $t $n) (Vec $t $m) (Vec $t (plus $n $m))))
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (= (plus-zero (S $n)) (cong-S (plus-zero $n))))
            !(get-type (= (plus-zero (S $n)) (Refl (S Z))))
            !(get-type (= (plus-zero $n) (Refl $n)))
            !(get-type (= (append Nil $ys) $ys))
            !(get-type (= (append (Cons $x $xs) $ys) (Cons $x (append $xs $ys))))
            !(get-type (= (append (Cons $x $xs) $ys) (append $xs $ys)))
            !(get-type (= (plus-assoc (S $n) $m $k) (cong-S (plus-assoc $n $m $k))))
        "));
        let typed = vec![ATOM_TYPE_UNDEFINED];
        assert_eq!(result, Ok(vec![typed.clone(), vec![], vec![], typed.clone(), typed.clone(), vec![], typed]));
    }

    #[test]
    fn conversion_neither_decides_by_text_nor_discards_a_computation() {
        // Two evaluations of a computation that branches may differ, even when
        // they are written alike; an Atom parameter holds the syntax. A computation
        // may not be dropped: running it could print, give nothing or not end.
        // A symbol spelled like a held variable keeps its meaning.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: Nat Type)
            (: Z Nat)
            (: S (-> Nat Nat))
            (= (pick Z) True)
            (= (pick Z) False)
            (= (pick (S $n)) True)
            (= (Eq2 $n) (if (== (pick $n) (pick $n)) Nat Bool))
            (: Same (-> Atom Atom Type))
            (= (Same $x $y) (if-equal $x $y Nat Bool))
            (= (K $a $b) $a)
            (= (Dec Z) Nat)
            (= (Dec (S $n)) (let $_ (println! $n) Nat))
            (= (H held:a held:b) (if (== held:a held:b) Nat Bool))
            (: eq2 (-> (: $n Nat) (Eq2 $n)))
            (: same (-> (: $a Nat) (Same $a $a)))
            (: dropped (-> (: $n Nat) (K Nat (Dec $n))))
            (: spelled (-> (H held:a held:b) Accepted))
            (: z Nat)
            (: b Bool)
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (= (eq2 $n) z))
            !(get-type (= (same $a) z))
            !(get-type (= (dropped $n) z))
            !(get-type (spelled b))
        "));
        let typed = vec![ATOM_TYPE_UNDEFINED];
        assert_eq!(result, Ok(vec![vec![], typed, vec![], vec![sym!("Accepted")]]));
    }

    #[test]
    fn a_held_index_can_require_two_independent_evaluations() {
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: Nat Type) (: Bool Type) (: zero Nat)
            (: tag (Tag (Choice)))
            (= (Choice) 1) (= (Choice) 2)
            (: eager (-> Atom Type))
            (= (eager $x) (if (== $x $x) Nat Bool))
            (: compare-results (-> Number Number Type))
            (= (compare-results $x $y) (if-equal $x $y Nat Bool))
            (: through-values (-> Atom Type))
            (= (through-values $x) (compare-results $x $x))
            (: through-syntax (-> Atom Type))
            (= (through-syntax $x) (if-equal $x $x Nat Bool))
            (: eager-first (-> (eager $b) (Tag $b) Accepted))
            (: eager-last (-> (Tag $b) (eager $b) Accepted))
            (: values-first (-> (through-values $b) (Tag $b) Accepted))
            (: values-last (-> (Tag $b) (through-values $b) Accepted))
            (: syntax-first (-> (through-syntax $b) (Tag $b) Accepted))
            (: syntax-last (-> (Tag $b) (through-syntax $b) Accepted))
            !(get-type (eager-first zero tag))
            !(get-type (eager-last tag zero))
            !(get-type (values-first zero tag))
            !(get-type (values-last tag zero))
            !(get-type (syntax-first zero tag))
            !(get-type (syntax-last tag zero))
        "));
        assert_eq!(result, Ok(vec![vec![], vec![], vec![], vec![],
            vec![sym!("Accepted")], vec![sym!("Accepted")]]));
    }

    #[test]
    fn suspended_evaluations_survive_once_each() {
        let space = metta_space("
            (= (ChoiceAt True) 1)
            (= (ChoiceAt True) 2)
            (= (KeepFirst $x $y) $x)
            (= (Copy $x) (Pair $x $x))
        ");
        let discarded = atom("(KeepFirst (ChoiceAt $b) (ChoiceAt $b))");
        let duplicated = atom("(Copy (ChoiceAt $b))");
        assert_eq!(reduce_type(&space, &discarded), discarded);
        assert_eq!(reduce_type(&space, &duplicated), duplicated);
    }

    #[test]
    fn conversion_decides_nothing_about_variables() {
        // (F $b) has no value before $b is known: no step may decide anything
        // about $b, so neither == nor case nor a choice of equations makes it
        // Bool, though (F False) is Bool and (F True) is Nat.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: Tag (-> Bool Type))
            (: zero Nat)
            (: tagT (Tag True))
            (= (F-eq $x) (if (== $x True) Nat Bool))
            (= (F-case $x) (case $x ((True Nat) ($_ Bool))))
            (= (G True) Nat)
            (= (G $x) Bool)
            (: eq-first (-> (F-eq $b) (Tag $b) Accepted))
            (: eq-last (-> (Tag $b) (F-eq $b) Accepted))
            (: case-first (-> (F-case $b) (Tag $b) Accepted))
            (: g-first (-> (G $b) (Tag $b) Accepted))
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (eq-first False tagT))
            !(get-type (eq-last tagT False))
            !(get-type (eq-last tagT zero))
            !(get-type (case-first False tagT))
            !(get-type (g-first False tagT))
        "));
        assert_eq!(result, Ok(vec![vec![], vec![], vec![sym!("Accepted")], vec![], vec![]]));
    }

    #[test]
    fn conversion_leaves_the_arguments_of_an_unknown_head() {
        // ($F (plus Z Z)) is not ($F Z): $F may be a constructor which holds
        // its argument, as Held does.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: Nat Type)
            (: Z Nat)
            (: plus (-> Nat Nat Nat))
            (= (plus Z $m) $m)
            (: Held (-> Atom Type))
            (: MkHeld (-> (: $x Atom) (Held $x)))
            (: take-family (-> ($F (plus Z Z)) Accepted))
            !(get-type (take-family (MkHeld Z)))
            !(get-type (take-family (MkHeld (plus Z Z))))
        "));
        assert_eq!(result, Ok(vec![vec![], vec![sym!("Accepted")]]));
    }

    #[test]
    fn conversion_keeps_the_arguments_a_family_holds() {
        // A family whose evaluation has two results has no normal form, and
        // its parts are reduced, but not the argument it holds:
        // (Held (plus Z Z)) is not (Held Z).
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: R Type)
            (: A Type)
            (: B Type)
            (: Nat Type)
            (: Z Nat)
            (: plus (-> Nat Nat Nat))
            (= (plus Z $m) $m)
            (: Held (-> Atom Type))
            (= (Held $x) A)
            (= (Held $x) B)
            (: MkHeld (-> (: $x Atom) (Held $x)))
            (: want-z (-> (Held Z) R))
            !(get-type (MkHeld (plus Z Z)))
            !(get-type (want-z (MkHeld (plus Z Z))))
            !(get-type (want-z (MkHeld Z)))
        "));
        assert_eq!(result, Ok(vec![vec![expr!("Held" ("plus" "Z" "Z"))], vec![], vec![sym!("R")]]));
        // Nor is the head of a type reduced on its own: it decides which
        // arguments are held.
        let result = runner.run(SExprParser::new("
            (: S (-> Nat Nat))
            (: pick-nat (-> Nat))
            (= (pick-nat) Z)
            (= (pick-nat) (S Z))
            (= (held-head) Held)
            (: MkT (-> (: $x Atom) ((held-head) $x)))
            !(get-type (MkT (pick-nat)))
        "));
        assert_eq!(result, Ok(vec![vec![expr!(("held-head") ("pick-nat"))]]));
    }

    #[test]
    fn a_neutral_name_converts_to_the_value_received() {
        // A variable which a later type mentions where its parameter's type
        // is the position's domain keeps its name for the check. When the call
        // runs, the later type is (Vec b), at the value received, to which the
        // witness's (Vec (pick)) does not convert, so the call gives errors
        // only, as the call with b does.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: R Type)
            (: ok R)
            (: QA Type)
            (: QB Type)
            (: q QA)
            (: b QB)
            (: A Type)
            (: B Type)
            (: pick (-> %Undefined%))
            (= (pick) q)
            (= (pick) b)
            (: trigger (-> Atom R))
            (= (trigger (pick)) ok)
            (: Vec (-> QB Type))
            (= (Vec $x) A)
            (= (Vec $x) B)
            (: MkVec (-> (: $x Atom) (Vec $x)))
            (: use (-> R (: $n QB) (Vec $n) R))
            (: got (-> Atom Atom R))
            (= (use $r $n $v) (got $n $v))
        ")).unwrap();
        let free = runner.run(SExprParser::new("!(collapse (use (trigger $x) $x (MkVec $x)))")).unwrap();
        assert!(matches!(free[0].as_slice(), [Atom::Expression(answers)]
            if !answers.children().is_empty() && answers.children().iter().all(atom_is_error)), "{:?}", free[0]);
        let given = runner.run(SExprParser::new("!(get-type (use (trigger (pick)) b (MkVec (pick))))")).unwrap();
        assert_eq!(given, vec![vec![]]);
        // A function whose result type is Atom passes (g-qb) on unevaluated:
        // the witness's (Box (f-atom)) is checked at (Box (g-qb)), the type at
        // the value received, and conversion takes the two apart.
        runner.run(SExprParser::new("
            (: f-atom (-> Atom))
            (= (f-atom) (g-qb))
            (: g-qb (-> QB))
            (= (g-qb) b)
            (: trigger-f (-> Atom R))
            (= (trigger-f (f-atom)) ok)
            (: Box (-> QB Type))
            (: MkBox (-> (: $x Atom) (Box $x)))
            (: use-box (-> R (: $n QB) (Box $n) R))
            (= (use-box $r $n $v) (got $n $v))
        ")).unwrap();
        let passed_on = runner.run(SExprParser::new("!(collapse (use-box (trigger-f $x) $x (MkBox $x)))")).unwrap();
        assert!(matches!(passed_on[0].as_slice(), [Atom::Expression(answers)]
            if !answers.children().is_empty() && answers.children().iter().all(atom_is_error)), "{:?}", passed_on[0]);
        // A domain which is the type Empty is a demand like any other.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: R Type)
            (: ok R)
            (: Empty Type)
            (: z Empty)
            (: get (-> Empty))
            (= (get) z)
            (: trigger (-> Atom R))
            (= (trigger (get)) ok)
            (: Vec (-> Empty Type))
            (: MkVec (-> (: $x Atom) (Vec $x)))
            (: fb (-> R (: $n Empty) (Vec $n)))
            (= (fb $r $n) (MkVec $n))
            !(fb (trigger $x) $x)
            !(fb (trigger (get)) (get))
        "));
        assert_eq!(result, Ok(vec![vec![expr!("MkVec" "z")], vec![expr!("MkVec" "z")]]));
    }

    #[test]
    fn later_types_take_the_values_received() {
        // A later argument is checked at the values received before it, and
        // the result type must have one normal form at the values and at the
        // names: a term's normal form may depend on the type it occurs in.
        fn errors_only(results: &[Vec<Atom>]) -> bool {
            matches!(results[0].as_slice(), [Atom::Expression(answers)]
                if !answers.children().is_empty() && answers.children().iter().all(atom_is_error))
        }
        // A type check nested in conversion compares types as written:
        // (calc b) is q when called, but not in (Vec (calc b)).
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: R Type)
            (: ok R)
            (: got (-> Atom Atom R))
            (: B Type)
            (: Q Type)
            (: Alias (-> Type))
            (= (Alias) B)
            (: b B)
            (: q Q)
            (: calc (-> (Alias) Q))
            (= (calc $x) q)
            (: trigger (-> Atom R))
            (= (trigger (calc b)) ok)
            (: Vec (-> Q Type))
            (: MkVec (-> (: $x Atom) (Vec $x)))
            (: use (-> R (: $n Q) (Vec $n) R))
            (= (use $r $n $v) (got $n $v))
        ")).unwrap();
        let nested = runner.run(SExprParser::new("!(collapse (use (trigger $x) $x (MkVec $x)))")).unwrap();
        assert!(errors_only(&nested), "{:?}", nested);
        // A witness evaluated already, which metta returns as it is, is
        // checked against the type at the value received too.
        let evaluated = runner.run(SExprParser::new("!(collapse (let $w (MkVec (calc b)) (use (trigger $x) $x $w)))")).unwrap();
        assert!(errors_only(&evaluated), "{:?}", evaluated);
        // The demand chooses the overload: (pick (+ 1 1)) is b at no demand
        // and in the call, but q in (Vec (pick (+ 1 1))).
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: R Type)
            (: ok R)
            (: got (-> Atom Atom R))
            (: QB Type)
            (: Alias (-> Type))
            (= (Alias) QB)
            (: b (Alias))
            (: b QB)
            (: q QB)
            (: pick (-> Atom (Alias)))
            (: pick (-> Number QB))
            (= (pick (+ 1 1)) b)
            (= (pick 2) q)
            (: trigger (-> Atom R))
            (= (trigger (pick (+ 1 1))) ok)
            (: Vec (-> QB Type))
            (: MkVec (-> (: $x Atom) (Vec $x)))
            (: use (-> R (: $n QB) (Vec $n) R))
            (= (use $r $n $v) (got $n $v))
        ")).unwrap();
        let overloaded = runner.run(SExprParser::new("!(collapse (use (trigger $x) $x (MkVec $x)))")).unwrap();
        assert!(errors_only(&overloaded), "{:?}", overloaded);
        // The result type too: a caller which took (Vec (pick)) for the
        // result must not get a value of (Vec b).
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: R Type)
            (: ok R)
            (: QA Type)
            (: QB Type)
            (: q QA)
            (: b QB)
            (: A Type)
            (: B Type)
            (: pick (-> %Undefined%))
            (= (pick) q)
            (= (pick) b)
            (: trigger (-> Atom R))
            (= (trigger (pick)) ok)
            (: Vec (-> QB Type))
            (= (Vec $x) A)
            (= (Vec $x) B)
            (: MkVec (-> (: $x Atom) (Vec $x)))
            (: fb (-> R (: $n QB) (Vec $n)))
            (= (fb $r $n) (MkVec $n))
            (: pair-with (-> (Vec $e) (Vec $e) R))
            (= (pair-with $u $v) ok)
            (: fc (-> R (: $n QB) (Vec $n)))
            (= (fc $r $n) (MkVec (pick)))
        ")).unwrap();
        let result = runner.run(SExprParser::new("!(collapse (pair-with (fb (trigger $x) $x) (MkVec $x)))")).unwrap();
        assert!(errors_only(&result), "{:?}", result);
        // The interpreter checks a result against the result type at the name,
        // and the check that type against the type at the value: a body whose
        // result does not follow its type is refused as with b written.
        let unfollowed = runner.run(SExprParser::new("!(collapse (fc (trigger $x) $x))")).unwrap();
        assert!(errors_only(&unfollowed), "{:?}", unfollowed);
        // A computation the type check of a call makes: (id-v (MkVec Z)) is Z
        // when called, but in (Box (id-v (MkVec Z))) (Vec Z) is compared with
        // (Vec (plus Z Z)) as written.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: Nat Type)
            (: Z Nat)
            (: plus (-> Nat Nat Nat))
            (= (plus Z $y) $y)
            (: Vec (-> Nat Type))
            (: MkVec (-> (: $n Nat) (Vec $n)))
            (: Box (-> Nat Type))
            (: MkBox (-> (: $n Atom) (Box $n)))
            (: R Type)
            (: ok R)
            (: Show (-> Atom Atom R))
            (: id-v (-> (Vec (plus Z Z)) Nat))
            (= (id-v $v) Z)
            (: trigger-idv (-> Atom R))
            (= (trigger-idv (id-v (MkVec Z))) ok)
            (: use-box (-> R (: $n Nat) (Box $n) R))
            (= (use-box $r $n $b) (Show $n $b))
        ")).unwrap();
        let checked = runner.run(SExprParser::new("!(collapse (use-box (trigger-idv $x) $x (MkBox $x)))")).unwrap();
        assert!(errors_only(&checked), "{:?}", checked);
        // A type which mentions two binders named by neutral terms is checked
        // at both values received: (T s s), (T b s) and (T s b) are A, while
        // (T b b), the type at the values, is B.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: R Type)
            (: ok R)
            (: QB Type)
            (: A Type)
            (: B Type)
            (: Alias (-> Type))
            (= (Alias) QB)
            (: b (Alias))
            (: b QB)
            (: q QB)
            (: pick (-> Atom (Alias)))
            (: pick (-> Number QB))
            (= (pick (+ 1 1)) b)
            (= (pick 2) q)
            (: trigger (-> Atom R))
            (= (trigger (pick (+ 1 1))) ok)
            (: T (-> QB QB Type))
            (= (T b b) B)
            (= (T b q) A)
            (= (T q b) A)
            (= (T q q) A)
            (: MkT (-> (: $x Atom) (: $y Atom) (T $x $y)))
            (: use-two (-> R (: $x QB) (: $y QB) (T $x $y) R))
            (: got-two (-> Atom Atom Atom R))
            (= (use-two $r $x $y $w) (got-two $x $y $w))
            (: trigger-two (-> Atom Atom R))
            (= (trigger-two (pick (+ 1 1)) (pick (+ 1 1))) ok)
        ")).unwrap();
        let both = runner.run(SExprParser::new("
            !(collapse (use-two (trigger $k) $k $k (MkT $k $k)))
            !(collapse (use-two (trigger-two $k $j) $k $j (MkT $k $j)))
        ")).unwrap();
        assert!(errors_only(&both[0..1]), "{:?}", both[0]);
        assert!(errors_only(&both[1..2]), "{:?}", both[1]);
        let evaluated = runner.run(SExprParser::new(
            "!(collapse (let $w (MkT (pick (+ 1 1)) (pick (+ 1 1))) (use-two (trigger $k) $k $k $w)))")).unwrap();
        assert!(errors_only(&evaluated), "{:?}", evaluated);
    }

    #[test]
    fn pending_arrow_comparisons_keep_local_indices_rigid() {
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: Nat Type)
            (: Z Nat)
            (: Equal (-> Nat Nat Type))
            (: Id (-> Nat Nat))
            (= (Id $n) $n)
            (: indexed (-> (: $n Nat) (Equal (Id $n) (Id $n))))
            (: constant (-> (-> (: $m Nat) (Equal Z Z)) Bool))
            (: escape (-> (-> (: $m Nat) (Equal $t $t)) $t))
            (: alpha (-> (-> (: $m Nat) (Equal (Id $m) (Id $m))) Bool))
            !(get-type (constant indexed))
            !(get-type (escape indexed))
            !(get-type (alpha indexed))
        "));
        assert_eq!(result, Ok(vec![vec![], vec![], vec![sym!("Bool")]]));
    }

    #[test]
    fn pending_arrow_uses_later_free_index_without_opening_local_binder() {
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: Nat Type)
            (: Z Nat)
            (: Equal (-> Atom Atom Type))
            (: F (-> Bool Atom Type))
            (: Tag (-> Bool Type))
            (: tagF (Tag False))
            (= (F True $x) (Equal $x $x))
            (= (F False $x) (Equal $x $x))
            (: proof (-> (: $x Nat) (F True $x)))
            (: first (-> (-> (: $y Nat) (F $b $y)) (Tag $b) Symbol))
            (: last (-> (Tag $b) (-> (: $y Nat) (F $b $y)) Symbol))
            (= (first $p $t) yes)
            (= (last $t $p) yes)
            !(get-type (first proof tagF))
            !(get-type (last tagF proof))
            !(first proof tagF)
            !(last tagF proof)
        "));
        assert_eq!(result, Ok(vec![vec![sym!("Symbol")], vec![sym!("Symbol")],
            vec![sym!("yes")], vec![sym!("yes")]]));
    }

    #[test]
    fn pending_equalities_use_only_their_branch_context_and_keep_the_result_index() {
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: Nat Type)
            (: R (-> Atom Bool Type))
            (: Tag (-> Bool Type))
            (: F (-> Bool Type))
            (= (F True) Nat)
            (= (F False) Bool)
            (: value (-> Number Nat))
            (: value (-> Bool Bool))
            (: matching (-> Number (Tag True)))
            (: matching (-> Bool (Tag False)))
            (: crossed (-> Number (Tag False)))
            (: crossed (-> Bool (Tag True)))
            (: first (-> (: $x Atom) (F $b) (Tag $b) (R $x $b)))
            (: last (-> (: $x Atom) (Tag $b) (F $b) (R $x $b)))
            !(get-type (first $i (value $arg) (matching $arg)))
            !(get-type (last $i (matching $arg) (value $arg)))
            !(get-type (first $i (value $arg) (crossed $arg)))
            !(get-type (last $i (crossed $arg) (value $arg)))
        ")).unwrap();
        let both = vec![expr!("R" i {hyperon_atom::gnd::bool::Bool(true)}),
            expr!("R" i {hyperon_atom::gnd::bool::Bool(false)})];
        assert_eq_no_order!(result[0].clone(), both.clone());
        assert_eq_no_order!(result[1].clone(), both);
        assert!(result[2].is_empty() && result[3].is_empty());
    }

    #[test]
    fn a_dependent_argument_keeps_its_written_index_and_error_position() {
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        let result = runner.run(SExprParser::new("
            (: Nat Type)
            (: R (-> Atom Bool Type))
            (: Tag (-> Bool Type))
            (: ByForm (-> Bool Atom Type))
            (= (ByForm True (+ 1 1)) Nat)
            (= (ByForm False (+ 1 1)) Bool)
            (= (ByForm True 2) Bool)
            (: zero Nat)
            (: tagT (Tag True))
            (: tagF (Tag False))
            (: first (-> (: $x Atom) (ByForm $b $x) (Tag $b) (R $x $b)))
            (: last (-> (: $x Atom) (Tag $b) (ByForm $b $x) (R $x $b)))
            !(get-type (first (+ 1 1) zero tagT))
            !(get-type (last (+ 1 1) tagT zero))
            !(first (+ 1 1) zero tagF)
            !(last (+ 1 1) tagF zero)
        ")).unwrap();
        let expected = SExprParser::new("(R (+ 1 1) True)")
            .parse(&runner.tokenizer().borrow()).unwrap().unwrap();
        assert_eq!(result[0], vec![expected.clone()]);
        assert_eq!(result[1], vec![expected]);
        for (error, position) in result[2..].iter().zip([2, 3]) {
            assert!(matches!(error.as_slice(), [Atom::Expression(e)] if
                matches!(e.children(), [op, _, Atom::Expression(reason)] if *op == ERROR_SYMBOL
                    && matches!(reason.children(), [op, index, _, _] if *op == BAD_ARG_TYPE_SYMBOL
                        && index.as_gnd::<Number>() == Some(&Number::Integer(position))))),
                "{error:?}");
        }
    }

    #[test]
    fn conversion_discards_deep_abandoned_frames() {
        for (terminal, typ) in [
            ("(chain (eval (add-atom &self touched)) $_ (return Nat))", "(Deep 11000)"),
            ("(superpose-bind ())", "(Deep 11000)"),
            ("(return Nat)", "(Loop)"),
        ] {
            let runner = Metta::new(Some(EnvBuilder::test_env()));
            let program = format!("
                (: zero Nat)
                (= (Loop) (Loop))
                (= (Deep $n)
                    (function
                        (unify $n 0
                            {terminal}
                            (chain (eval (- $n 1)) $m
                                (chain (eval (Deep $m)) $answer (return $answer))))))
                (: take (-> {typ} Symbol))
                !(get-type (take zero))
                !(match &self touched unexpected)
            ");
            assert_eq!(runner.run(SExprParser::new(&program)), Ok(vec![vec![], vec![]]));
        }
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
        let results = {
            let runner = Metta::new(Some(EnvBuilder::test_env()));
            runner.run(SExprParser::new(program)).unwrap()
        };
        assert_eq!(typings(&results[0]), vec!["(R False)", "(R True)"]);
        assert_eq!(typings(&results[1]), vec!["(R False)", "(R True)"]);
    }

    #[test]
    fn arguments_that_each_bind_what_the_other_waits_for() {
        // The first argument binds $a and leaves (G $b) waiting; the second
        // binds $b and leaves (G $a) waiting. Both are decided at the end,
        // in either order of the parameters.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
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
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (both left right))
            !(get-type (both-swapped right left))
        ")).unwrap();
        let typings: Vec<Vec<String>> = result.iter().map(|r| r.iter().map(|t| t.to_string()).collect()).collect();
        assert_eq!(typings, vec![vec!["(R2 True False)"], vec!["(R2 True False)"]]);
    }

    #[test]
    fn argument_order_does_not_decide_typability() {
        // (F-eq $b) is known only after the second argument binds $b. The
        // call is well typed in either order; an ill-typed call is refused.
        let runner = Metta::new(Some(EnvBuilder::test_env()));
        runner.run(SExprParser::new("
            (: Tag (-> Bool Type))
            (: zero Nat)
            (: tagT (Tag True))
            (= (F-eq $x) (if (== $x True) Nat Bool))
            (: eq-first (-> (F-eq $b) (Tag $b) Accepted))
            (: eq-last (-> (Tag $b) (F-eq $b) Accepted))
            (= (eq-first $v $t) first)
            (= (eq-last $t $v) last)
        ")).unwrap();
        let result = runner.run(SExprParser::new("
            !(get-type (eq-first zero tagT))
            !(get-type (eq-last tagT zero))
            !(get-type (eq-first False tagT))
            !(eq-first zero tagT)
            !(eq-last tagT zero)
        "));
        assert_eq!(result, Ok(vec![vec![sym!("Accepted")], vec![sym!("Accepted")], vec![],
            vec![sym!("first")], vec![sym!("last")]]));
    }

    #[test]
    fn equation_and_let_contexts_agree_up_to_conversion() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (= (AliasNat) Nat)
            (: a-alias (AliasNat))
            (: idNat (-> Nat Nat))
            (: idBool (-> Bool Bool))
            (: conv-eq-fn (-> (AliasNat) Nat))
            (: wrong (-> (AliasNat) Bool))
        ");
        let types = |text: &str| get_atom_types(&space, &atom(text));
        assert!(types("(= (conv-eq-fn $x) (idNat $x))").iter().any(AtomType::is_valid));
        assert_eq!(types("(let $v a-alias (idNat $v))"), vec![typ_app!(Nat)]);
        assert!(types("(= (wrong $x) (idBool $x))").iter().all(AtomType::is_error));
        assert!(types("(let $v a-alias (idBool $v))").iter().all(AtomType::is_error));
    }

    #[test]
    fn sibling_argument_contexts_agree_up_to_conversion() {
        let space = metta_space("
            (= (AliasNat) Nat)
            (: needAlias (-> (AliasNat) Nat))
            (: needNat (-> Nat Nat))
            (: needBool (-> Bool Nat))
            (: pair2 (-> Nat Nat Bool))
            (: unchecked (-> %Undefined% %Undefined% Bool))
        ");
        for head in ["pair2", "unchecked"] {
            let compatible = atom(&format!("({head} (needAlias $x) (needNat $x))"));
            assert_eq!(get_atom_types(&space, &compatible), vec![typ_app!(Bool)]);
            let conflict = atom(&format!("({head} (needNat $x) (needBool $x))"));
            assert!(get_atom_types(&space, &conflict).iter().all(AtomType::is_error));
        }
    }

    #[test]
    fn tuple_contexts_reconcile_or_report_a_type_error() {
        let space = metta_space("
            (= (AliasNat) Nat)
            (: needAlias (-> (AliasNat) Nat))
            (: needNat (-> Nat Nat))
            (: needBool (-> Bool Nat))
        ");
        let types = |text: &str| get_atom_types(&space, &atom(text));
        assert_eq!(types("((needAlias $x) (needNat $x))"), vec![typ!((Nat Nat))]);
        for conflict in ["((needNat $x) (needBool $x))",
                          "((needNat $x) ((needNat $x) (needBool $x)))"] {
            let result = types(conflict);
            assert_eq!(result.len(), 1);
            assert!(result[0].is_error());
        }
        assert_eq!(types("(unknown-head unknown-argument)"), vec![AtomType::undefined()]);
    }

    #[test]
    fn a_variable_head_may_be_applied() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: A Type) (: B Type)
            (: M (-> Type Type))
            (: mkM (-> $T (M $T)))
            (: bind (-> (M $T) (-> $T $U) (M $U)))
            (: twice (-> (-> Number) Number))
            (: swap (-> ($a $b) ($b $a)))
            (: needA (-> A B))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // A function passed as a variable is applied in the body.
        assert!(valid("(= (bind (mkM $val) $func) (mkM ($func $val)))"));
        assert!(valid("(= (twice $f) (+ ($f) ($f)))"));
        // A variable whose type is a type variable held fixed is not a function.
        assert!(valid("(= (swap ($x $y)) ($y $x))"));
        assert!(!valid("(= (swap ($x $y)) ($x $y))"));
        // A non-function use refutes the application reading.
        assert!(!valid("(= (twice $f) (needA $f))"));
        // A variable applied to itself has an unknown result.
        assert!(valid("(= (twice $f) (+ ($f $f) 1))"));
    }

    #[test]
    fn meta_typed_results_and_atom_values_match_as_arguments_do() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Z Nat)
            (: pair (-> Expression))
            (: five (-> Expression))
            (: anything (-> Atom))
            (: needNat (-> Nat Bool))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // An expression is an Expression, and a number is not.
        assert!(valid("(= (pair) (1 2))"));
        assert!(!valid("(= (five) 5)"));
        // A value of type Atom matches any type.
        assert_eq!(get_atom_types(&space, &atom("(needNat (anything))")), vec![typ_app!(Bool)]);
    }

    #[test]
    fn an_equation_on_data_with_variables_is_not_checked() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: A Type) (: B Type) (: C Type)
            (: a A) (: b B) (: c C)
            (: M (-> Type Type))
            (: mkM (-> $T (M $T)))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // Applying data, as a monad's bind written as a tuple, rewrites data.
        assert!(valid("(= ((mkM $val) $func) (mkM ($func $val)))"));
        // A ground tuple is still checked.
        assert!(!valid("(= (a b) c)"));
    }

    #[test]
    fn data_passed_to_a_meta_typed_parameter_constrains_nothing() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: A Type) (: B Type)
            (: needA (-> A B))
            (: needB (-> B B))
            (: quoted (-> Atom Atom Bool))
            (: f (-> A Bool))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // Unevaluated arguments are data: their variables' uses do not meet.
        assert!(valid("(quoted (needA $x) (needB $x))"));
        assert!(valid("(quoted ($p $x $y) ($p $y))"));
        assert!(valid("(= (f $x) (quoted ($x $x) ($x)))"));
    }

    #[test]
    fn a_free_variable_in_a_checked_value_is_unknown() {
        // At run time a free variable is unknown data: comparing it with a
        // term which contains it is not a type error, as it is statically.
        let metta = Metta::new(Some(EnvBuilder::test_env()));
        let result = metta.run(SExprParser::new("
            (: f (-> A B C))
            (: g (-> C D))
            !(if (== $x ($x $y)) yes no)
            !(get-type (== $x ($x $y)))
            !(g (f $z $z))
        "));
        assert_eq!(result, Ok(vec![vec![sym!("no")], vec![], vec![expr!("g" ("f" z z))]]));
    }

    #[test]
    fn a_meta_type_parameter_leaves_a_variable_unchecked() {
        // A meta-type is a kind of atom, which a pattern variable has only
        // once it is bound: its use does not refute the variable's type.
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Z Nat)
            (: needNat (-> Nat Nat))
            (: takes-expression (-> Expression Nat))
            (: takes-grounded (-> Grounded Nat))
            (: f (-> Nat Nat))
            (: g (-> Nat Nat))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        assert!(valid("(= (f $x) (takes-expression $x))"));
        assert!(valid("(= (g $x) (needNat (takes-grounded $x)))"));
        // An argument which is not a variable keeps its kind check.
        assert!(!valid("(takes-expression Z)"));
    }

    #[test]
    fn an_equation_error_names_the_conflicting_variable_type() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Z Nat) (: S (-> Nat Nat))
            (: Equal (-> $t $t Type))
            (: Refl (-> (: $x $t) (Equal $x $x)))
            (: cong-S (-> (Equal $a $b) (Equal (S $a) (S $b))))
        ");
        // The declaration lets `$a` have any type, and the body needs `Nat`.
        let types = get_atom_types(&space, &atom("(= (cong-S (Refl $a)) (Refl (S $a)))"));
        assert_eq!(types.len(), 1);
        let error = types[0].clone().into_error_unchecked();
        let reason = &TryInto::<&ExpressionAtom>::try_into(&error).unwrap().children()[2];
        let [_, _, in_pattern, in_body] = TryInto::<&ExpressionAtom>::try_into(reason).unwrap().children() else { panic!() };
        assert!(matches!(in_pattern, Atom::Variable(_)));
        assert_eq!(in_body, &sym!("Nat"));
    }

    #[test]
    fn an_equation_error_shows_the_type_its_body_computes() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Z Nat)
            (: should-be-invalid (-> (-> Nat Nat) ((-> Nat Nat) Nat)))
        ");
        // The pattern gives `$f` the type `(-> Nat Nat)`, so the body
        // computes a `Nat`, the type the error shows.
        let reasons: Vec<Atom> = get_atom_types(&space, &atom("(= (should-be-invalid $f) ($f Z))"))
            .into_iter().filter(|typ| typ.is_error())
            .map(|typ| {
                let error = typ.into_error_unchecked();
                TryInto::<&ExpressionAtom>::try_into(&error).unwrap().children()[2].clone()
            })
            .collect();
        assert!(reasons.contains(&atom("(BadArgType 2 ((-> Nat Nat) Nat) Nat)")), "{:?}", reasons);
    }

    #[test]
    fn a_head_typed_by_a_dependent_alias_applies_and_runs() {
        let metta = Metta::new(Some(EnvBuilder::test_env()));
        let result = metta.run(SExprParser::new("
            !(pragma! type-check auto)
            (: Nat Type) (: Z Nat)
            (: Equal (-> Nat Nat Type))
            (: Refl (-> (: $x Nat) (Equal $x $x)))
            (= (DepEndo $t) (-> (: $x $t) (Equal $x $x)))
            (: dep-refl (DepEndo Nat))
            (= (dep-refl $x) (Refl $x))
            !(get-type (dep-refl Z))
            !(dep-refl Z)
        "));
        assert_eq!(result, Ok(vec![vec![Atom::expr([])], vec![expr!("Equal" "Z" "Z")], vec![expr!("Refl" "Z")]]));
    }

    #[test]
    fn a_head_applies_by_its_type_up_to_conversion() {
        let space = metta_space("
            (: Z Nat) (: S (-> Nat Nat))
            (= (Endo $t) (-> $t $t))
            (: succ (Endo Nat))
            (: wrapped (Box Nat))
        ");
        let types = |text: &str| get_atom_types(&space, &atom(text));
        assert_eq!(types("(succ Z)"), vec![typ_app!(Nat)]);
        assert!(types("(succ succ)").iter().all(AtomType::is_error));
        // A type which does not convert to an arrow keeps its tuple reading.
        assert_eq!(types("(wrapped Z)"), vec![typ!(((Box Nat) Nat))]);
    }

    #[test]
    fn failed_tuple_context_keeps_other_typings_available() {
        let space = metta_space("
            (: needNat (-> Nat Nat))
            (: needBool (-> Bool Nat))
            (: either (-> Bool Nat))
            (: either (-> Nat Nat))
            (: ((needNat $p) (needBool $p)) Annotated)
            (: pick (-> Nat Marker))
            (: pick (-> Bool (-> Nat Done)))
        ");
        let types = |text: &str| get_atom_types(&space, &atom(text));
        assert_eq!(types("((needNat $x) (either $x))"), vec![typ!((Nat Nat))]);
        assert_eq!(types("((needNat $x) (needBool $x))"), vec![typ!(Annotated)]);
        assert_eq!(types("((pick $x) (needBool $x))"), vec![typ_app!(Done)]);
    }

    #[test]
    fn let_types_its_pattern_by_its_value() {
        let space = metta_space("
            (: A Type) (: B Type)
            (: a A)
            (: needA (-> A B))
            (: needB (-> B B))
        ");
        // The pattern has the value's type, and the let has the body's type.
        assert_eq!(get_atom_types(&space, &atom("(let $x a (needA $x))")), vec![typ_app!(B)]);
        assert!(get_atom_types(&space, &atom("(let $x a (needB $x))")).iter().all(AtomType::is_error));
        assert_eq!(get_atom_types(&space, &atom("(let* (($x a) ($y (needA $x))) (needB $y))")), vec![typ_app!(B)]);
        assert!(get_atom_types(&space, &atom("(let* (($x a) ($y (needA $x))) (needA $y))")).iter().all(AtomType::is_error));

        // A meta-typed value fits a pattern of its kind, whose variables are unknown.
        let space = metta_space("
            (: A Type) (: B Type)
            (: a A)
            (: needA (-> A B))
            (: parts (-> A Expression))
            (: name (-> A Symbol))
        ");
        assert_eq!(get_atom_types(&space, &atom("(let ($u $v) (parts a) (needA $u))")), vec![typ_app!(B)]);
        assert!(get_atom_types(&space, &atom("(let ($u $v) (name a) (needA $u))")).iter().all(AtomType::is_error));
        assert_eq!(get_atom_types(&space, &atom("(let ($u $v) (parts a) $u)")).iter()
            .map(|typ| typ.as_atom().clone()).collect::<Vec<_>>(), vec![ATOM_TYPE_UNDEFINED]);
    }

    #[test]
    fn tuples_type_their_variables() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: A Type) (: B Type)
            (: a A) (: b B)
            (: needA (-> A B))
            (: needB (-> B B))
            (: swap (-> ($a $b) ($b $a)))
            (: (@kind function) DocKindFunction)
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // A declared row types an expression only when the expression is an instance of it.
        assert!(!get_atom_types(&space, &atom("($u $v)")).contains(&typ!(DocKindFunction)));
        // A tuple of variables has the tuple of their types, refined by their uses.
        assert_eq!(get_atom_types(&space, &atom("((needA $x) $x)")), vec![typ!((B A))]);
        assert!(valid("(swap ($x $y))"));
        assert!(valid("(= (swap ($x $y)) ($y $x))"));
        assert!(!valid("(= (swap ($x $y)) ($x $y))"));
        // A destructuring let types the pattern's parts by the value's.
        assert_eq!(get_atom_types(&space, &atom("(let ($u $v) (a b) (needA $u))")), vec![typ_app!(B)]);
        assert!(!valid("(let ($u $v) (a b) (needB $u))"));
        // A row types an expression only as an instance: ($u $v) is not ($a $a).
        let space = metta_space("(: ($a $a) Same)");
        assert!(!get_atom_types(&space, &atom("($u $v)")).contains(&typ!(Same)));
        assert!(get_atom_types(&space, &atom("($u $u)")).contains(&typ!(Same)));
    }

    #[test]
    fn a_known_callable_head_cannot_type_an_application_as_a_tuple() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Z Nat)
            (: identity (-> Nat Nat))
            (: tag Data)
            (: use-fn (-> (-> Nat Nat) Nat))
            (: use-data (-> Data (Data Nat)))
            (: bad (-> (-> Nat Nat) ((-> Nat Nat) Nat)))
            (: bad-nested (-> (-> Nat Nat) (((-> Nat Nat) Nat) Nat)))
            (: demand-tuple (-> ((-> Nat Nat) Nat) (-> Nat Nat) Done))
            (: alias-id (Endo Nat))
            (= (Endo $t) (-> $t $t))
        ");
        let types = |text: &str| get_atom_types(&space, &atom(text));
        let valid = |text: &str| types(text).iter().any(AtomType::is_valid);
        assert!(valid("(= (use-fn $f) ($f Z))"));
        assert!(valid("(= (use-data $f) ($f Z))"));
        assert!(!valid("(= (bad $f) ($f Z))"));
        assert!(!valid("(= (bad-nested $f) (($f Z) Z))"));
        assert!(!valid("(demand-tuple ($f Z) $f)"));
        assert_eq!(types("(let $f identity ($f Z))"), vec![typ_app!(Nat)]);
        assert_eq!(types("(let $f alias-id ($f Z))"), vec![typ_app!(Nat)]);
        assert_eq!(types("(let $f tag ($f Z))"), vec![typ_app!((Data Nat))]);
    }

    #[test]
    fn a_tuple_supertype_does_not_make_its_head_callable() {
        let space = metta_space("
            (: Z Nat)
            (:< ((-> Nat Nat) Nat) Impossible)
            (:< ($head Nat) GeneralPair)
        ");
        let types = get_atom_types(&space, &atom("($f Z)"));
        assert!(!types.contains(&typ!(Impossible)));
        assert!(types.contains(&typ!(GeneralPair)));
    }

    #[test]
    fn let_is_dependent() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Nat Type) (: Z Nat) (: S (-> Nat Nat))
            (: A Type) (: B Type) (: a A) (: b B)
            (: Refl (-> (: $x $a) (Equal $x $x)))
            (: dep (-> (: $x Nat) (Equal $x $x)))
        ");
        let valid = |text: &str| get_atom_types(&space, &atom(text)).iter().any(AtomType::is_valid);
        // A variable pattern stands for the value in the let's type.
        assert_eq!(get_atom_types(&space, &atom("(let $x Z (Refl $x))")), vec![typ_app!((Equal Z Z))]);
        // Another pattern's variables are unknown in it.
        assert_eq!(get_atom_types(&space, &atom("(let ($u $v) (a b) (Refl $u))")),
            vec![typ_app!((Equal %Undefined% %Undefined%))]);
        // So a let does not let an equation's body escape its declaration.
        assert!(valid("(= (dep $n) (let $m $n (Refl $m)))"));
        assert!(!valid("(= (dep $n) (let $m Z (Refl $m)))"));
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

    #[test]
    fn nested_let_keeps_the_type_of_a_variable_alias() {
        let space = metta_space("(: a A) (: need-a (-> A Result))");
        let term = atom("(let $y a (let $r (let $x $y $x) (need-a $r)))");
        let types = get_atom_types(&space, &term);
        assert_eq!(types.iter().map(AtomType::as_atom).collect::<Vec<_>>(), vec![&atom("Result")]);
    }

    #[test]
    fn repeated_dependent_index_keeps_its_pattern_scope() {
        let space = metta_space("
            (: = (-> $t $t %Undefined%))
            (: Z Nat)
            (: Equal (-> Nat Nat Type))
            (: Refl (-> (: $x Nat) (Equal $x $x)))
            (: trans (-> (Equal $a $b) (Equal $b $c) (Equal $a $c)))
        ");
        let valid = atom("(= (trans (Refl $a) (Refl $a)) (Refl $a))");
        let invalid = atom("(= (trans (Refl $a) (Refl $a)) (Refl Z))");
        for _ in 0..24 {
            assert!(validate_atom(&space, &valid));
            assert!(!validate_atom(&space, &invalid));
        }
    }
}
