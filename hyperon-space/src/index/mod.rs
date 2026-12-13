pub mod storage;
pub mod trie;

pub use trie::{ALLOW_DUPLICATION, NO_DUPLICATION, DuplicationStrategy, AllowDuplication, NoDuplication};
use trie::*;

use hyperon_atom::*;
use hyperon_atom::matcher::{Bindings, BindingsSet, VariableSet};
use hyperon_macros::metta_const;

use std::fmt::{Debug, Display};
use std::borrow::Cow;

// TODO: should we duplicate structure for an owned and borrowed cases to eliminate Cow
#[derive(PartialEq, Debug)]
enum AtomToken<'a> {
    Atom(Cow<'a, Atom>),
    StartExpr(Option<&'a Atom>, usize), // atom is required to match custom entries from index
}

#[derive(Default, Debug, Clone)]
enum AtomIterState<'a> {
    /// Start from a Symbol, Variable or Grounded
    StartSingle(Cow<'a, Atom>),
    /// Start from Expression atom
    StartExpression(Cow<'a, Atom>, usize),

    /// Iterate via Expression recursively
    Iterate {
        /// Expression to iterate
        expr: Cow<'a, ExpressionAtom>,
        /// Current index
        idx: usize,
        /// Next state to apply after end of the expression
        next: Box<AtomIterState<'a>>
    },

    #[default]
    /// End of iterator
    End,
}

#[derive(Debug, Clone)]
struct AtomIter<'a> {
    state: AtomIterState<'a>,
}

impl<'a> AtomIter<'a> {
    fn from_ref(atom: &'a Atom) -> Self {
        Self::from_cow(Cow::Borrowed(atom))
    }

    fn from_atom(atom: Atom) -> Self {
        Self::from_cow(Cow::Owned(atom))
    }

    fn from_cow(atom: Cow<'a, Atom>) -> Self {
        let state = match atom {
            Cow::Owned(Atom::Expression(ref e)) => {
                let size = e.children().len();
                AtomIterState::StartExpression(atom, size)
            },
            Cow::Borrowed(Atom::Expression(e)) => {
                let size = e.children().len();
                AtomIterState::StartExpression(atom, size)
            },
            _ => AtomIterState::StartSingle(atom),
        };
        Self{ state }
    }
}

const PLACEHOLDER: Atom = metta_const!(_);

impl<'a> Iterator for AtomIter<'a> {
    type Item = AtomToken<'a>;

    fn next(&mut self) -> Option<Self::Item> {
        type State<'a> = AtomIterState<'a>;

        loop {
            match std::mem::take(&mut self.state) {
                State::StartSingle(atom) => {
                    self.state = State::End;
                    return Some(AtomToken::Atom(atom))
                },
                State::StartExpression(Cow::Owned(Atom::Expression(expr)), size) => {
                    self.state = State::Iterate {
                        expr: Cow::Owned(expr),
                        idx: 0,
                        next: Box::new(State::End)
                    };
                    return Some(AtomToken::StartExpr(None, size))
                },
                State::StartExpression(Cow::Borrowed(atom @ Atom::Expression(expr)), size) => {
                    self.state = State::Iterate {
                        expr: Cow::Borrowed(expr),
                        idx: 0,
                        next: Box::new(State::End)
                    };
                    return Some(AtomToken::StartExpr(Some(atom), size))
                },
                State::StartExpression(_, _) => panic!("Only expressions are expected!"),
                State::Iterate { expr, idx, next } => {
                    if idx < expr.children().len() {
                        fn extract_atom(mut expr: Cow<'_, ExpressionAtom>, idx: usize) -> (Cow<'_, Atom>, Cow<'_, ExpressionAtom>) {
                            match expr {
                                Cow::Owned(ref mut e) => {
                                    let cell = unsafe { e.children_mut().get_unchecked_mut(idx) };
                                    let atom = std::mem::replace(cell, PLACEHOLDER);
                                    (Cow::Owned(atom), expr)
                                },
                                Cow::Borrowed(e) => {
                                    let atom = unsafe { e.children().get_unchecked(idx) };
                                    (Cow::Borrowed(atom), expr)
                                },
                            }
                        }
                        let (atom, expr) = extract_atom(expr, idx);
                        let next_state = State::Iterate{ expr, idx: idx + 1, next };
                        match atom {
                            Cow::Owned(Atom::Expression(expr)) => {
                                let size = expr.children().len();
                                self.state = State::Iterate {
                                    expr: Cow::Owned(expr),
                                    idx: 0,
                                    next: Box::new(next_state)
                                };
                                return Some(AtomToken::StartExpr(None, size))
                            },
                            Cow::Borrowed(atom @ Atom::Expression(expr)) => {
                                self.state = State::Iterate {
                                    expr: Cow::Borrowed(expr),
                                    idx: 0,
                                    next: Box::new(next_state)
                                };
                                return Some(AtomToken::StartExpr(Some(atom), expr.children().len()))
                            },
                            _ => {
                                self.state = next_state;
                                return Some(AtomToken::Atom(atom))
                            },
                        }
                    } else {
                        self.state = *next;
                    }
                },
                State::End => return None,
            }
        }
    }
}

/// Iterator over results of the query to the index.
pub type QueryResult = Box<dyn Iterator<Item=Bindings>>;

/// One token of a fixed prefix in the index's preorder encoding.
pub enum PrefixKey<'a> {
    /// An expression with the given number of children.
    StartExpr(usize),
    /// A fixed symbol in the expression.
    Symbol(&'a Atom),
}

/// Atom index implementation, parameterized by [DuplicationStrategy].
#[derive(Default, Debug, Clone, PartialEq, Eq)]
pub struct AtomIndex<D: DuplicationStrategy = NoDuplication> {
    trie: AtomTrie<D>,
}

impl AtomIndex {
    /// New atom index instance using default [NoDuplication] duplication strategy.
    pub fn new() -> Self {
        Default::default()
    }
}

impl<D: DuplicationStrategy> AtomIndex<D> {
    /// New atom index instance passing specific [DuplicationStrategy].
    pub fn with_strategy(_strategy: D) -> Self {
        Default::default()
    }

    /// Insert atom into index.
    pub fn insert(&mut self, atom: Atom) {
        let key = AtomIter::from_atom(atom)
            .map(|token| Self::atom_token_to_insert_index_key(token));
        self.trie.insert(key)
    }

    fn atom_token_to_insert_index_key<'a>(token: AtomToken<'a>) -> InsertKey {
        match token {
            AtomToken::StartExpr(_, size) => InsertKey::StartExpr(size),
            AtomToken::Atom(Cow::Owned(atom)) => InsertKey::Atom(atom),
            _ => panic!("Only owned atoms are expected to be inserted"),
        }
    }

    /// Query atoms which can be unified with `atom` from index.
    pub fn query(&self, atom: &Atom) -> QueryResult {
        let key = AtomIter::from_ref(&atom)
            .map(|token| Self::atom_token_to_query_index_key(token));
        Box::new(self.trie.query(key).into_iter())
    }

    /// Returns false if no stored atom can unify with the supplied prefix.
    ///
    /// Wildcards and custom matchers can match more than the fixed keys,
    /// so they leave the result undecided. A true result needs a query
    /// when exact matching matters.
    pub fn may_match_prefix(&self, prefix: &[PrefixKey<'_>]) -> bool {
        self.trie.may_match_prefix(prefix)
    }

    /// Query the index, retaining only the requested variables and their
    /// dependencies before giving each answer its own local variables.
    pub fn query_narrowed<T: VariableSet>(&self, atom: &Atom, vars: &T) -> BindingsSet {
        let key = AtomIter::from_ref(atom).map(Self::atom_token_to_query_index_key);
        self.trie.query_projected(key, |bindings| *bindings = bindings.narrow_vars(vars))
    }

    fn atom_token_to_query_index_key<'a>(token: AtomToken<'a>) -> QueryKey<'a> {
        match token {
            AtomToken::StartExpr(Some(atom), size) => QueryKey::StartExpr(atom, size),
            AtomToken::Atom(Cow::Borrowed(atom)) => QueryKey::Atom(atom),
            _ => panic!("Only borrowed atoms are expected to be queried"),
        }
    }

    /// Remove specific atom from index.
    pub fn remove(&mut self, atom: &Atom) -> bool {
        let key = AtomIter::from_ref(&atom)
            .map(|token| Self::atom_token_to_query_index_key(token));
        self.trie.remove(key)
    }

    /// Iterate via atoms in index.
    pub fn iter(&self) -> Box<dyn Iterator<Item=Cow<'_, Atom>> + '_> {
       self.trie.unpack_atoms()
    }

    /// Returns [true] if index has no atoms.
    pub fn is_empty(&self) -> bool {
        self.trie.is_empty()
    }
}

impl<D: DuplicationStrategy + Display> Display for AtomIndex<D> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        Display::fmt(&self.trie, f)
    }
}

#[cfg(test)]
mod test {
    use super::*;

    use hyperon_atom::matcher::*;
    use hyperon_atom::{expr, sym, bind};
    use hyperon_common::assert_eq_no_order;
    use std::fmt::{Debug, Display, Formatter};

    #[test]
    fn fixed_prefix_keeps_unifiable_candidates() {
        use PrefixKey::{StartExpr, Symbol};

        let mut index = AtomIndex::new();
        let other_head = sym!("Other");
        let equal = sym!("=");
        let p = [StartExpr(3), Symbol(&equal), StartExpr(2), Symbol(&other_head)];
        let rule = expr!("=" ("F" "A") "B");
        index.insert(rule);
        assert!(!index.may_match_prefix(&p));

        let wildcard = expr!("=" (callee "A") "B");
        index.insert(wildcard.clone());
        assert!(index.may_match_prefix(&p));
        assert!(index.remove(&wildcard));
        assert!(!index.may_match_prefix(&p));
    }

    #[derive(PartialEq, Clone, Debug)]
    struct Num(i64);

    impl std::fmt::Display for Num {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            std::fmt::Display::fmt(&self.0, f)
        }
    }

    impl Grounded for Num {
        fn type_(&self) -> Atom {
            Atom::sym("Num")
        }

        fn serialize(&self, serializer: &mut dyn serial::Serializer) -> serial::Result {
            serializer.serialize_i64(self.0)
        }
    }


    #[test]
    fn atom_token_iter_symbol() {
        let atom = Atom::sym("sym");
        let it = AtomIter::from_ref(&atom);
        let actual: Vec<AtomToken> = it.collect();
        assert_eq!(vec![AtomToken::Atom(Cow::Borrowed(&atom))], actual);
    }

    #[test]
    fn atom_token_iter_expr() {
        let atom = expr!(("sym" var {Num(42)} ("sym1" var1 {Num(43)})));
        let it = AtomIter::from_ref(&atom);
        let actual: Vec<AtomToken> = it.collect();
        assert_eq!(vec![AtomToken::StartExpr(Some(&atom), 4), AtomToken::Atom(Cow::Borrowed(&expr!("sym"))),
            AtomToken::Atom(Cow::Borrowed(&expr!(var))), AtomToken::Atom(Cow::Borrowed(&expr!({Num(42)}))),
            AtomToken::StartExpr(Some(&expr!("sym1" var1 {Num(43)})), 3),
            AtomToken::Atom(Cow::Borrowed(&expr!("sym1"))), AtomToken::Atom(Cow::Borrowed(&expr!(var1))),
            AtomToken::Atom(Cow::Borrowed(&expr!({Num(43)})))], actual);
    }

    fn plain_vars(bind: Bindings) -> Bindings {
        fn plain(var: VariableAtom) -> VariableAtom {
            let mut name = var.name();
            match name.find('#') {
                Some(p) => { let _ = name.split_off(p); },
                None => {},
            }
            VariableAtom::new(name)
        }
        let mut res = Bindings::new();
        for (var, mut atom) in bind.iter() {
            let var = plain(var.clone());
            res = match atom {
                Atom::Variable(varval) => res.add_var_equality(&var, &plain(varval)),
                Atom::Expression(_) => {
                    atom.iter_mut().filter_type::<&mut VariableAtom>().for_each(|var| {
                        *var = plain(var.clone())
                    });
                    res.add_var_binding(var, atom)
                },
                _ => res.add_var_binding(var, atom),
            }.expect("Not expected");
        }
        res
    }

    macro_rules! assert_eq_bind_no_order {
        ($actual:expr, $expected:expr) => {
            assert_eq_no_order!($actual.map(plain_vars).collect::<Vec<Bindings>>(), $expected);
        }
    }

    #[test]
    fn atom_index_query_single_simple() {
        let mut index = AtomIndex::new();
        index.insert(Atom::sym("A"));
        index.insert(Atom::var("a"));
        index.insert(Atom::gnd(Num(42)));

        assert_eq_bind_no_order!(index.query(&Atom::sym("A")), vec![bind!{}, bind!{a: Atom::sym("A")}]);
        assert_eq_bind_no_order!(index.query(&Atom::var("b")), vec![bind!{ b: Atom::sym("A") }, bind!{ b: Atom::gnd(Num(42)) }, bind!{ b: Atom::var("a") }]);
        assert_eq_bind_no_order!(index.query(&Atom::gnd(Num(42))), vec![bind!{}, bind!{a: Atom::gnd(Num(42))}]);
        assert_eq_bind_no_order!(index.query(&sym!("B")), vec![bind!{a: Atom::sym("B")}]);
        assert_eq_bind_no_order!(index.query(&Atom::gnd(Num(43))), vec![bind!{a: Atom::gnd(Num(43))}]);
    }

    #[test]
    fn atom_index_query_single_exact_nonhashable() {
        let mut index = AtomIndex::new();
        index.insert(Atom::value(42));

        assert_eq_bind_no_order!(index.query(&Atom::value(42)), vec![bind!{}]);
        //assert_eq_bind_no_order!(index.query(&Atom::var("a")), vec![bind!{ a: Atom::value(42) }]);
    }

    #[test]
    fn atom_index_unique_var_names() {
        let mut index = AtomIndex::new();
        let expected = Atom::var("a");
        index.insert(expected.clone());

        let mut result = index.query(&Atom::var("x"));
        let actual = result.next().expect("Result is empty").resolve(&VariableAtom::new("x")).unwrap();

        assert!(result.next().is_none());
        assert!(atoms_are_equivalent(&actual, &expected));
        assert_ne!(actual, expected);

        let mut index = AtomIndex::new();
        let expected = expr!("A" b "C");
        index.insert(expected.clone());

        let mut result = index.query(&Atom::var("x"));
        let actual = result.next().expect("Result is empty").resolve(&VariableAtom::new("x")).unwrap();

        assert!(result.next().is_none());
        assert!(atoms_are_equivalent(&actual, &expected));
        assert_ne!(actual, expected);
    }

    #[test]
    fn atom_index_query_expression_simple() {
        let mut index = AtomIndex::new();
        index.insert(expr!("A" a {Num(42)} a));

        assert_eq_bind_no_order!(index.query(&expr!("A" "B" {Num(42)} "B")), vec![bind!{a: expr!("B")}]);
        assert_eq_bind_no_order!(index.query(&expr!("A" ("B" "C") {Num(42)} ("B" "C"))), vec![bind!{a: expr!("B" "C")}]);
        assert_eq_bind_no_order!(index.query(&expr!("A" "B" {Num(42)} "C")), Vec::<Bindings>::new());
        assert_eq_bind_no_order!(index.query(&expr!(b)), vec![bind!{ b: expr!("A" a {Num(42)} a)}]);
    }

    fn get_atoms<D: DuplicationStrategy>(index: &AtomIndex<D>) -> Vec<Atom> {
        index.iter().map(|a| a.into_owned()).collect()
    }

    #[test]
    fn atom_index_iter_single() {
        let mut index = AtomIndex::new();
        index.insert(Atom::sym("A"));
        index.insert(Atom::var("a"));
        index.insert(Atom::gnd(Num(42)));

        assert_eq_no_order!(get_atoms(&index), vec![Atom::sym("A"), Atom::var("a"), Atom::gnd(Num(42))]);
    }

    #[test]
    fn atom_index_iter_expression_0() {
        let mut index = AtomIndex::new();
        index.insert(expr!("A" a {Num(42)} a));

        assert_eq_no_order!(get_atoms(&index), vec![expr!("A" a {Num(42)} a)]);
    }

    #[test]
    fn atom_index_iter_expression_1() {
        let mut index = AtomIndex::new();
        index.insert(expr!("A" "B" "C"));
        index.insert(expr!("A" "D" "C"));

        assert_eq_no_order!(get_atoms(&index), vec![expr!("A" "B" "C"), expr!("A" "D" "C")]);
    }

    #[test]
    fn atom_index_iter_expression_2() {
        let mut index = AtomIndex::new();
        index.insert(expr!(()));
        index.insert(expr!(() "A"));
        index.insert(expr!("A" ("B") "C"));
        index.insert(expr!("A" ("D") "C"));

        assert_eq_no_order!(get_atoms(&index), vec![expr!(()), expr!(() "A"), expr!("A" ("B") "C"), expr!("A" ("D") "C")]);
    }

    fn dup<T: Clone>(mut vec: Vec<T>) -> Vec<T> {
        let copy: Vec<T> = vec.iter().cloned().collect();
        vec.extend(copy);
        vec
    }

    #[test]
    fn atom_index_query_single_duplicate() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(Atom::sym("A"));
        index.insert(Atom::sym("A"));
        index.insert(Atom::var("a"));
        index.insert(Atom::var("a"));
        index.insert(Atom::gnd(Num(42)));
        index.insert(Atom::gnd(Num(42)));

        assert_eq_bind_no_order!(index.query(&Atom::sym("A")),
            dup(vec![bind!{}, bind!{a: Atom::sym("A")}]));
        assert_eq_bind_no_order!(index.query(&Atom::var("a")),
            dup(vec![bind!{ a: Atom::sym("A") }, bind!{ a: Atom::gnd(Num(42)) }, bind!{ a: Atom::var("a") }]));
        assert_eq_bind_no_order!(index.query(&Atom::gnd(Num(42))),
            dup(vec![bind!{}, bind!{a: Atom::gnd(Num(42))}]));
        assert_eq_bind_no_order!(index.query(&sym!("B")), dup(vec![bind!{a: Atom::sym("B")}]));
        assert_eq_bind_no_order!(index.query(&Atom::var("b")),
            dup(vec![bind!{ b: Atom::sym("A") }, bind!{ b: Atom::gnd(Num(42)) }, bind!{ b: Atom::var("a") }]));
        assert_eq_bind_no_order!(index.query(&Atom::gnd(Num(43))),
            dup(vec![bind!{a: Atom::gnd(Num(43))}]));
    }

    #[test]
    fn atom_index_query_expression_duplicate_0() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(expr!("A" a {Num(42)} a));
        index.insert(expr!("A" a {Num(42)} a));

        assert_eq_bind_no_order!(index.query(&expr!("A" "B" {Num(42)} "B")),
            dup(vec![bind!{a: expr!("B")}]));
        assert_eq_bind_no_order!(index.query(&expr!("A" ("B" "C") {Num(42)} ("B" "C"))),
            dup(vec![bind!{a: expr!("B" "C")}]));
        assert_eq_bind_no_order!(index.query(&expr!("A" "B" {Num(42)} "C")),
            dup(Vec::<Bindings>::new()));
        assert_eq_bind_no_order!(index.query(&expr!(b)),
            dup(vec![bind!{ b: expr!("A" a {Num(42)} a)}]));
    }

    #[test]
    fn atom_index_query_expression_duplicate_1() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(expr!("A" ("B" "C") "D"));
        index.insert(expr!("A" ("B" "C") "D"));

        assert_eq_bind_no_order!(index.query(&expr!("A" x "D")),
            vec![bind!{x: expr!("B" "C")}, bind!{x: expr!("B" "C")}]);

        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(expr!("A" ("B" "C") "D"));
        index.insert(expr!("A" ("B" "C") "E"));

        assert_eq_bind_no_order!(index.query(&expr!("A" x "D")),
            vec![bind!{x: expr!("B" "C")}]);
        assert_eq_bind_no_order!(index.query(&expr!("A" x y)),
            vec![bind!{x: expr!("B" "C"), y: sym!("D")}, bind!{x: expr!("B" "C"), y: sym!("E")}]);
    }

    #[test]
    fn atom_index_iter_single_duplicate() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(Atom::sym("A"));
        index.insert(Atom::sym("A"));
        index.insert(Atom::var("a"));
        index.insert(Atom::var("a"));
        index.insert(Atom::gnd(Num(42)));
        index.insert(Atom::gnd(Num(42)));

        assert_eq_no_order!(get_atoms(&index),
            dup(vec![Atom::sym("A"), Atom::var("a"), Atom::gnd(Num(42))]));
    }

    #[test]
    fn atom_index_iter_expression_duplicate() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(expr!(()));
        index.insert(expr!(()));
        index.insert(expr!(() "A"));
        index.insert(expr!(() "A"));
        index.insert(expr!("A" ("B") "C"));
        index.insert(expr!("A" ("B") "C"));

        assert_eq_no_order!(get_atoms(&index), dup(vec![expr!(()), expr!(() "A"), expr!("A" ("B") "C")]));
    }

    #[test]
    fn atom_index_iter_expression_duplicate_no_dup_strategy() {
        let mut index = AtomIndex::with_strategy(NO_DUPLICATION);
        index.insert(expr!(()));
        index.insert(expr!(()));
        index.insert(expr!(() "A"));
        index.insert(expr!(() "A"));
        index.insert(expr!("A" ("B") "C"));
        index.insert(expr!("A" ("B") "C"));

        assert_eq_no_order!(get_atoms(&index), vec![expr!(()), expr!(() "A"), expr!("A" ("B") "C")]);
    }

    #[test]
    fn atom_index_remove_single_duplicate() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(Atom::sym("A"));
        index.insert(Atom::sym("A"));
        index.insert(Atom::var("a"));
        index.insert(Atom::var("a"));
        index.insert(Atom::gnd(Num(42)));
        index.insert(Atom::gnd(Num(42)));

        assert_eq_no_order!(get_atoms(&index),
            dup(vec![Atom::sym("A"), Atom::var("a"), Atom::gnd(Num(42))]));

        assert!(index.remove(&Atom::sym("A")));
        assert_eq_no_order!(get_atoms(&index),
            vec![Atom::sym("A"), Atom::var("a"), Atom::var("a"), Atom::gnd(Num(42)), Atom::gnd(Num(42))]);

        assert!(index.remove(&Atom::gnd(Num(42))));
        assert_eq_no_order!(get_atoms(&index),
            vec![Atom::sym("A"), Atom::var("a"), Atom::var("a"), Atom::gnd(Num(42))]);

        assert!(index.remove(&Atom::var("a")));
        assert_eq_no_order!(get_atoms(&index),
            vec![Atom::sym("A"), Atom::var("a"), Atom::gnd(Num(42))]);

        assert!(index.remove(&Atom::var("a")));
        assert!(index.remove(&Atom::gnd(Num(42))));
        assert!(index.remove(&Atom::sym("A")));
        assert!(index.is_empty());
    }

    #[test]
    fn atom_index_remove_expression_duplicate() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(expr!(()));
        index.insert(expr!(()));
        index.insert(expr!(() "A"));
        index.insert(expr!(() "A"));
        index.insert(expr!("A" b "C"));
        index.insert(expr!("A" b "C"));
        index.insert(expr!("A" ("D") "C"));
        index.insert(expr!("A" ("D") "C"));

        assert_eq_no_order!(get_atoms(&index),
            dup(vec![expr!(()), expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C")]));

        assert!(index.remove(&expr!(())));
        assert_eq_no_order!(get_atoms(&index),
            vec![expr!(()), expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C"), expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!(() "A")));
        assert_eq_no_order!(get_atoms(&index),
            vec![expr!(()), expr!("A" b "C"), expr!("A" ("D") "C"), expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!("A" b "C")));
        assert_eq_no_order!(get_atoms(&index),
            vec![expr!(()), expr!("A" ("D") "C"), expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!("A" ("D") "C")));
        assert_eq_no_order!(get_atoms(&index),
            vec![expr!(()), expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!("A" ("D") "C")));
        assert!(index.remove(&expr!("A" b "C")));
        assert!(index.remove(&expr!(() "A")));
        assert!(index.remove(&expr!(())));
        assert!(index.is_empty());
    }

    #[test]
    fn atom_index_remove_expression_duplicate_no_duplication() {
        let mut index = AtomIndex::with_strategy(NO_DUPLICATION);
        index.insert(expr!(()));
        index.insert(expr!(()));
        index.insert(expr!(() "A"));
        index.insert(expr!(() "A"));
        index.insert(expr!("A" b "C"));
        index.insert(expr!("A" b "C"));
        index.insert(expr!("A" ("D") "C"));
        index.insert(expr!("A" ("D") "C"));

        assert_eq_no_order!(get_atoms(&index),
            vec![expr!(()), expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!(())));
        assert_eq_no_order!(get_atoms(&index),
            vec![expr!(() "A"), expr!("A" b "C"), expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!(() "A")));
        assert_eq_no_order!(get_atoms(&index),
            vec![expr!("A" b "C"), expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!("A" b "C")));
        assert_eq_no_order!(get_atoms(&index),
            vec![expr!("A" ("D") "C")]);

        assert!(index.remove(&expr!("A" ("D") "C")));
        assert_eq_no_order!(get_atoms(&index), Vec::<Atom>::new());

        assert!(index.is_empty());

        assert!(!index.remove(&expr!("A" ("D") "C")));
        assert!(!index.remove(&expr!("A" b "C")));
        assert!(!index.remove(&expr!(() "A")));
        assert!(!index.remove(&expr!(())));
    }

    #[derive(PartialEq, Clone, Debug)]
    struct MatchAsX { }

    impl Display for MatchAsX {
        fn fmt(&self, f: &mut Formatter) -> std::fmt::Result {
            write!(f, "match-as-x")
        }
    }

    impl CustomMatch for MatchAsX {
        fn match_(&self, other: &Atom) -> matcher::MatchResultIter {
            Box::new(std::iter::once(bind!{ x: other.clone() }))
        }
    }

    impl Grounded for MatchAsX {
        fn type_(&self) -> Atom {
            rust_type_atom::<Self>()
        }

        fn as_match(&self) -> Option<&dyn CustomMatch> {
            Some(self)
        }
    }

    fn int(v: i64) -> Atom {
        Atom::gnd(hyperon_atom::gnd::number::Number::Integer(v))
    }

    fn float(v: f64) -> Atom {
        Atom::gnd(hyperon_atom::gnd::number::Number::Float(v))
    }

    fn atoms<D: DuplicationStrategy>(index: &AtomIndex<D>) -> Vec<String> {
        let mut atoms: Vec<String> = index.iter().map(|atom| atom.to_string()).collect();
        atoms.sort();
        atoms
    }

    #[test]
    fn atom_index_query_finds_all_equal_numbers() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(Atom::expr([sym!("row"), int(1)]));
        index.insert(Atom::expr([sym!("row"), float(1.0)]));
        index.insert(Atom::expr([sym!("row"), float(1.5)]));

        // each atom is returned as it was inserted
        assert_eq!(atoms(&index), vec!["(row 1)", "(row 1.0)", "(row 1.5)"]);
        // both equal numbers are found by each of them, like `==` has it
        assert_eq!(index.query(&Atom::expr([sym!("row"), int(1)])).count(), 2);
        assert_eq!(index.query(&Atom::expr([sym!("row"), float(1.0)])).count(), 2);
        assert_eq!(index.query(&Atom::expr([sym!("row"), float(1.5)])).count(), 1);
        assert_eq!(index.query(&Atom::expr([sym!("row"), int(2)])).count(), 0);
    }

    #[test]
    fn atom_index_query_equal_numbers_does_not_depend_on_insertion_order() {
        for numbers in [[int(0), float(0.0), float(-0.0)], [float(-0.0), int(0), float(0.0)],
                [float(0.0), float(-0.0), int(0)]] {
            let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
            for number in numbers {
                index.insert(number);
            }
            assert_eq!(atoms(&index), vec!["-0.0", "0", "0.0"]);
            for query in [int(0), float(0.0), float(-0.0)] {
                assert_eq!(index.query(&query).count(), 3);
            }
        }
    }

    #[test]
    fn no_duplication_keeps_distinct_representations_but_not_repeated_insertions() {
        let mut index = AtomIndex::with_strategy(NO_DUPLICATION);
        for number in [int(1), float(1.0), int(1), float(1.0)] {
            index.insert(number);
        }
        assert_eq!(atoms(&index), vec!["1", "1.0"]);
        assert_eq!(index.query(&int(1)).count(), 2);
        assert_eq!(index.query(&float(1.0)).count(), 2);
        assert!(index.remove(&float(1.0)));
        assert_eq!(atoms(&index), vec!["1"]);
    }

    #[test]
    fn atom_index_remove_prefers_the_number_written_in_the_same_way() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(Atom::expr([int(1), sym!("a")]));
        index.insert(Atom::expr([float(1.0), sym!("a")]));
        index.insert(Atom::expr([float(1.0), sym!("b")]));

        assert!(index.remove(&Atom::expr([float(1.0), sym!("a")])));
        assert_eq!(atoms(&index), vec!["(1 a)", "(1.0 b)"]);
        // no atom is written in the same way, the equal one is removed
        assert!(index.remove(&Atom::expr([int(1), sym!("b")])));
        assert_eq!(atoms(&index), vec!["(1 a)"]);
        assert!(!index.remove(&Atom::expr([float(1.0), sym!("b")])));
        assert!(index.remove(&Atom::expr([float(1.0), sym!("a")])));
        assert!(index.is_empty());
    }

    #[test]
    fn numeric_index_agrees_with_linear_matching_before_and_after_removal() {
        let numbers = vec![int(0), float(0.0), float(-0.0), int(1), float(1.0),
            float(1.5), int(9007199254740992), int(9007199254740993),
            float(9007199254740992.0), int(i64::MAX), float(9223372036854775808.0),
            int(i64::MIN), float(-9223372036854775808.0), float(f64::INFINITY),
            float(f64::NEG_INFINITY), float(f64::NAN)];
        let mut original: Vec<Atom> = numbers.iter().map(|n| Atom::expr([sym!("row"), n.clone()])).collect();
        original.extend([Atom::expr([sym!("pair"), int(1), float(1.0)]),
            Atom::expr([sym!("pair"), float(1.0), int(2)])]);
        let mut queries = original.clone();
        queries.extend([expr!("row" x), expr!("pair" x x),
            Atom::expr([sym!("pair"), Atom::var("x"), int(1)])]);
        for reverse in [false, true] {
            let mut stored = original.clone();
            if reverse { stored.reverse(); }
            let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
            for row in &stored { index.insert(row.clone()); }
            loop {
                let mut spellings: Vec<String> = stored.iter().map(ToString::to_string).collect();
                spellings.sort();
                assert_eq!(atoms(&index), spellings);
                for query in &queries {
                    let expected: usize = stored.iter().map(|row|
                        hyperon_atom::matcher::match_atoms(row, query).count()).sum();
                    assert_eq!(index.query(query).count(), expected, "query {query}");
                }
                // IEEE NaN is unequal even to itself, so equality removal must fail.
                let removable = stored.iter().position(|row| row == row);
                match removable {
                    Some(i) => { let row = stored.remove(i); assert!(index.remove(&row)); },
                    None => { for row in &stored { assert!(!index.remove(row)); } break; },
                }
            }
        }
    }

    #[test]
    fn atom_index_query_matchable() {
        let mut index = AtomIndex::new();
        index.insert(expr!("A" "B" "C"));
        index.insert(Atom::sym("D"));

        let actual: Vec<_> = index.query(&Atom::gnd(MatchAsX{})).collect();
        assert_eq_no_order!(actual, vec![bind!{ x: sym!("D") },
            bind!{ x: expr!("A" "B" "C") }]);
    }

    #[test]
    fn atom_index_freshens_variables_in_each_answer() {
        let mut index = AtomIndex::with_strategy(ALLOW_DUPLICATION);
        index.insert(expr!("edge" ("local" x x)));
        index.insert(expr!("edge" ("local" x x)));
        let query = expr!("edge" result);
        let result = VariableAtom::new("result");
        let answers: Vec<_> = index.query(&query).map(|answer| answer.resolve(&result).unwrap()).collect();
        assert_eq!(answers.len(), 2);
        let variables: Vec<_> = answers.iter().map(|atom| {
            let Atom::Expression(expr) = atom else { panic!("expected expression, got {atom}") };
            let terms = expr.children();
            assert_eq!(terms[1], terms[2]);
            assert!(matches!(terms[1], Atom::Variable(_)));
            &terms[1]
        }).collect();
        assert_ne!(variables[0], variables[1]);
    }

    #[test]
    fn atom_index_insert_matchable() {
        let mut index = AtomIndex::new();
        index.insert(Atom::gnd(MatchAsX{}));

        let actual: Vec<_> = index.query(&expr!("A" "B" "C")).collect();
        assert_eq_no_order!(actual, vec![bind!{ x: expr!("A" "B" "C") }]);
    }
}
