# MeTTa language specification

This document covers MeTTa language specification implemented by
hyperon-experimental interpreter.

## Syntax

### S-expression grammar

This is the S-expression grammar of the MeTTa language. The program is
consisted of the atoms prefixed or not prefixed by the `!` sign.

```
METTA ::= { [ '!', [ DELIM ] ], ATOM, [ DELIM ] } ;

ATOM ::= SYMBOL | VARIABLE | GROUNDED | EXPRESSION ;
SYMBOL ::= WORD;
WORD ::= ( CHAR | '#' ), { CHAR | '"' | '#' } ;
VARIABLE ::= '$', ( CHAR | '"' ), { CHAR | '"' } ;
GROUNDED ::= STRING | WORD ;
EXPRESSION ::= '(', { ATOM, [ DELIM ] }, ')' ;

STRING ::= '"', { CHAR | WHITESPACE | '#' | '(' | ')' | ';' }, '"' ;
COMMENT ::= ';', { CHAR | ' ' | '\t' | '"' | '#' | '(' | ')' | ';' } ! EOL ;
DELIM ::= { WHITESPACE | COMMENT } ;

CHAR ::= <any character except WHITESPACE and ( '"' | '#' | '(' | ')' | ';' )> ;
WHITESPACE ::= ' ' | '\t' | EOL ;
EOL ::=  '\r' | '\n' ;
```

(*) Symbol atom can start with the `!` character. For example `!name` is a
valid symbol and not an atom prefixed by `!`. This is an artifact of the HE
parser evolution process and not a strong requirement.

(*) The `#` character is used internally by HE to represent the automatically
generated variables. It is the reason why `#` is reserved and cannot be used
inside a variable name.

(*) Whitespace character is any character for which `char.is_whitespace()`
method from the Rust standard library returns true.

The symbol and grounded atoms are very similar from the grammar perspective.
The difference is in the way how they are represented in memory. A symbol can
be considered an id. A grounded atom on the other hand may have state and
usually has some natural representation in the host language (i.e. Rust, Python
or other programming language).

The grounded atoms are constructed from the `WORD` or `STRING` grammar tokens
by a tokenizer. Tokenizer is a collection of the pairs `(<token regexp>,
<constructor function>)`. If the `WORD` or `STRING` token is matched by one of
the `<token regexp>` from the tokenizer then a grounded atom is constructed by
`<constructor function>`. `<constructor function>` gets the matched token as an
argument. For instance it is possible instantiating the integer grounded atoms
by adding the pair `([0-9]+, <int parser>)` into the tokenizer.

### Special expressions

This section lists atoms with some special meaning in the interpreter.  The
expressions listed below are not the only expressions possible when the special
atoms are used. For example having the `(= ...)` expression with more than two
arguments is absolutely normal. In such case the interpreter will not recognize
it as a function definition but the expression still can be the part of the
knowledge base.

In general the symbols listed below are similar to the reserved words in the
other languages. In MeTTa the programmer still can use these symbols in an
unusual context but it should be noted that the interpreter has a special
meaning for them.

#### Function expression

The `=` atom is used to define a function expression in the following form:
```
(= <call recognition template> <body template>)
```

For example the `if` function can be defined as following:
```
(= (if True $then $else) $then)
(= (if False $then $else) $else)
```

#### Type assignment

The `:` atom is used to define the type of the atom:
```
(: <atom> <type>)
```

For example the `if` function could have the following type definition:
```
(: if (-> Bool Atom Atom $t))
```

#### Function type

The `->` atom is used to introduce a type of a function:
```
(-> arg1_type arg2_type ... argN_type ret_type)
```

For example the type of the `if` function:
```
(-> Bool Atom Atom $t)
```

An argument type may name its argument. In a dependent position
`(: $x arg_type)`, the variable `$x` stands for the argument itself in the
argument types after it and in `ret_type`, which makes the type a dependent
function type:
```
(: replicate (-> (: $n Nat) $t (Vec $t $n)))
```
See [Typing](#typing) for how these types are checked.

#### Elementary types

There are the number of symbols which are used as the basic types:
- `Type` - the type of any type
- `%Undefined%` - the unknown type
- `Atom` - the type of any atom
- `Symbol` - the type of the symbol atom
- `Variable` - the type of the variable atom
- `Expression` - the type of the expression atom
- `Grounded` - the type of the grounded atom

All of them except the `Type` affect the order of the expression evaluation.
Last four types correspond to the types of the atoms defined by the grammar.
These types plus `Atom` are referred below as meta-types. `Atom` is a special
meta-type which matches any atom and used for changing the order of evaluation.
When evaluating arguments, only a meta-type already present in the
operator's parameter types before checking the call can hold an argument.
Binding a type variable to a meta-type, either while checking the call or
while evaluating its arguments, does not hold an argument. For example,
`(== (cdr-atom (1 2 3)) (cons-atom 2 (3)))` evaluates both arguments.


#### Special function results

- `Empty` - the function doesn't return any result, it is different from the
  void or unit result in other languages
- `NotReducible` - returns the unchanged function call instead
- `Error` - the error result constructor

The `Error` expression has the following format:
```
(Error <atom with error> <error message>)
```
where `<error message>` is either a string or a symbol or one of the following:
- `StackOverflow` - returned by the interpreter when the stack depth is
  restricted and maximum depth is reached
- `NoReturn` - this error is reserved by the minimal MeTTa interpreter and
  should not be returned if program doesn't have `(function ...)` minimal MeTTa
  blocks (see [minimal MeTTa documentation](./minimal-metta.md#functionreturn)
  for more information)
- `IncorrectNumberOfArguments` - the number of argument in the call doesn't
  equal to the number of parameters of the called function
- `(BadArgType <arg position> <expected type> <actual type>)` - the argument
  type error
- `(BadType <expected type> <actual type>)` - the type cast error

(*) `ErrorType` is a type of the error atom which is returned by the `Error`
type constructor. This symbol has no special meaning in HE. On the other hand
it could be used to introduce custom type constructors. This could be
implemented by making an interpreter treating any expression which has
`ErrorType` type as an error.

#### Minimal MeTTa instructions

The minimal MeTTa is an attempt to create an assembly language for MeTTa.
Minimal MeTTa related atoms are listed here because while they are not a part
of the standard library they are still recognized and evaluated by the MeTTa
interpreter. Full documentation on minimal MeTTa can be found at
[minimal-metta.md](./minimal-metta.md).

(*) It is possible to implement MeTTa interpreter in minimal MeTTa and HE
interpreter is implemented in this way. Implementing minimal MeTTa interpreter
in pure MeTTa is not possible. But on the other hand one could implement
minimal MeTTa as a MeTTa library containing the corresponding grounded
functions. Some internal APIs of HE should be changed to make this doable. Main
reason is that the grounded functions don't have access to the context of the
MeTTa interpreter, for instance to the current working atomspace.

Minimal MeTTa instructions:
- `(eval <atom to evaluate>)` - makes one step of the evaluation
- `(evalc <atom to evaluate> <context space>)` - makes one step of the
  evaluation in the context of the passed space
- `(chain <atom> <var> <template>)` -  interpret `<atom>` and substitute
  `<var>` in `<template>` by the result of the interpretation
- `(unify <atom> <pattern> <then> <else>)` - unify `<atom>` argument with
  `<pattern>` argument and return `<then>` argument if the unification is
  successful and `<else>` argument otherwise.
- `(decons-atom <expression>)` - return the head and the tail of the passed
  expression
- `(cons-atom <head> <tail>)` - return the expression constructed from `<head>`
  and `<tail>`
- `(function <body>)` - evaluate `<body>` until `(return <atom>)` is evaluated
- `(return <atom>)` - finish the evaluation of an outer function with `<atom>`
  as the result
- `(collapse-bind <atom>)` - interpret `<atom>` and return a tuple which
  contains all of the results
- `(superpose-bind <result of collapse-bind>)` - continue the process of the
  interpretation from the moment where `collapse-bind` stopped
- `(metta <atom> <type> <space>)` - evaluate `<atom>` in MeTTa interpreter
  using `<space>` as a context and expecting result with `<type>`
- `(context-space)` - return the space which is used by the interpreter
- `(call-native <function name> <pointer to the function> <arguments>)` - call
  the passed Rust function with the passed arguments

(*) `call-native` instruction cannot be called from a MeTTa program, but it can
be returned by a grounded function for the further evaluation.

## Typing

`get-type`, automatic type checking (`(pragma! type-check auto)`) and the
interpreter's argument and result checks share one typing relation: in the
context of a space, an atom has zero or more types.

1. **Declared types.** A symbol has the types of its rows `(: symbol type)`,
   and their super-types, given by rows `(:< type super-type)`. A grounded atom
   has the type its value reports. An expression has the type of a row
   `(: subject type)` when the expression is an instance of `subject`. The
   row's variables may be chosen to match the expression; the expression's own
   variables may not be chosen to match the row.
2. **Variables.** Each variable of an atom has one type wherever it occurs: an
   unknown type which each use of the variable refines. A variable alone has
   the type `%Undefined%`. While the interpreter checks the atoms it passes and
   returns, a variable still free in them stands for an unknown atom, not for
   a variable of the program: it has no type, so
   `(if (== $x ($x $y)) yes no)` compares a variable with a term which
   contains it. `get-type`, automatic type checking and the rules below for
   equations and `let` type a program's variables by their uses.
3. **Tuples.** An expression whose head has a non-function type has the tuple
   of its parts' types: `(a b)` has the type `(A B)` when `(: a A)` and
   `(: b B)`. A variable shared by its parts must have types that agree up to
   conversion. With `(: needA (-> A B))`, `((needA $x) $x)` has type `(B A)`.
   Conflicting constraints give a type error if there is no other typing. A
   variable head may be bound to a function, so `($f $x)` is also the
   application of `$f`, whose type is then an arrow from the arguments' types
   to an unknown result; the type `$f`'s other uses give it decides between
   the readings. A pattern is matched rather than evaluated, so it has only
   the tuple reading.
4. **Applications.** `(f a1 ... aN)` with `(: f (-> T1 ... TN R))` has the type
   `R` when each `ai` has the type `Ti` and shared variable types agree by
   conversion. A comparison that needs a variable which another argument
   supplies waits until every argument has been compared, and the call has the
   type each surviving alternative gives it. A variable which a comparison
   binds as written keeps that value: the check does not revisit it where
   conversion would let another value fit a later argument, so not every typing
   which fits is found. A head whose type converts to such an arrow applies the
   same way: with `(= (Endo $t) (-> $t $t))`, `(: succ (Endo Nat))` makes
   `(succ Z)` a `Nat`. Types are matched by unification, so the variables of
   `f`'s type are instantiated anew for each application. A type variable which
   has a value stands for it: a type compared with the variable is compared
   with that value, and the variable keeps its value also when the two match
   without being equal, as `%Undefined%` matches any type. A dependent position
   `(: $x Ti)` binds `$x` to `ai` in the positions after it and in `R`. A
   domain can use earlier binders. A reference to its own binder or a later
   binder is out of scope. The index is what the function receives. A position
   whose domain is written `Atom` or `Expression` receives the argument as
   written, and every other position receives its value. A closed argument
   which computes nothing is its own value, and another closed argument's value
   is what evaluating it at the type its position demands, as the call does,
   gives: results which are all one atom without variables. A variable may
   stand for syntax which computes once it has a value, so where a later type
   reads the index's syntax, as a parameter of type `Atom` or `Expression`
   does, or a variable which may stand for such a constructor, an argument with
   variables has an unknown value. Elsewhere it is a neutral term, named as
   written, where conversion evaluates it as the call does: a variable of a
   pattern being typed, or one which an equation's pattern or a let's value
   gives a type other than `Atom` or `Expression`, stands for a value as the
   checker types it, and so does an argument over such variables which computes
   nothing; an expression whose evaluation does not depend on its demand
   qualifies, as when its head has one type, whose result is a type without
   variables which is not `%Undefined%` and does not compute, and so does any
   other variable which each later type mentions where its parameter's type is
   the position's domain. Conversion takes it to its value once the variables
   are known. Otherwise the index is an unknown value of that type, about which
   no step decides anything, so a check which reads it holds only where it
   holds for every value. The interpreter checks a call in the same way before
   it evaluates the arguments, and keeps how the check named each index: when
   the call runs, an unknown index becomes the value the argument evaluates to,
   and an argument named by a value must evaluate to that atom. A neutral term
   names the index for the check only: when the call runs, each later
   parameter's type has the values received in place of the terms, and the
   call's result type must have one normal form at the values and at the terms,
   since a term's normal form may depend on the type it occurs in, as a demand
   chooses among a function's types. A parameter of type `Atom` or `Expression`
   takes its argument as written, and a parameter of another meta-type takes an
   atom of its kind as data and evaluates an expression. Such a parameter
   checks only the kind of the atom it takes: the atom's own typing constrains
   nothing, and a variable argument, whose kind is known only once it is bound,
   keeps the type its other uses give it. So `(Refl 42)` has the type
   `(Equal 42 42)` when `(: Refl (-> (: $x $a) (Equal $x $x)))`, where
   `(-> $a (Equal $a $a))` would give `(Equal Number Number)`.
5. **Conversion.** Types are equal up to evaluation. Types which do not match
   as written are evaluated in the space, and they match if their results do.
   Only an evaluation whose results are all one atom counts, and a type's
   variables are held: each stands for one unknown atom, and no step may
   decide anything about it.
   A variable at the head of an expression may stand for a constructor which
   holds its arguments, so they stay as written.
   Conversion uses a bounded evaluation of the space's equations and trusted
   pure operations, including `==`. Other grounded calls leave the type
   unchanged. `get-type` uses the same normalization to display its result
   and returns the type as data. So `(Vec $t (+ 1 1))` matches `(Vec $t 2)`,
   and `(plus (S $n) Z)` matches `(S (plus $n Z))`, but `(F $b)` never matches
   `Bool`, since its value depends on `$b`.
6. **Equations.** `(= pattern body)` has the result type of `=`'s type when the
   body has the pattern's type. The pattern's variables and the free variables
   of its types are held fixed, and arrow binders keep their scope. The body
   is checked for every applicable type of the pattern. Shared variables'
   types agree up to conversion. A meta-typed result is satisfied by a body of
   that kind, as a meta-typed parameter by its argument: with
   `(: pair (-> Expression))`, `(= (pair) (1 2))` is typed. An equation whose
   pattern is typed only as data, a tuple such as `((mkM $val) $func)` or a
   declared expression, says how data rewrites: when the pattern has
   variables, it is not checked.
   - With `(: Cons (-> $t (Vec $t $n) (Vec $t (S $n))))` and
     `(: drop (-> (Vec $t (S $n)) (Vec $t $n)))`, the equation
     `(= (drop (Cons $h $tl)) $tl)` is typed: `Cons` gives `$tl` the type
     `(Vec $t $n)`.
   - With `(: bad (-> A B))`, `(= (bad $x) $x)` is not typed: the pattern
     gives `$x` the type `A` and the body needs `B`.
   - With `(: notid (-> $t $t))`, `(= (notid $x) 5)` is not typed: the body
     must work for every `$t`.
7. **Let.** `(let pattern value body)` is typed as the application of a
   function `(-> (: $x A) T)` to `value`: the pattern has the value's type
   `A`, and the let has the body's type `T`. Shared variables' types agree up
   to conversion.
   - A variable pattern stands for the value in `T`, as a dependent position
     does: `(let $x 42 (Refl $x))` has the type `(Equal 42 42)`.
   - The variables of another pattern stand for parts of the value's result,
     so they are unknown in `T`: `(let ($u $v) (a b) (Refl $u))` has the type
     `(Equal %Undefined% %Undefined%)`.
   - A meta-typed value is known by its kind only, as a meta-typed result is:
     a pattern of that kind fits it. With `(: divmod (-> Number Number
     Expression))`, `(let ($q $r) (divmod 7 3) (+ $q $r))` has the type
     `Number`.
   - `(let $x a (needB $x))` has no type when `(: a A)` and
     `(: needB (-> B B))`.

   `let*` is typed as the nested `let`s it stands for.
8. **Gradual types.** `%Undefined%` matches any type at any depth. The
   meta-type `Atom` accepts any atom as a parameter's type; as a value's type
   it matches any type but a narrower meta-type, since the value's kind is
   unknown. An atom which has no other type has the type `%Undefined%`.

When automatic type checking is on, an atom without a type is not added to
the space.

## Interpretation

MeTTa program is interpreted atom by atom. If an atom is not prefixed by `!` it
is added into the atomspace of the top module. Hierarchy of modules is
explained later. For now one can count that there is no atomspaces except the
top module's atomspace. When an atom is prefixed by `!` sign it is evaluated
and the result of the evaluation is returned to the user. The result is not
added into the atomspace. The "atom by atom" evaluation means that each atom
sees the effects which were applied by the preceding atom evaluations or
atomspace modifications.

The evaluation of the atom is a call of the `metta` symbol with four arguments:
atom to be evaluated, expected type, context space, and variable bindings. The
expected type of the evaluated atom is `%Undefined%` because we don't have the
syntax for specifying it. The variable bindings are empty at the beginning of
the evaluation.

`metta` symbol itself is a part of the interpreter implementation. It allows
calling the interpreter within the MeTTa program itself. Thus the algorithm of
the evaluation of the `metta` symbol is the algorithm of the interpreter
implementation. This algorithm is listed below in [Evaluation section](#evaluation).
This algorithm is not equal to the Rust implementation of the HE but in many
aspects it is similar and usually one can see the correspondence with the Rust
code.

The algorithm is presented in a form of a program on some Python-like pseudo
programming language.  `<...>` notation is used to embed the statements which
depend on the data structures used because this details are not the part of the
specification. The names of the variables in the pseudo code are started with
`$` sign to differentiate them from MeTTa symbols which are written in the same
way they are used in MeTTa programs. Also there is a `~` operator which
designates the matching of the atom variable with some atom pattern. This
operator is used to make the specification shorter.

Two special functions are not specified: `match_atoms` and `merge_bindings`.
They will be specified in the following sections. For now one can rely on
intuitive understanding how two-side unification and bindings merging works.

Types are equal up to evaluation: two types which do not match as written
are evaluated in the space, and they match if their results do. So
`(VecN $t (+ 1 1))` matches `(VecN $t 2)` (see [reduce_type](#reduce-type-reduce_type)),
and a type which evaluates to `Atom` matches any type, as `Atom` does.

### Evaluation

#### Evaluate atom (metta)

A demand reaches `metta` either as a type, possibly after the values of
variables were substituted into it, or as a type variable whose value in
`$bindings` is a meta-type. The second demands that meta-type, as if it were
written, with one difference: it does not hold an expression. Where `Atom` or
`Expression` would return an unevaluated expression as it is, the expression is
evaluated without a result type demand, and the demand is then applied to each
answer, read through its bindings.

```
Input:
- $atom - atom to be evaluated
- $type - expected type of the result
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [(Atom, Bindings)]

if $atom is a variable which has a value in $bindings:
    # the value stands in its place, as if it were written there
    $atom = <the value of $atom in $bindings, as it was assigned>
if $atom is an expression whose head is a variable with the value Error in $bindings:
    $atom = <$atom with Error as its head>
$metatype =  <meta-type of the $atom>
$through_variable = False
if $type is a variable whose value in $bindings is a meta-type:
    $type = <that meta-type>
    $through_variable = True
if $atom == Empty or $atom ~ (Error ...):
    return [($atom, $bindings)]
elif $through_variable and ($type == Atom or $type == Expression)
        and $metatype == Expression and not <$atom is evaluated already>:
    $results = [($a, $ab) for ($r, $rb) in interpret_expression($atom, %Undefined%, $space, $bindings)
        for ($a, $ab) in metta($r, $type, $space, $rb)]
    <select from $results as in the last case>
elif $type == Atom or $type == $metatype or $metatype == Variable:
    return [($atom, $bindings)]
elif $metatype == Expression and <$atom is evaluated already>:
    # it is not evaluated again, but a demand still applies to it
    $demand = <the value of $type in $bindings if $type is a variable which has one, else $type>
    if $demand in [%Undefined%, Atom, Expression]:
        return [($atom, $bindings)]
    return type_cast($atom, $bindings, $demand, $space)
elif $metatype == Symbol or $metatype == Grounded or $atom == ():
    return type_cast($atom, $bindings, $type, $space)
else:
    $results = interpret_expression($atom, $type, $space, $bindings)
    $error = filter(lambda $a: $a ~ (Error ...), $results)
    $success = filter(lambda $a: not($a ~ (Error ...)), $results)
    if len($success) > 0:
        for $a in $success:
            if <$a is expression>:
                # this is an optimization step
                <mark $a as evaluated>
        return $success
    else:
        return $error
```

#### Cast types (type_cast)

```
Input:
- $atom - atom to cast
- $type - type to cast to
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [(Atom, Bindings)]

$types = <list of the valid types of the $atom from the $space>
if $types == [] and <the $atom has typings which are errors>:
    return [($e, $bindings) for $e in <the errors of those typings>]
$no_match = []
for $t in $types:
    $matches = match_types($t, $type, $space, $bindings):
    if $matches == []:
        $no_match += [$t]
    else:
        return [($atom, $m) for $m in $matches]
return [((Error $atom (BadType $type $t)), $bindings) for $t in $no_match]
```

#### Match types (match_types)

```
Input:
- $type1 - first type
- $type2 - second type
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [Bindings]

# a type variable which has a value stands for it: the other type is
# compared with that value, which the variable keeps; the comparison can
# bind only variables which have no value
$type1 = <$type1 with each variable which has a value in $bindings replaced by it>
$type2 = <$type2 with each variable which has a value in $bindings replaced by it>

if $type1 == %Undefined% or $type1 == Atom
    or $type2 == %Undefined% or $type2 == Atom:
        return [$bindings]

# a type matches an identical type, even if custom matching of an atom
# inside it would refuse that atom
if $type1 == $type2:
    return [$bindings]

# a type variable which has a value stands for it (see Typing, rule 4)
$type1 = <$type1 with each free variable which has a value in $bindings replaced by it>
$type2 = <$type2 with each free variable which has a value in $bindings replaced by it>
$type1 = <$type1 with each %Undefined% replaced by a fresh variable>
$type2 = <$type2 with each %Undefined% replaced by a fresh variable>
$matches = [ $b for $m in match_atoms($type1, $type2) for $b in merge_bindings($m, $bindings) ]
if $matches != []:
    return $matches

# types are equal up to evaluation
$reduced1 = reduce_type($type1, $space, $bindings)
$reduced2 = reduce_type($type2, $space, $bindings)
if $reduced1 == %Undefined% or $reduced1 == Atom
    or $reduced2 == %Undefined% or $reduced2 == Atom:
        return [$bindings]
return [ $b for $m in match_atoms($reduced1, $reduced2) for $b in merge_bindings($m, $bindings) ]
```

#### Reduce type (reduce_type)

Types are equal up to evaluation (see [Typing](#typing), rule 5). A type which
does not match as written is evaluated in the space part by part. So
`(VecN $t (+ 1 1))` matches `(VecN $t 2)`, and `(F True)` matches `Nat` when the
space contains `(= (F True) Nat)`. A type is evaluated with its variables held,
and no step may decide anything about a held variable, because its value
depends on what the variable becomes. An equation applies only if it applies
for every value of the held variables, and no other equation applies for some
of them. An `Atom` parameter holds the syntax of its argument, which `if-equal`
can compare. A demand for the value of a held index can evaluate the
expression supplied for that index, so each demand is a separate suspended
evaluation. Eager comparisons such as `==` wait for their operand values. A
suspended evaluation is restored only when its own placeholder occurs exactly
once in the result. `unify` and `decons-atom` may not take a held variable
apart. A computation that would decide something about a held variable stays
pending, and the steps around it go on. So with `(= (plus Z $m) $m)` and
`(= (plus (S $k) $m) (S (plus $k $m)))`, `(plus (S $n) Z)` becomes
`(S (plus $n Z))`, while `(plus $n Z)` stays, and `(F $b)` with
`(= (F $x) (if (== $x True) Nat Bool))` becomes neither `Nat` nor `Bool`, since
`(F True)` is `Nat` and `(F False)` is `Bool`. Only an evaluation whose answers
are all one atom counts. It runs the space's equations and the pure grounded
operations of the standard library (arithmetic and comparison). A part whose
evaluation calls another grounded operation, has answers which differ or only
errors, or does not finish within a bound the implementation chooses, is left as
written, and its own parts are reduced in the same way, except its head and the
arguments which the head may hold, which stay as written: those of a parameter
of type `Atom` or `Expression`, and every argument of a head which is a
variable, or an expression or grounded atom of no known function type, which may
stand for such a constructor. The type checks performed while evaluating a type
compare types as written.

```
Input:
- $type - type to reduce
- $space - context atomspace
- $bindings - current variable bindings

Output:
- Atom

$type = <$type with the values of $bindings applied>
return reduce_parts($type, $space)

reduce_parts($atom, $space):
if not(<$atom is a non-empty expression>):
    return $atom
$held = <$atom with each variable replaced by a fresh symbol>
# a computation that would decide something about a held symbol is held too
$answers = <evaluate $held in $space as described above>
if len($answers) > 0 and <$answers are all one atom $a> and $a != Empty and not($a ~ (Error ...)):
    return <$a with each held symbol replaced by what it holds>
# the head, and each argument which the head may hold, stay as written
return <$atom with each other argument $c replaced by reduce_parts($c, $space)>
```

`%Undefined%` is the unknown type at any depth: `(List %Undefined%)` matches
`(List String)`, and `(-> %Undefined% %Undefined%)` matches `(-> Number Number)`.
Each occurrence uses a fresh variable rather than an always-matching grounded
atom, so a type variable
matched against it stays free and can still be bound by the other parts of the
types: `(Pair %Undefined% Number)` matches `(Pair $a $a)` with `$a` bound to
`Number`. `Atom` inside a type is not unknown: `(-> Atom Atom)` does not match
`(-> Number Number)`.

Unresolved parts introduced by matching remain fresh type variables in inferred
types and diagnostics. Their generated names are incidental; repeated occurrences
preserve the same unknown. For example, when `dup : (-> $a (Pair $a $a))` is
applied to `x : (List %Undefined%)`, its inferred type is
`(Pair (List $u) (List $u))` for a fresh `$u`, not
`(Pair (List %Undefined%) (List %Undefined%))`. The latter would wrongly allow
the two positions to be refined independently. User-written variables are not
rewritten based on their names.

#### Interpret expression (interpret_expression)

```
Input:
- $atom - atom to be evaluated
- $type - expected type of the result
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [(Atom, Bindings)]

$op = <first item of the $atom tuple>
if <$op is an atom with incorrect type>:
    # it may happen if $op is a function call
    return <list of (Error $op (BadArgType ...)) for each erroneous type found>
$actual_types = <list of the types of the $op>

$errors = []
for $f in <items from $actual_types which are valid function types>:
    match check_if_function_type_is_applicable($atom, $f, $type, $space, $bindings):
        case Err($errs):
            $errors += [($e, $bindings) for $e in $errs]
        case Ok($succs):
            $ret_type = <return type of $f>
            if $ret_type == Expression:
                # it is to prevent Expression working like Atom return type
                $ret_type = %Undefined%
            elif $ret_type == %Undefined%:
                # The declaration says nothing about the result, so the type
                # expected of the call applies to it
                $ret_type = $type
            $result = []
            for $b in $succs:
                for ($a, $b) in interpret_function($atom, $f, $type, $space, $b):
                    result += metta_call($a, $ret_type, $space, $b)
            return $result

$tuples = []
if <$actual_types contains non function types or %Undefined% type>:
    for ($a, $b) in interpret_tuple($atom, $space, $bindings):
        $tuples += metta_call($a, $type, $space, $b)

return $tuples + $errors
```

#### Interpret tuple (interpret_tuple)

```
Input:
- $atom - atom to be evaluated
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [(Atom, Bindings)]

$result = []
$head = <head of the $atom tuple>
$tail = <tail of the $atom tuple>
for ($h, $hb) in metta($head, %Undefined%, $space, $bindings):
    if $h == Empty or $h ~ (Error ...):
        $result += [($h, $hb)]
    else:
        for ($t, $tb) in interpret_tuple($tail, $space, $hb):
            if $t == Empty or $t ~ (Error ...):
                $result += [($t, $tb)]
            else:
                $result += [(<tuple with head $h and tail $t>, $tb)]
return $result
```

#### Check if function type is applicable (check_if_function_type_is_applicable)

Check each typing of the arguments against the corresponding parameter
types. Matching the parts of a type constructor can bind its variables.
An application such as `(F $b)` can compute the same type at different
indices. Where other constraints can still determine its index, leave that
equality pending, even when matching the written applications could choose
an index immediately.

After checking the arguments, resolve each pending equality as its
variables become known. When no further equality can be decided by
conversion, try each syntactic match that can supply bindings for the
remaining comparisons in its group of shared variables. This keeps
syntactically valid open types and the typings supported by different
bindings from the arguments. It does not search for arbitrary inputs to
a type-level function. Report an unresolved or incompatible equality at
its original argument position. These checks do not change evaluation
order.

```
Input:
- $atom - function call to check
- $func_type - function type
- $expected_type - expected return type
- $space - context atomspace
- $bindings - current variable bindings

Output:
- Err([Atom]) | Ok([Bindings])

if <number of arguments in $func_type> != <number of arguments in $atom>:
    return [Err((Error $atom IncorrectNumberOfArguments), $bindings)]

$errors = []
$results = [($bindings, [])]
for $idx in range(1, len($atom)):
    $arg = $atom[$idx]
    $next = []
    for $r in $results:
        $arg_type = $func_type[$idx]
        $known = $r.bindings
        if $arg_type ~ (: $x $t):
            # a dependent position names the argument
            $known = add_var_binding($known, $x, $arg)
            $arg_type = $t
        $check = check_argument_type($arg, $arg_type, $space, $known)
        for $c in $check:
            if $c ~ Err($t):
                $errors += [(Error $atom (BadArgType $idx $arg_type $t))]
            if $c ~ Ok($b, $pending):
                # $pending: the equalities a later argument may decide
                $next += [($b, $r.pending + $pending)]
    $results = $next

# decide the pending equalities as the bindings now allow
$resolved = []
for $r in $results:
    for $solution in solve_pending($r.pending, $r.bindings):
        if $solution ~ Ok($b):
            $resolved += [$b]
        else:
            $errors += [$solution.error]

$next = []
for $r in $resolved:
    $matched = match_types($expected_type, $func_type.last, $space, $r)
    if matched == []:
        $errors += [(Error $atom (BadType $expected_type $func_type.last))]
    else:
        $next += $matched
$results = $next

if len($results) == 0:
    return Err($errors)
else:
    return Ok($results)
```

#### Check argument type (check_argument_type)

```
Input:
- $argument - argument to check
- $expected_type - expected type
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [Err(Type) | Ok(Bindings, PendingEqualities)]

# a meta-type, written or the value of a type variable, takes an argument
# of its kind; an expression is evaluated for a type variable's meta-type
# rather than held, so its own type is checked instead
$kind = <$expected_type if it is a meta-type, or its value in $bindings
         if it is a variable whose value is a meta-type and $argument is
         not an expression>
if $kind == Atom or $kind == <meta-type of the $argument>:
    return [Ok($bindings, [])]

$actual_types = <list of the types of the $argument from the $space>
# a variable has the one type of all its uses (see Typing, rule 2)
$result = []
for $t in $actual_types:
    $matches = <match $expected_type and $t under $bindings,
                deferring dependent comparisons as described above>
    if $matches == []:
        $result += [Err($t)]
    else:
        $result += [Ok($b, $pending) for ($b, $pending) in $matches]
return $result
```

#### Interpret function (interpret_function)
```
Input:
- $atom - atom to be evaluated
- $op_type - type of the function
- $return_type - expected return type
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [(Atom, Bindings)]

$result = []
$op = <head of the $atom tuple>
$args = <tail of the $atom tuple>
$arg_types = <list of the argument types extracted from $op_type, with each
    dependent position (: $x $t) given as $t, keeping track of the positions
    whose type was a variable before applying $bindings>
for ($h, $hb) in metta($op, $op_type, $space, $bindings):
    if $h == Empty or $h ~ (Error ...):
        $result += [($h, $hb)]
    else:
        for ($t, $tb) in interpret_args($args, $arg_types, $space, $hb):
            if $t == Empty or $t ~ (Error ...):
                $result += [($t, $tb)]
            else:
                $result += [(<tuple with head $h and tail $t>, $tb)]
return $result
```

#### Interpret arguments (interpret_args)

```
Input:
- $args - args to be evaluated
- $types - types of the args
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [(Atom, Bindings)]

$result = []
$atom = <head of the $args tuple>
$args_tail = <tail of the $args tuple>
$type = <head of the $types tuple>
$types_tail = <tail of the $types tuple>
if <this argument type was a variable before checking the call>
        and <the type under the current $bindings is a meta-type>:
    $type = %Undefined%
for ($h, $hb) in metta($atom, $type, $space, $bindings):
    if ($h == Empty or $h ~ (Error ...)) and $h != $atom:
        $result += [($h, $hb)]
    else:
        for ($t, $tb) in interpret_args($args_tail, $types_tail, $space, $hb):
            if $t == Empty or $t ~ (Error ...):
                $result += [($t, $tb)]
            else:
                $result += [(<tuple with head $h and tail $t>, $tb)]
return $result
```

#### Call MeTTa expression (metta_call)

```
Input:
- $atom - atom to be evaluated
- $type - expected type of the result
- $space - context atomspace
- $bindings - current variable bindings

Output:
- [(Atom, Bindings)]

if $atom ~ (Error ...):
    return [($atom, $bindings)]

$op = <head atom of the $atom expression>
$args = <tail of the $atom expression>
$results = []
if <$op is executable grounded atom>:
    match <call $op native function passing $args as arguments>:
        case Ok($results):
            $results = [metta($r, $type, $space, $mb) for ($r, $rb) in $results for $mb in merge_bindings($rb, $bindings)]
        case RuntimeError($message):
            return [(Error $atom <symbol atom containing $message>)]
        case NoReduce:
            return [($atom, $bindings)]
        case IncorrectArgument:
            return [($atom, $bindings)]
else:
    $query_output = query($space, (= $atom $X))
    if len($query_output) > 0:
        for $rb in $query_output:
            for $mb in merge_bindings($rb, $bindings):
                if not(<$mb has loop bindings>) and <$mb contains value for the $X variable>:
                    $x = <get value of the $X variable from $mb>
                    $results += [metta($x, $type, $space, $mb)]
    else:
        $results += [($atom, $bindings)]

if len($results) == 0:
    return [(Empty, $bindings)]
else:
    return $results
```

### Matching

This section explains the atom matching algorithm. The result of matching is
list of variable binding sets. If two atoms matched don't contain grounded
atoms with custom matching procedure then the result of matching is exactly one
binding set (because two atoms are either equal or not). But in general case
custom matching is possible and the result may be a list of binding sets.

Each binding is a set of two kinds of relations. First kind of relation is
assigning a value to a variable. This relation is designated by `<-` arrow. For
example `$x <- SomeValue` means the symbol atom `SomeValue` is assigned to the
variable `$x`.  Second kind of relation is equality of two variables. This
relation is designated by `=` sign. For eample `$x = $y` means variables `$x`
and `$y` are equal. The equality means variables have equal or matchable
values. The full set of bindings is designated using curly braces with
relations inside listed using comma. For example: `{ $x <- SomeValue, $x = $y
}`. The order of relations doesn't matter.

For a sake of simplicity I used operations `+` and `-` in algorithms below to
explain how binding set is modified. For example `$bindings - { $b <- $b_value
} + { $a = $b }` means one need remove relation `$b <- $b_value` from $bindings
and add relation `$a = $b`.

#### Match atoms (match_atoms)

```
Input:
- $left - atom to be evaluated
- $right - expected type of the result

Output:
- [Bindings]

$ml = <meta type of the $left atom>
$mr = <meta type of the $right atom>
$result = [{}] 

if $ml == Symbol and $mr == Symbol and $left == $right:
    $result = [{}]
elif $ml == Variable and $mr == Variable:
    $result = [{ $left = $right }]
elif $ml == Variable:
    $result = [{ $left <- $right }]
elif $mr == Variable:
    $result = [{ $right <- $left }]
elif $ml == Expression and $mr == Expression and len($left) == len($right):
    for $i in range(0, len($left)):
        $sub = match_atoms($left[$i], $right[$i])
        $next = []
        for $a in $result:
            for $b in $sub:
                $next += merge_bindings($a, $b)
        $result = $next
elif $ml == Grounded and <$left has custom matching implementation>:
    $result = <call $left custom matching on $right>
elif $mr == Grounded and <$right has custom matching implementation>:
    $result = <call $right custom matching on $left>
elif $ml == Grounded and $mr == Grounded:
    $result = [{}]
else:
    $result = []

return filter(lambda $b: <$b doesn't have variable loops>, $results)
```

#### Merge bindings (merge_bindings)

```
Input:
- $left - variable bindings
- $right - variable bindings

Output:
- [Bindings]

$result = [$left]
for $rel in <set of "assign value to var" or "vars are equal" relations of $right>:
    if <$rel is "assign value $val to var $var" relation>:
        $result = [ add_var_binding($r, $var, $val) for $r in $result]
    if <$rel is "var $a is equal to var $b">:
        $result = [ add_var_equality($r, $a, $b) for $r in $result]
return $result
```

#### Add variable binding to binding set (add_var_binding)

```
Input:
- $bindings - variable bindings
- $var - variable atom
- $val - value atom

Output:
- [Bindings]

$prev = <value of $var in $bindings or None>
if $prev is None:
    return [$bindings + { $var <- $val }]
elif $val == $prev:
    return [$bindings]
else:
    $match = match_atoms($prev, $val)
    for $b in $match:
        $result += merge_bindings($bindings, $b)
    return $result
```

#### Add variable equality to binding set (add_var_equality)

```
Input:
- $bindings - variable bindings
- $a - first variable atom
- $b - second variable atom

Output:
- [Bindings]

$a_value = <value of $a in $bindings or None>
$b_value = <value of $b in $bindings or None>

if $a_value is None or $b_value is None or $a_value == $b_value:
    return [$bindings - { $b <- $b_value } + { $a = $b }]
else:
    $result = []
    $match = match_atoms($a_value, $b_value)
    for $b in $match:
        $result += merge_bindings($bindings, $b)
    return $result
```

## Standard library
