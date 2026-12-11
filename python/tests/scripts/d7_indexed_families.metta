;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Indexed families and computed types
;
; A type may depend on a value, and a type may be computed by evaluation.
; Automatic type checking then checks how a function changes the indices.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
!(pragma! type-check auto)

(: Nat Type)
(: Z Nat)
(: S (-> Nat Nat))
(: plus (-> Nat Nat Nat))
(= (plus Z $m) $m)
(= (plus (S $n) $m) (S (plus $n $m)))

; Vectors indexed by their length. The length is part of a vector's type,
; `(Vec $t $n)`, so `$n` is an ordinary type variable which matching the
; arguments fills in. A function which takes an index's value as an
; argument names it with a binder instead, as `replicate`'s `(: $n Nat)` in
; d3_deptypes.metta.
(: Vec (-> Type Nat Type))
(: Nil (Vec $t Z))
(: Cons (-> $t (Vec $t $n) (Vec $t (S $n))))

; The length of an appended vector is computed by `plus`.
(: append (-> (Vec $t $n) (Vec $t $m) (Vec $t (plus $n $m))))
(= (append Nil $ys) $ys)
(= (append (Cons $x $xs) $ys) (Cons $x (append $xs $ys)))
!(assertEqual
  (get-type (append (Cons 1 (Cons 2 Nil)) (Cons 3 Nil)))
  (Vec Number (S (S (S Z)))))
; Dropping an element changes the length, so this equation is refused.
!(assertEqualToResult
  (get-type (= (append (Cons $x $xs) $ys) (append $xs $ys)))
  ())

; Matching `Cons` tells the type checker the length is a successor, so
; `head` needs no case for `Nil`, and an empty vector is refused.
(: head (-> (Vec $t (S $n)) $t))
(= (head (Cons $x $xs)) $x)
!(assertEqual
  (get-type (head (append (Cons 1 Nil) Nil)))
  Number)
!(assertEqualToResult
  (get-type (head (append Nil Nil)))
  ())

; Both vectors have the length `$n`, so `zip` pairs every element.
(: Pair (-> Type Type Type))
(: MkPair (-> $a $b (Pair $a $b)))
(: zip (-> (Vec $a $n) (Vec $b $n) (Vec (Pair $a $b) $n)))
(= (zip Nil Nil) Nil)
(= (zip (Cons $x $xs) (Cons $y $ys)) (Cons (MkPair $x $y) (zip $xs $ys)))
!(assertEqual
  (zip (Cons 1 (Cons 2 Nil)) (Cons "a" (Cons "b" Nil)))
  (Cons (MkPair 1 "a") (Cons (MkPair 2 "b") Nil)))
!(assertEqualToResult
  (get-type (zip (Cons 1 Nil) (Cons "a" (Cons "b" Nil))))
  ())

; `(Fin $n)` has the `$n` numbers below `$n`, so `lookup` cannot read past
; the end of a vector.
(: Fin (-> Nat Type))
(: FZ (Fin (S $n)))
(: FS (-> (Fin $n) (Fin (S $n))))
(: lookup (-> (Fin $n) (Vec $t $n) $t))
(= (lookup FZ (Cons $x $xs)) $x)
(= (lookup (FS $i) (Cons $x $xs)) (lookup $i $xs))
!(assertEqual
  (lookup (FS FZ) (Cons 10 (Cons 20 Nil)))
  20)
!(assertEqualToResult
  (get-type (lookup (FS (FS FZ)) (Cons 10 (Cons 20 Nil))))
  ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Types computed from values
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The type of a message's payload depends on its tag. `case`, `if` and `==`
; evaluate while types are compared.
(= (Payload $tag) (case $tag ((0 Number) (1 String) ($_ Bool))))
(: Message Type)
(: Sent (-> Number %Undefined% Message))
(: message (-> (: $tag Number) (Payload $tag) Message))
(= (message $tag $payload) (Sent $tag $payload))
!(assertEqual (message 0 42) (Sent 0 42))
!(assertEqual (message 1 "hello") (Sent 1 "hello"))
!(assertEqualToResult (get-type (message 1 42)) ())

; A format computes the types of the arguments a template formats.
(: Format Type)
(: End Format)
(: Num (-> Format Format))
(: Text (-> Format Format))
(= (ArgTypes End) ())
(= (ArgTypes (Num $rest)) (let $types (ArgTypes $rest) (cons-atom Number $types)))
(= (ArgTypes (Text $rest)) (let $types (ArgTypes $rest) (cons-atom String $types)))
(: format (-> String (: $f Format) (ArgTypes $f) String))
(= (format $template $f $args) (format-args $template $args))
!(assertEqual
  (format "{} {}" (Num (Text End)) (3 "apples"))
  "3 apples")
!(assertEqualToResult
  (get-type (format "{} {}" (Num (Text End)) ("three" "apples")))
  ())

; A function's type may be computed too.
(= (Endo $t) (-> $t $t))
(: twice (Endo Nat))
(= (twice $n) (plus $n $n))
!(assertEqual (get-type (twice (S Z))) Nat)
!(assertEqual (twice (S Z)) (S (S Z)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; An index is the argument as written
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A dependent position binds the argument, so `let` with a variable pattern
; puts the value into the type.
(: Equal (-> Nat Nat Type))
(: Refl (-> (: $x Nat) (Equal $x $x)))
!(assertEqual
  (get-type (let $n (S Z) (Refl $n)))
  (Equal (S Z) (S Z)))

; A computed function type may be dependent too.
(= (Reflexive $t) (-> (: $x $t) (Equal $x $x)))
(: reflexive (Reflexive Nat))
(= (reflexive $n) (Refl $n))
!(assertEqual (get-type (reflexive (S Z))) (Equal (S Z) (S Z)))
!(assertEqual (reflexive (S Z)) (Refl (S Z)))

; Typing never runs a side effect: conversion evaluates only equations and
; pure operations, so the counter keeps its value. The value Refl receives is
; then unknown: one value, which both indices name.
!(bind! &counter (new-state 0))
(= (tick) (let $u (change-state! &counter (+ (get-state &counter) 1)) Z))
!(assertEqual (let (Equal $left $right) (get-type (Refl (tick))) (== $left $right)) True)
!(assertEqual (get-state &counter) 0)
