;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Proofs by induction
;
; A universally quantified proposition is a dependent function type: a
; function of type `(-> (: $n Nat) (Equal (plus $n Z) $n))` gives, for every
; `$n`, evidence that `n + 0 = n`. Automatic type checking checks each of its
; equations against this type, with the pattern's variables held fixed, and
; compares types up to evaluation, so `(plus (S $n) Z)` and
; `(S (plus $n Z))` are the same type.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
!(pragma! type-check auto)

(: Nat Type)
(: Z Nat)
(: S (-> Nat Nat))

(: plus (-> Nat Nat Nat))
(= (plus Z $m) $m)
(= (plus (S $n) $m) (S (plus $n $m)))

; Equality of natural numbers, and its only evidence: `(Refl x)` shows
; `x = x`, and a type which evaluates to `(Equal x x)` is shown by it too.
(: Equal (-> Nat Nat Type))
(: Refl (-> (: $x Nat) (Equal $x $x)))

!(assertEqual
  (get-type (Refl (plus (S Z) (S Z))))
  (Equal (S (S Z)) (S (S Z))))

; Equality is a congruence, symmetric and transitive. Each function matches
; `Refl`: matching `(Refl $a)` against `(Equal $a $b)` makes `$b` the same as
; `$a`, so each result needs only `$a`.
(: cong-S (-> (Equal $a $b) (Equal (S $a) (S $b))))
(= (cong-S (Refl $a)) (Refl (S $a)))
(: sym (-> (Equal $a $b) (Equal $b $a)))
(= (sym (Refl $a)) (Refl $a))
(: trans (-> (Equal $a $b) (Equal $b $c) (Equal $a $c)))
(= (trans (Refl $a) (Refl $a)) (Refl $a))

; n + 0 = n. The base case holds by evaluation; the step applies `cong-S`
; to the induction hypothesis, the recursive call.
(: plus-zero (-> (: $n Nat) (Equal (plus $n Z) $n)))
(= (plus-zero Z) (Refl Z))
(= (plus-zero (S $n)) (cong-S (plus-zero $n)))

; n + (1 + m) = 1 + (n + m)
(: plus-succ (-> (: $n Nat) (: $m Nat) (Equal (plus $n (S $m)) (S (plus $n $m)))))
(= (plus-succ Z $m) (Refl (S $m)))
(= (plus-succ (S $n) $m) (cong-S (plus-succ $n $m)))

; n + m = m + n, from the two lemmas
(: plus-comm (-> (: $n Nat) (: $m Nat) (Equal (plus $n $m) (plus $m $n))))
(= (plus-comm Z $m) (sym (plus-zero $m)))
(= (plus-comm (S $n) $m)
   (trans (cong-S (plus-comm $n $m)) (sym (plus-succ $m $n))))

; (n + m) + k = n + (m + k)
(: plus-assoc (-> (: $n Nat) (: $m Nat) (: $k Nat)
  (Equal (plus (plus $n $m) $k) (plus $n (plus $m $k)))))
(= (plus-assoc Z $m $k) (Refl (plus $m $k)))
(= (plus-assoc (S $n) $m $k) (cong-S (plus-assoc $n $m $k)))

; A proof is a program: its type states the instance it proves, and running
; it gives the evidence.
!(assertEqual
  (get-type (plus-comm (S Z) (S (S Z))))
  (Equal (S (S (S Z))) (S (S (S Z)))))
!(assertEqual
  (plus-comm (S Z) (S (S Z)))
  (Refl (S (S (S Z)))))

; A wrong step is refused when it is added. This step forgets the lemma
; `plus-succ`: the declaration asks for
; `(Equal (S (plus $n $m)) (plus $m (S $n)))`, once `(plus (S $n) $m)` is
; evaluated, and `cong-S` gives `(Equal (S (plus $n $m)) (S (plus $m $n)))`.
; `plus-succ` is what relates `(plus $m (S $n))` to `(S (plus $m $n))`.
!(assertEqualToResult
  (get-type (= (plus-comm (S $n) $m) (cong-S (plus-comm $n $m))))
  ())
; So is evidence for a claim which is false for some `$n`.
!(assertEqualToResult
  (get-type (= (plus-zero (S $n)) (Refl (S Z))))
  ())

; MeTTa checks that each equation has the declared type, not that the
; equations cover every case or that the recursion ends. A proof also needs
; these: `(= (loop $n) (loop $n))` has every type it is declared with. The
; type of an equation is the result type `=` is declared with, `%Undefined%`,
; when the equation is typed, and nothing when it is not, as for the wrong
; steps above: so this equation is accepted.
(: loop (-> (: $n Nat) (Equal $n (S $n))))
!(assertEqual
  (get-type (= (loop $n) (loop $n)))
  %Undefined%)
