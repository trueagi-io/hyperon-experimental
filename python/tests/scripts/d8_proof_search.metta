;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Proof search with dependent rules
;
; Facts are typed constants and rules are dependent function types, so a
; proof is a term whose type is the proved statement. A backward chainer
; finds proofs, and the type checker checks every proof it finds. The
; chainer is an untyped search over the space's declarations, so this file
; does not turn on automatic type checking: the search needs no trust,
; because `get-type`, the trusted checker, checks what it returns.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(: Entity Type)
(: Socrates Entity)
(: Plato Entity)

(: Athenian (-> Entity Type))
(: Greek (-> Entity Type))
(: Human (-> Entity Type))
(: Mortal (-> Entity Type))

(: socrates-is-athenian (Athenian Socrates))
(: plato-is-human (Human Plato))

; A rule names the entity it applies to, and its conclusion is about that
; entity: `(mortal-if-human Plato plato-is-human)` proves `(Mortal Plato)`.
(: greek-if-athenian (-> (: $x Entity) (Athenian $x) (Greek $x)))
(: human-if-greek (-> (: $x Entity) (Greek $x) (Human $x)))
(: mortal-if-human (-> (: $x Entity) (Human $x) (Mortal $x)))

!(assertEqual
  (get-type (mortal-if-human Plato plato-is-human))
  (Mortal Plato))

; The chainer looks a goal up among the facts or proves it by a rule whose
; conclusion it unifies with. Unifying the conclusion `(Mortal $x)` with the
; goal names the entity, so the rule's premise is about it.
(: Nat Type)
(: Z Nat)
(: S (-> Nat Nat))
(= (prove $goal $depth)
   (match &self (: $proof $goal) $proof))
(= (prove $goal (S $depth))
   (match &self (: $rule (-> (: $x $domain) $premise $goal))
     (match &self (: $x $domain)
       (let $evidence (prove $premise $depth) ($rule $x $evidence)))))

!(assertEqual
  (prove (Mortal Socrates) (S (S (S (S Z)))))
  (mortal-if-human Socrates
    (human-if-greek Socrates (greek-if-athenian Socrates socrates-is-athenian))))
; Too little depth finds nothing.
!(assertEqualToResult
  (prove (Mortal Socrates) (S Z))
  ())
; A goal with a variable finds the entities it holds for, with their proofs.
!(assertEqualToResult
  (prove (Mortal $who) (S (S (S (S Z)))))
  ((mortal-if-human Plato plato-is-human)
   (mortal-if-human Socrates
     (human-if-greek Socrates (greek-if-athenian Socrates socrates-is-athenian)))))
; Nothing proves that Plato is Greek.
!(assertEqualToResult
  (prove (Greek Plato) (S (S (S (S Z)))))
  ())

; The chainer is not trusted: the type checker checks what it returns.
!(assertEqual
  (let $proof (prove (Mortal Socrates) (S (S (S (S Z))))) (get-type $proof))
  (Mortal Socrates))
; A proof about another entity is refused.
!(assertEqualToResult
  (get-type (mortal-if-human Socrates plato-is-human))
  ())
