;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Types as propositions can be used in MeTTa but with nuances
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Entities
(: Entity Type)
(: Socrates Entity)
(: Plato Entity)

; Predicates (functions) from `Entity` to `Type`
(: Human (-> Entity Type))
(: Mortal (-> Entity Type))

; `(Mortal Plato)` is an expression of `Type` type
; It represents the proposition "Plato is mortal"
; but doesn't mean this proposition is inhabited/proven
!(assertEqual
  (get-type (Mortal Plato))
  Type)

; A function type as an implication
; `HumansAreMortal` represents the implication:
; "For all x, if Human(x) then Mortal(x)"
(: HumansAreMortal (-> (Human $t) (Mortal $t)))
; NOTE: MeTTa doesn't differentiate between type constructors and
;       other symbols (including functional) of the same type, so
;       `HumansAreMortal` is an axiom here. A universally quantified
;       proposition can also be proven, by a function of a dependent
;       type whose equations MeTTa checks (see d6_proofs.metta), but
;       MeTTa doesn't check that such a function is total.

; These might be considered as assertions that Plato and
; Socrates are Humans:
(: SocratesIsHuman (Human Socrates))
(: PlatoIsHuman (Human Plato))

; `(HumansAreMortal SocratesIsHuman)` might be considered
; as a proof that that `(Mortal Socrates)`.
!(assertEqual
  (get-type (HumansAreMortal SocratesIsHuman))
  (Mortal Socrates))
; Bad typing
!(assertEqualToResult
  (get-type (HumansAreMortal (Human Socrates)))
  ())

; We can write this code, but it will make not too much
; difference for the assertion that "all humans are mortal"
(: SocratesIsMortal (Mortal Socrates))
(= (HumansAreMortal SocratesIsHuman) SocratesIsMortal)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Equalities themselves are typed. If some equality is well-typed,
; it means that it can be true. Equality is of Atom type.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
!(assertEqual
  (get-type (= SocratesIsMortal (HumansAreMortal SocratesIsHuman)))
  %Undefined%)
; This equality is well-typed, because both its arguments are of `Type`.
; It doesn't mean they are both inhabited (true propositions), and
; it doesn't mean that the equality itself is true (an inhabited type).
!(assertEqual
  (get-type (= (Mortal Socrates) (Mortal Plato)))
  %Undefined%)
; Wrong proof
!(assertEqualToResult
  (get-type (= SocratesIsMortal (HumansAreMortal PlatoIsHuman)))
  ())
; Wrong equalities
!(assertEqualToResult
  (get-type (= SocratesIsHuman PlatoIsHuman))
  ())
!(assertEqualToResult
  (get-type (= SocratesIsHuman SocratesIsMortal))
  ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A standard type-theoretic way of saying that some equality is true
; is to present an instance of the corresponding equality type.
; A dependent argument type `(: $x $T)` names the argument, so the
; type of `(Refl x)` mentions `x` itself rather than its type.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(: Refl (-> (: $x $T) (= $x $x)))
!(assertEqual
  (get-type (Refl Socrates))
  (= Socrates Socrates))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Another (MeTTa) way is to have explicit reduction of types to True
; (equalities over equalities), although a more practical way would
; be just to use a dedicated comparison operator.
; Notice that this code works, although T is declared as of Type type,
; because the type of equality expressions is Atom, which can be
; matched against any other type. Such permissiveness allows using
; `=` in custom type systems.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(: T Type)
(= (= $x $x) T)

; These equalities will be true
!(assertEqual
  (= SocratesIsMortal (HumansAreMortal SocratesIsHuman))
  T)
!(assertEqual
  (= (+ 1 1) (- 3 1))
  T)

; One can also define an equality for directly inhabited types
(= (= $type T)
   (match &self (: $x $type) T))
!(assertEqual
  (= (Mortal Socrates) T)
  T)

; It will not immediately work for implications
!(assertEqualToResult
  (= (Mortal Plato) T)
  ())

; But we can add 'reasoning'
(= (= $type T)
   (match &self (: $impl (-> $cause $type))
      ; This kind of rule interferes with common types like
      ; `(: return (-> $t $t))`. Presence of such type in a codebase triggers the
      ; rule and as result goes into an infinite loop:
      ; ((Mortal Plato) T) -> (: return (-> $t $t)) -> ((Mortal Plato) T).
      ; == check is added to prevent the loop.
      (if (== $cause $type) (empty) (= $cause T))))
!(assertEqual
  (= (Mortal Plato) T)
  T)
(: Sam Entity)
!(assertEqualToResult
  (= (Human Sam) T)
  ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Types by themselves will not be reduced
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
!(assertEqualToResult
   (Mortal Plato)
  ((Mortal Plato)))
; Refl rule itself equals to True
!(assertEqual
  (= (= $x $x) T)
  T)

; We can also add direct equalities
; (= (Human Socrates) T)
(= (Human Plato) T)
(= (Mortal Socrates) T)
(= (Mortal $x) (Human $x))
; Then, the type of type itself will be reduced
!(assertEqual
  (Mortal Plato)
  T)

; We can even try backward chaining
(: ift (-> Type $t $t))
(= (ift T $then) $then)
!(assertEqualToResult
  (ift (Mortal $x) $x)
  (Socrates Plato))
