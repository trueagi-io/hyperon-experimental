;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
Auto type-checking can be enabled
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
!(pragma! type-check auto)

; checking grounded types
!(assertEqualToResult
   (+ 5 "S")
  ((Error (+ 5 "S") (BadArgType 2 Number String))))
!(assertEqualToResult
   (== 5 "S")
  ((Error (== 5 "S") (BadArgType 2 Number String))))

; declaring some custom types
(: Entity Type)
(: Socrates Entity)
(: Human (-> Entity Type))
(: Mortal (-> Entity Type))
(: HumansAreMortal (-> (Human $t) (Mortal $t)))
(: SocratesIsHuman (Human Socrates))
(: SamIsMortal (Mortal Sam))

; well typed
(HumansAreMortal SocratesIsHuman)
(== Mortal Human)

; equations are checked too: the pattern gives `$h` the type of its
; position, and the body must agree with it
(: mortalOf (-> (Human $t) (Mortal $t)))
(= (mortalOf $h) (HumansAreMortal $h))

; badly typed examples produce `Error` grounded values describing the issue:
!(assertEqualToResult
   (== SocratesIsHuman SamIsMortal)
  ((Error (== SocratesIsHuman SamIsMortal) (BadArgType 2 (Human Socrates) (Mortal Sam)))))
!(assertAlphaEqualToResult
   (HumansAreMortal (Human Socrates))
  ((Error (HumansAreMortal (Human Socrates)) (BadArgType 1 (Human $t) Type))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; `collapse` evaluates its argument, so it shows a type error
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
!(assertEqualToResult
   (collapse (+ 5 "S"))
   (((Error (+ 5 "S") (BadArgType 2 Number String)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; `match` does not perform type checking on its pattern,
; so it accepts a badly typed expression, which is expected.
; It can be useful to deal with "wrong" MeTTa programs on
; a meta-level in MeTTa itself, so this behavior of `match`
; allows us to write code that analyzes badly typed expressions
; within MeTTa (e.g. for self-reflective genetic programming).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(match &self (== SocratesIsHuman SamIsMortal) Really?)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; internal call doesn't pass type check even if wrapped
; by a function with type parameter:
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; let checks the value it binds: its pattern has the value's type
!(assertEqualToResult
   (get-type (let $x (+ 5 "S") $x))
   ())

(: f (-> $t Number))
!(assertEqualToResult
   (f (+ 5 "S"))
   ((Error (+ 5 "S") (BadArgType 2 Number String))))
