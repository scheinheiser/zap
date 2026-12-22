; generated from test.zap
(set-logic HORN)

; =============== horn variables ===============
(declare-fun __k5 (Int Int) Bool)

; =============== program constraints ===============
; (∀x : Int, true → ∀c : Bool, c = x >= 0 → (∀__t11 : Int, c → ∀__t7 : Int, __t7 = x → __k5(__t7, x)) ∧ (∀__t11 : Int, ¬c → ∀v : Int, v = 0 - x → __k5(v, x))) ∧ (∀y : Int, true → ∀z : Int, __k5(z, y) → ∀c : Bool, c = 0 <= z → ∀v : Bool, v = 0 <= z and v = c → v)
(assert (forall ((x Int) (__t7 Int) (__t11 Int) (c Bool))
   (=> (and (= __t7 x) (and c (= c (>= x 0)) true)) (__k5 __t7 x))))
(assert (forall ((x Int) (v Int) (__t11 Int) (c Bool))
   (=> (and (= v (- 0 x)) (and (not c) (= c (>= x 0)) true)) (__k5 v x))))
(assert (forall ((y Int) (v Bool) (c Bool) (z Int))
   (=> (and (= v (<= 0 z)) (= v c) (and (= c (<= 0 z)) (and (__k5 z y) true))) v)))

(check-sat)
(get-model)
