; generated from test.zap
(set-logic HORN)

(declare-rel __k5 (Int))

; (∀x : Int, true → ∀c : Bool, c = x >= 0 → (∀__t11 : Int, c → ∀__t7 : Int, __t7 = x → __k5(x)) ∧ (∀__t11 : Int, ¬c → ∀v : Int, v = 0 - x → __k5(x))) ∧ (∀y : Int, true → ∀z : Int, __k5(y) → ∀c : Bool, c = 0 <= z → ∀v : Bool, v = 0 <= z and v = c → v)
(rule (forall ((x Int))
   (=> true (forall ((c Bool))
      (=> (= c (>= x 0)) (forall ((__t11 Int))
         (=> c (forall ((__t7 Int))
            (=> (= __t7 x) (__k5 x))))))))))
(rule (forall ((x Int))
   (=> true (forall ((c Bool))
      (=> (= c (>= x 0)) (forall ((__t11 Int))
         (=> (not c) (forall ((v Int))
            (=> (= v (- 0 x)) (__k5 x))))))))))
(rule (forall ((y Int))
   (=> true (forall ((z Int))
      (=> (__k5 y) (forall ((c Bool))
         (=> (= c (<= 0 z)) (forall ((v Bool))
            (=> (and (= v (<= 0 z)) (= v c)) v)))))))))

(check-sat)
