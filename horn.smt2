(set-logic HORN)
(declare-fun __k1 (Int) Bool)

; ∀y : Int, true → ∀z : Int, __k1(y) → ∀c : Bool, c = 0 <= z → ∀v : Bool, v = 0 <= z and v = c → v
(assert (forall ((y Int))
   (=> true (forall ((z Int))
      (=> (__k1 y) (forall ((c Bool))
         (=> (= c (<= 0 z)) (forall ((v Bool))
            (=> (and (= v (<= 0 z)) (= v c)) v)))))))))

(check-sat)
(get-model)
