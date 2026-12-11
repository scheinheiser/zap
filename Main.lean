import Zap
import Std.Data.HashMap

open Std (HashMap)

def main : IO Unit := do
  -- λ x. let one = 1 in add x one
  let _expr : Core.Term := .lam "x" (.bind false "one" (.const $ .int 1) (.app (.app (.var "add") (.var "x")) (.var "one")))

  -- λ x. if x then false else true
  let _ifexpr : Core.Term := .lam "x" (.«if» (.var "x") (.const $ .bool false) (.const $ .bool true))

  -- sum :: n:Int → { v : Int | 0 ≤ v ∧ n ≤ v }
  let sum_ty : Core.Ty := .arrow "n" (Core.rawBase .int) (.refined .int (.known "v" (.bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.var "n") (.var "v")))))

  -- let rec sum = λ n. if (n ≤ 0) then 0 else (let n' = sub n 1 in let t' = sum n' in add n' t') in sum 5
  let recexpr : Core.Term :=
    .bind true "sum"
      (.annot
        (.lam "n" $
           .«if» (.app (.app (.var "leq") (.var "n")) (.const $ .int 0))
                 (.const $ .int 0)
                 (.bind false "n_" (.app (.app (.var "sub") (.var "n")) (.const $ .int 1))
                   (.bind false "t_" (.app (.var "sum") (.var "n_"))
                     (.app (.app (.var "add") (.var "n_")) (.var "t_")))))
        sum_ty)
      (.app (.var "sum") (.const $ .int 5))

  -- bool expected :: x:Bool → { b : Bool | b = ¬x }
  -- int expected :: { x : Int | x ≥ 0 } → { v : Int | x < v }
  -- rec expected :: { v : Int | 0 ≤ v ∧ 5 ≤ v }
  -- add :: x:Int → y:Int → { v : Int | v = x + y }
  -- sub :: x:Int → y:Int → { v : Int | v = x - y }
  -- leq :: x:Int → y:Int → { v : Bool | v = x ≤ y }
  let _bool_expected_ty : Core.Ty := .arrow "x" (Core.rawBase .bool) (.refined .bool (.known "b" (.bin .eq (.var "b") (.not (.var "x")))))
  let _int_expected_ty : Core.Ty := .arrow "_" (.refined .int (.known "x" $ .bin .geq (.var "x") (.num 0))) (.refined .int (.known "v" $ .bin .lt (.var "x") (.var "v")))
  let rec_expected_ty : Core.Ty := .refined .int (.known "v" $ .bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.var "v") (.num 5)))
  let add_ty : Core.Ty := .arrow "x" (Core.rawBase .int) (.arrow "y" (Core.rawBase .int) $ .refined .int (.known "v" $ .bin .eq (.var "v") (.bin .plus (.var "x") (.var "y"))))
  let sub_ty : Core.Ty := .arrow "x" (Core.rawBase .int) (.arrow "y" (Core.rawBase .int) $ .refined .int (.known "v" $ .bin .eq (.var "v") (.bin .sub (.var "x") (.var "y"))))
  let leq_ty : Core.Ty := .arrow "x" (Core.rawBase .int) (.arrow "y" (Core.rawBase .int) $ .refined .bool (.known "v" $ .bin .eq (.var "v") (.bin .leq (.var "x") (.var "y"))))
  let geq_ty : Core.Ty := .arrow "x" (Core.rawBase .int) (.arrow "y" (Core.rawBase .int) $ .refined .bool (.known "v" $ .bin .eq (.var "v") (.bin .geq (.var "x") (.var "y"))))

  match StateT.run' (Check.check ([("add", add_ty), ("sub", sub_ty), ("leq", leq_ty), ("geq", geq_ty)] |> HashMap.ofList) recexpr rec_expected_ty) 0 with
  | .inl c => IO.println ∘ Z3.ofConstr $ c
  | .inr e => IO.println e
