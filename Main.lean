import Zap
import Std.Data.HashMap

open Std (HashMap)

-- bool expected :: x:Bool → { b : Bool | b = ¬x }
-- int expected :: { x : Int | x ≥ 0 } → { v : Int | x < v }
-- rec expected :: { v : Int | 0 ≤ v ∧ 5 ≤ v }
-- abs expected :: x:Int → { v : Int | 0 ≤ v ∧ x ≤ v }
-- add :: x:Int → y:Int → { v : Int | v = x + y }
-- sub :: x:Int → y:Int → { v : Int | v = x - y }
-- leq :: x:Int → y:Int → { v : Bool | v = x ≤ y }
def _bool_expected_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .bool) (.refined .bool (.known "b" (.bin .eq (.var "b") (.not (.var "x")))))
def _int_expected_ty : CT Core.Ty := do pure $ .arrow "_" (.refined .int (.known "x" $ .bin .geq (.var "x") (.num 0))) (.refined .int (.known "v" $ .bin .lt (.var "x") (.var "v")))
def _rec_expected_ty : CT Core.Ty := do pure $ .refined .int (.known "v" $ .bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.var "v") (.num 5)))
def abs_expected_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.refined .int (.known "v" $ .bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.var "x") (.var "v"))))
def add_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .int (.known "v" $ .bin .eq (.var "v") (.bin .plus (.var "x") (.var "y"))))
def sub_ty : CT Core.Ty := do pure $ .arrow "_x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .int (.known "v" $ .bin .eq (.var "v") (.bin .sub (.var "_x") (.var "y"))))
def leq_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .bool (.known "v" $ .bin .eq (.var "v") (.bin .leq (.var "x") (.var "y"))))
def geq_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .bool (.known "v" $ .bin .eq (.var "v") (.bin .geq (.var "x") (.var "y"))))

def testExprs : CT Z3.Expr := do
  -- λ x. let one = 1 in add x one
  let _expr : Core.Term := .lam "x" (.bind false "one" (.const $ .int 1) (.app (.app (.const $ .var "add") (.const $ .var "x")) (.const $ .var "one")))

  -- λ x. if x then false else true
  let _ifexpr : Core.Term := .lam "x" (.«if» (.const $ .var "x") (.const $ .bool false) (.const $ .bool true))

  -- sum :: n:Int → { v : Int | 0 ≤ v ∧ n ≤ v }
  let sum_ty : Core.Ty := .arrow "n" (← Core.rawBase .int) (.refined .int (.known "v" (.bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.var "n") (.var "v")))))

  -- let rec sum = λ n. if (n ≤ 0) then 0 else (let n' = sub n 1 in let t' = sum n' in add n' t') in sum 5
  let _recexpr : Core.Term :=
    .bind true "sum"
      (.annot
        (.lam "n" $
           .«if» (.app (.app (.const $ .var "leq") (.const $ .var "n")) (.const $ .int 0))
                 (.const $ .int 0)
                 (.bind false "n_" (.app (.app (.const $ .var "sub") (.const $ .var "n")) (.const $ .int 1))
                   (.bind false "t_" (.app (.const $ .var "sum") (.const $ .var "n_"))
                     (.app (.app (.const $ .var "add") (.const $ .var "n_")) (.const $ .var "t_")))))
        sum_ty)
      (.app (.const $ .var "sum") (.const $ .int 5))

  -- λ x. if geq x 0 then x else sub 0 x
  let absexpr : Core.Term :=
    .lam "x" $
      .«if» (.app (.app (.const $ .var "geq") (.const $ .var "x")) (.const $ .int 0))
            (.const $ .var "x")
            (.app (.app (.const $ .var "sub") (.const $ .int 0)) (.const $ .var "x"))

  match StateT.run' (Check.check ([("add", ← add_ty), ("sub", ← sub_ty), ("leq", ← leq_ty), ("geq", ← geq_ty)] |> HashMap.ofList) absexpr (← abs_expected_ty)) 0 with
  | .inl c => pure (Z3.ofConstr c)
  | .inr e => fail e

def main : IO Unit :=
  match StateT.run' testExprs 0 with
  | .inl c => IO.println c
  | .inr e => IO.println e

#eval StateT.run' (do StateT.run' (Check.synth ([("sub", ← sub_ty), ("x", ← Core.rawBase .int)] |> HashMap.ofList) (.app (.const $ .var "sub") (.const $ .int 0))) 0) 0
#eval StateT.run' (do StateT.run' (Check.synth ([("sub", ← sub_ty), ("x", ← Core.rawBase .int)] |> HashMap.ofList) (.app (.app (.const $ .var "sub") (.const $ .int 0)) (.const $ .var "x"))) 0) 0
