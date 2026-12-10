import Zap
import Std.Data.HashMap

open Std (HashMap)

def main : IO Unit := do
  -- λ x. let one = 1 in add x one
  let expr : Core.Term := .lam "x" (.bind "one" (.const $ .int 1) (.app (.app (.var "add") (.var "x")) (.var "one")))

  -- expected :: { x : Int | x ≥ 0 } → { v : Int | x < v }
  -- add :: x : Int → y : Int → { v : Int | v = x + y }
  let expected_ty : Core.Ty := .arrow "_" (.refined .int (.known "x" $ .bin .geq (.var "x") (.num 0))) (.refined .int (.known "v" $ .bin .lt (.var "x") (.var "v")))
  let add_ty : Core.Ty := .arrow "x" (Core.rawBase .int) (.arrow "y" (Core.rawBase .int) $ .refined .int (.known "v" $ .bin .eq (.var "v") (.bin .plus (.var "x") (.var "y"))))

  match Check.check ([("add", add_ty)] |> HashMap.ofList) expr expected_ty with
  | .inl c => IO.println $ Z3.ofConstr c
  | .inr e => IO.println e
