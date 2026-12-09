import Zap
import Std.Data.HashMap

open Std (HashMap)

def main : IO Unit :=
  -- λ x. let one = 1 in add x one
  let expr : Core.Term := .lam "x" (.bind "one" (.const $ .int 1) (.app (.app (.var "add") (.var "x")) (.var "one")))

  -- add :: { x : Int | x ≥ 0 } → { v : Int | x < v }
  match Check.check ([("add", .arrow "_" (.refined .int (.known "x" $ .bin .geq (.var "x") (.num 0))) (.refined .int (.known "v" $ .bin .lt (.var "x") (.var "v"))))] |> HashMap.ofList) expr (.arrow "x" (Core.rawBase .int) (Core.rawBase .int)) with
  | .inl c => IO.println $ repr c
  | .inr e => IO.println e
