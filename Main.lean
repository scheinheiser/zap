import Zap
import Std.Data.HashMap

open Std (HashMap)
open Core

-- bool expected :: x:Bool → { b : Bool | b = ¬x }
-- int expected :: { x : Int | x ≥ 0 } → { v : Int | x < v }
-- rec expected :: { v : Int | 0 ≤ v ∧ 5 ≤ v }
-- abs expected :: x:Int → { v : Int | 0 ≤ v ∧ x ≤ v }
-- unknown abs expected :: x:Int → { v : Int | * }
-- assert ty :: { b : Bool | b } → Int
-- add :: x:Int → y:Int → { v : Int | v = x + y }
-- sub :: x:Int → y:Int → Int[ * ]
-- leq :: x:Int → y:Int → { v : Bool | v = x ≤ y }
def _bool_expected_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .bool) (.refined .bool (.known "b" (.bin .eq (.var "b") (.not (.var "x")))))
def _int_expected_ty : CT Core.Ty := do pure $ .arrow "_" (.refined .int (.known "x" $ .bin .geq (.var "x") (.num 0))) (.refined .int (.known "v" $ .bin .lt (.var "x") (.var "v")))
def _rec_expected_ty : CT Core.Ty := do pure $ .refined .int (.known "v" $ .bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.num 5) (.var "v")))
def _abs_expected_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.refined .int (.known "v" $ .bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.var "x") (.var "v"))))
def _unknown_abs_expected_ty : CT Core.Ty := do Check.fresh $ .arrow "x" (← Core.rawBase .int) (.refined .int .hole)
def _assert_ty : CT Core.Ty := do pure $ .arrow "_" (.refined .bool (.known "b" $ .var "b")) (← Core.rawBase .int)
def add_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .int (.known "v" $ .bin .eq (.var "v") (.bin .plus (.var "x") (.var "y"))))
def sub_ty : CT Core.Ty := do pure $ .arrow "_x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .int (.known "v" $ .bin .eq (.var "v") (.bin .sub (.var "_x") (.var "y"))))
def leq_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .bool (.known "v" $ .bin .eq (.var "v") (.bin .leq (.var "x") (.var "y"))))
def geq_ty : CT Core.Ty := do pure $ .arrow "x" (← Core.rawBase .int) (.arrow "y" (← Core.rawBase .int) $ .refined .bool (.known "v" $ .bin .eq (.var "v") (.bin .geq (.var "x") (.var "y"))))
def main_expected_ty : CT Core.Ty := do pure $ .arrow "y" (← Core.rawBase .int) (← Core.rawBase .int)

def testExprs : CT Z3.Expr := do
  -- λ x. let one = 1 in add x one
  let _expr : Core.Term := .lam "x" (.bind false "one" (.const $ .int 1) (.app (.app (.const $ .var "add") (.var "x")) (.var "one")))

  -- λ x. if x then false else true
  let _ifexpr : Core.Term := .lam "x" (.«if» (.var "x") (.const $ .bool false) (.const $ .bool true))

  -- sum :: n:Int → { v : Int | 0 ≤ v ∧ n ≤ v }
  let _sum_ty : Core.Ty := .arrow "n" (← Core.rawBase .int) (.refined .int (.known "v" (.bin .and (.bin .leq (.num 0) (.var "v")) (.bin .leq (.var "n") (.var "v")))))

  -- let rec sum = λ n. if (n ≤ 0) then 0 else (let n' = sub n 1 in let t' = sum n' in add n' t') in sum 5
  let _recexpr : Core.Term :=
    .bind true "sum"
      (.annot
        (.lam "n" $
           .bind false "c" (.app (.app (.const $ .var "leq") (.var "n")) (.int 0)) $
           .«if» (.var "c")
                 (.const $ .int 0)
                 (.bind false "n_" (.app (.app (.const $ .var "sub") (.var "n")) (.int 1))
                   (.bind false "t_" (.app (.const $ .var "sum") (.var "n_"))
                     (.app (.app (.const $ .var "add") (.var "n")) (.var "t_")))))
        _sum_ty)
      (.app (.const $ .var "sum") (.int 5))

  -- λ x. if geq x 0 then x else sub 0 x
  let _absexpr : Core.Term :=
    .lam "x" $
      .bind false "c" (.app (.app (.const $ .var "geq") (.var "x")) (.int 0)) $
      .«if» (.var "c")
            (.const $ .var "x")
            (.app (.app (.const $ .var "sub") (.int 0)) (.var "x"))

  let _mainexpr : Core.Term :=
    .lam "y" $
      .bind false "z" (.app (.const $ .var "abs") (.var "y")) $
        .bind false "c" (.app (.app (.const $ .var "leq") (.int 0)) (.var "z")) $
          .app (.const $ .var "assert") (.var "c")

  match ReaderT.run (Check.check _mainexpr (← main_expected_ty)) ([("add", ← add_ty), ("sub", ← sub_ty), ("leq", ← leq_ty), ("geq", ← geq_ty), ("abs", ← _unknown_abs_expected_ty), ("assert", ← _assert_ty)] |> HashMap.ofList) with
  | .ok c => pure (Z3.ofConstr c)
  | .error e => fail e

def main : IO Unit :=
  match ReaderT.run testExprs Ctx.empty with
  | .ok c => IO.println c
  | .error e => IO.println e

#eval ReaderT.run (do let t ← _unknown_abs_expected_ty ; (t ▹ ·) <$> Check.fresh t) Ctx.empty
