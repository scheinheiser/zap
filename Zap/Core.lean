import Std.Data.HashMap

open Lean
open Std (HashMap)

-- either a (typechecking) success or an error.
abbrev Checker α := Sum α String

instance : Functor Checker where
  map
    | f, .inl x => .inl (f x)
    | _, .inr e => .inr e

instance : Applicative Checker where
  pure := .inl

  seq
    | .inl f, v => f <$> (v ())
    | .inr e, _ => .inr e

instance : Monad Checker where
  bind
    | .inl v, f => f v
    | .inr e, _ => .inr e

def fail : String → Checker α := .inr

-- similar to haskell's <+>.
infixr:60 " ⊕ " => λ (l : Std.Format) (r : Std.Format) => l ++ " " ++ r

namespace Core

open Std Format

inductive Bin where
  | plus | sub | mul | div
  | and  | or  | xor
  | gt   | geq | lt  | leq | eq | neq
  deriving BEq

inductive Pred where
  | var  (x : String)
  | bool (b : Bool)
  | num  (n : Int)
  | bin  (b : Bin) (l r : Pred)
  | cond (c : Pred) (t? : Pred) (f? : Pred)
  | app  (f : String) (ps : List Pred)
  deriving BEq

inductive Base where
  | int
  | bool
  deriving BEq

inductive Reft where
  | known (v : String) (p : Pred)
  deriving BEq

inductive Ty where
  | refined (b : Base) (r : Reft)
  | arrow   (x : String) (l r : Ty)
  deriving BEq

inductive Kind where
  | base
  | star

inductive Const where
  | int (i : Int)

inductive Term where
  | const (c : Const)
  | var   (v : String)
  | bind  (x : String) (v n : Term)
  | func  (x : String) (b : Term)
  | app   (f : Term)   (x : String)
  | annot (e : Term)   (t : Ty)

instance : Repr Bin where
  reprPrec
    | .plus, _ => "+"
    | .sub, _ => "-"
    | .mul, _ => "*"
    | .div, _ => "/"
    | .and, _ => "∧"
    | .or, _ => "∨"
    | .xor, _ | .neq, _ => "≠"
    | .gt, _ => ">"
    | .geq, _ => "≥"
    | .lt, _ => "<"
    | .leq, _ => "≤"
    | .eq, _ => "="

def reprBPred : Pred → Nat → Format
  | .var x, _ => x
  | .bool b, _ => repr b
  | .num n, _ => repr n
  | .bin op l r, _ => reprBPred l 0 ⊕ repr op ⊕ reprBPred r 0
  | .cond c t? f?, _ => "if" ⊕ reprBPred c 0 ⊕ "then" ⊕ reprBPred t? 0 ⊕ "else" ⊕ reprBPred f? 0
  | .app f ps, _ => f ⊕ (joinSep (ps.map (λ p => paren $ reprBPred p 0)) " ")

instance : Repr Pred where
  reprPrec := reprBPred

instance : Repr Base where
  reprPrec
    | .int, _ => "Int"
    | .bool, _ => "Bool"

instance : Repr Reft where
  reprPrec
    | .known v p, _ => bracket "{ " (v ⊕ "|" ⊕ repr p) " }"

def reprBTy : Ty → Nat → Format
  | .refined b (.known "_" (.bool true)), _ => repr b
  | .refined b r, _ => repr b ++ repr r
  | .arrow x l r, _ => x ++ ":" ++ reprBTy l 0 ⊕ "→" ⊕ reprBTy r 0

instance : Repr Ty where
  reprPrec := reprBTy

instance : Repr Kind where
  reprPrec
    | .base, _ => "B"
    | .star, _ => "*"

instance : Repr Const where
  reprPrec
    | .int i, _ => repr i

def reprBTerm : Term → Nat → Format
  | .const c, _ => repr c
  | .var x, _ => x
  | .bind x v n, _ => "let" ⊕ x ⊕ "=" ⊕ reprBTerm v 0 ⊕ "in" ++ nest 2 ("\n" ++ reprBTerm n 0)
  | .func x b, _ => "λ" ⊕ x ⊕ "=>" ⊕ reprBTerm b 0
  | .app f x, _ => reprBTerm f 0 ⊕ x
  | .annot e t, _ => reprBTerm e 0 ⊕ ":" ⊕ repr t

instance : Repr Term where
  reprPrec := reprBTerm

def rawBase : Base → Ty :=
  (.refined · (.known "_" $ .bool true))

def expectErr (ex : Core.Ty) (got : Core.Ty) : Checker α :=
  fail ∘ toString $
    "Typecheck error;" ++ nest 2 ("\nExpected:" ⊕ repr ex ++ "\nReceived:" ⊕ repr got)

end Core

namespace SAT

open Std (Format)

inductive Constr where
  | pred (p : Core.Pred)
  | conj (c₁ : Constr) (c₂ : Constr)
  | imp  (x : String) (b : Core.Base) (p : Core.Pred) (c : Constr)

def reprBConstr : Constr → Nat → Format
  | .pred p, _ => repr p
  | .conj c₁ c₂, _ => (Format.paren $ reprBConstr c₁ 0) ⊕ "∧" ⊕ (Format.paren $ reprBConstr c₂ 0)
  | .imp x b p c, _ => "∀" ++ x ⊕ ":" ⊕ repr b ++ "," ⊕ repr p ⊕ "→" ⊕ reprBConstr c 0

instance : Repr Constr where
  reprPrec := reprBConstr

end SAT

namespace Check

open Std Format

def sub : Core.Ty → String → String → Core.Ty
  | .arrow x l r, y, z =>
    if x == y
    then .arrow x (sub l y z) r
    else .arrow x (sub l y z) (sub r y z)
  | .refined b (.known v p), y, z =>
    if v == y
    then .refined b (.known v p)
    else .refined b (.known v $ subP p y z)
where
  subP : Core.Pred → String → String → Core.Pred
    | .bool b, _, _ => .bool b
    | .num n, _, _ => .num n
    | .var x, y, z =>
      if x == y
      then .var z
      else .var x
    | .bin b l r, y, z =>    .bin b (subP l y z) (subP r y z)
    | .cond c t? f?, y, z => .cond (subP c y z) (subP t? y z) (subP f? y z)
    | .app f ps, y, z =>     .app f (ps.map (subP · y z))

-- a context that maps variables to types.
abbrev Ctx := HashMap String Core.Ty

def Ctx.push : Ctx → String → Core.Ty → Ctx := HashMap.insert

def Ctx.lookup (c : Ctx) (v : String) : Checker Core.Ty :=
  match c[v]? with
  | .none   => fail s!"Unknown variable '{v}'."
  | .some t => pure t

def wellformed? : Ctx → Core.Ty → Checker Core.Kind
  | ctx, .refined bt (.known x p) => do
    let _ ← checkPred (ctx.push x $ Core.rawBase bt) p;
    pure .base
  | ctx, .arrow x l r => do
    let _ ← wellformed? ctx l
    let _ ← wellformed? (ctx.push x l) r
    pure .star
where
  checkPred : Ctx → Core.Pred → Checker Core.Ty
    | ctx, .var x  => ctx.lookup x
    | _, .bool _ => pure $ Core.rawBase .bool
    | _, .num _  => pure $ Core.rawBase .int
    | ctx, .cond c t? f? => do
      let () ←
        match ← checkPred ctx c with
        | .refined .bool _ => pure ()
        | t => Core.expectErr (Core.rawBase .bool) t

      let ret₁ ← checkPred ctx t?
      let ret₂ ← checkPred ctx f?
      unless ret₁ == ret₂ do
        Core.expectErr ret₁ ret₂

      pure $ Core.rawBase .bool
    | ctx, .app f ps => do
      let rec decompose : List Core.Pred → Ctx → Core.Ty → Checker Core.Ty
        | [ p ], _, .arrow _ l r => do
          let t ← checkPred ctx p;
          unless l == t do
            Core.expectErr l t

          pure r
        | p :: ps, ctx, .arrow x l r => do
          let t ← checkPred (ctx.push x l) p
          unless l == t do
            Core.expectErr l t

          decompose ps (ctx.push x l) r
        | _, _, _ => fail "Expected more arguments." -- TODO: better error reporting here

      let func ← ctx.lookup f
      decompose ps ctx func
    | ctx, .bin .plus l r | ctx, .bin .sub l r | ctx, .bin .mul l r | ctx, .bin .div l r => do
      let () ←
        match ← checkPred ctx l with
        | .refined .int _ => pure ()
        | t => Core.expectErr (Core.rawBase .int) t

      let () ←
        match ← checkPred ctx r with
        | .refined .int _ => pure ()
        | t => Core.expectErr (Core.rawBase .int) t

      pure $ Core.rawBase .int
    | ctx, .bin .and l r | ctx, .bin .or l r | ctx, .bin .xor l r => do
      let () ←
        match ← checkPred ctx l with
        | .refined .bool _ => pure ()
        | t => Core.expectErr (Core.rawBase .bool) t

      let () ←
        match ← checkPred ctx r with
        | .refined .bool _ => pure ()
        | t => Core.expectErr (Core.rawBase .bool) t

      pure $ Core.rawBase .bool
    | ctx, .bin .gt l r | ctx, .bin .geq l r | ctx, .bin .lt l r | ctx, .bin .leq l r | ctx, .bin .eq l r | ctx, .bin .neq l r => do
      let .refined t _ ← checkPred ctx l
        | fail "Expected a base type."

      let .refined t' _ ← checkPred ctx r
        | fail "Expected a base type."

      unless t == t' do
        Core.expectErr (Core.rawBase t) (Core.rawBase t')

      pure $ Core.rawBase t

partial def subtype : Core.Ty → Core.Ty → Checker SAT.Constr
  | .refined b (.known v₁ p₁), .refined b' (.known v₂ p₂) => do
    unless b == b' do
      Core.expectErr (Core.rawBase b) (Core.rawBase b')

    pure $ .imp v₁ b p₁ (.pred $ sub.subP p₂ v₂ v₁)
  | .arrow x₁ s₁ t₁, .arrow x₂ s₂ t₂ => do
    let c₁ ← subtype s₂ s₁
    let c₂ ← subtype (sub t₁ x₁ x₂) t₂
    pure $ .conj c₁ c₂
  | _, _ => fail "Invalid subtyping."

infixl:40 " ≺: " => subtype

mutual

  def synthesise : Ctx → Term → Checker (SAT.Constr × Core.Ty)
    | _ => sorry

  def check : Ctx → Term → Core.Ty → Checker SAT.Constr
    | _ => sorry

end

end Check
