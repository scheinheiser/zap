-- implemented following [Refinement Types: A Tutorial](https://arxiv.org/pdf/2010.07763)
-- i also referenced [Compositional and Decidable Checking for Dependent Contract Types](https://cormacflanagan.com/papers/plpv09.pdf) to avoid requiring ANF for certain terms.
import Zap.Common
import Zap.VC

import Std.Data.HashMap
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

-- we wrap Checker with state to be able to produce fresh variables
abbrev CT α := StateT Nat Checker α

def fail (s : String) : CT α :=
  StateT.lift ∘ .inr ∘ toString $
    "[ERROR]:" ++ Std.Format.nest 2 ("\n" ++ s)

def fresh : CT String := do
  let n ← get
  set (n + 1)
  pure s!"__f_{n}"

namespace Core

open Std Format

inductive Reft where
  | known (v : String) (p : Predicate)
  deriving BEq

inductive Ty where
  | refined  (b : Base) (r : Reft)
  | arrow    (x : String) (s t : Ty)
  | «exists» (x : String) (s t : Ty) -- so that terms don't have to be in ANF.
  deriving BEq

inductive Kind where
  | base
  | star

inductive Const where
  | int (i : Int)
  | bool (b : Bool)

inductive Term where
  | const (c : Const)
  | var   (v : String)
  | bind  (rec? : Bool) (x : String) (v n : Term)
  | lam   (x : String) (b : Term)
  | app   (f : Term)   (x : Term)
  | annot (e : Term)   (t : Ty)
  | «if»  (c t? f? : Term)

inductive Decl where
  | decl (x : String) (b : Term)

structure Program where
  modName : String
  sigs    : List (String × Ty)
  decls   : List Decl

instance : Repr Reft where
  reprPrec
    | .known v p, _ => bracket "{ " (v ⊕ "|" ⊕ repr p) " }"

def reprBTy : Ty → Nat → Format
  | .refined b (.known "_" (.bool true)), _ => repr b
  | .refined b r, _ => repr b ++ repr r
  | .arrow x l r, _ => x ++ ":" ++ reprBTy l 0 ⊕ "→" ⊕ reprBTy r 0
  | .«exists» x l r, _ => ("∃" ++ x ++ ":") ++ (paren $ reprBTy l 0) ++ "." ++ (paren $ reprBTy r 0)

instance : Repr Ty where
  reprPrec := reprBTy

instance : Repr Kind where
  reprPrec
    | .base, _ => "B"
    | .star, _ => "*"

instance : Repr Const where
  reprPrec
    | .int i, _ => repr i
    | .bool b, _ => repr b

def reprBTerm : Term → Nat → Format
  | .const c, _ => repr c
  | .var x, _ => x
  | .bind rec? x v n, n' => (wrap? n') $ "let" ++ (if rec? then " rec" else "") ⊕ x ⊕ "=" ⊕ reprBTerm v 10 ⊕ "in\n" ++ reprBTerm n 0
  | .lam x b, n => (wrap? n) $ "λ" ⊕ x ++ "." ⊕ reprBTerm b 10
  | .app f x, n => (wrap? n) $ reprBTerm f 10 ⊕ reprBTerm x 10
  | .annot e t, n => ((wrap? n) $ reprBTerm e 10) ⊕ ":" ⊕ repr t
  | .«if» c t? f?, n => (wrap? n) $ "if" ⊕ reprBTerm c 10 ⊕ "then" ⊕ reprBTerm t? 10 ⊕ "else" ⊕ reprBTerm f? 10
where
  wrap? (n : Nat) : Format → Format := if n ≠ 0 then paren else id

instance : Repr Term where
  reprPrec := reprBTerm

instance : Repr Decl where
  reprPrec
    | .decl n b, _ => "fun" ⊕ n ⊕ "=" ⊕ repr b

instance : Repr Program where
  reprPrec
    | { modName, sigs, decls }, _ =>
      "module" ⊕ modName ++ "\n\n" ++ joinSep (sigs.map reprSig) "\n" ++ "\n" ++ joinSep (decls.map repr) "\n"
  where
    reprSig : (String × Ty) → Format
      | (n, t) => "sig" ⊕ n ⊕ ":" ⊕ repr t

def rawBase : Base → Ty :=
  (.refined · (.known "_" $ .bool true))

def rawConst : Const → CT Ty
  | .int i => do
    let var ← fresh
    pure $ .refined .int (.known var (.bin .eq (.num i) (.var var)))
  | .bool b => do
    let var ← fresh
    let p :=
      if b
      then .var var
      else .not (.var var)

    pure $ .refined .bool (.known var p)

def refine : Base → String → Predicate → Core.Ty
  | b, x, p => .refined b (.known x p)

def expectErr (ex : Core.Ty ⊕ String) (got : Core.Ty) : CT α :=
  let ex :=
    match ex with
    | .inl t => repr t
    | .inr s => s
  fail ∘ toString $
    "Typecheck error;" ++ nest 2 ("\nExpected:" ⊕ ex ++ "\nReceived:" ⊕ repr got)

end Core

namespace Check

open Std Format

-- substitute a variable within a type
def sub : Core.Ty → String → String → Core.Ty
  | .arrow x s t, y, z =>
    if x == y
    then .arrow z (sub s x z) t
    else .arrow x (sub s y z) (sub t y z)
  | .«exists» x s t, y, z =>
    if x == y
    then .«exists» z (sub s x z) t
    else .«exists» x (sub s y z) (sub t y z)
  | .refined b (.known v p), y, z =>
    if v == y
    then .refined b (.known v p)
    else .refined b (.known v $ subP p y z)
where
  subP : Predicate → String → String → Predicate
    | .bool b, _, _ => .bool b
    | .num n, _, _ => .num n
    | .var x, y, z =>
      if x == y
      then .var z
      else .var x
    | .not p, y, z => .not (subP p y z)
    | .bin b l r, y, z =>    .bin b (subP l y z) (subP r y z)
    | .cond c t? f?, y, z => .cond (subP c y z) (subP t? y z) (subP f? y z)
    | .app f ps, y, z =>     .app f (ps.map (subP · y z))

def toAll : String → Core.Ty → VC.Constr → VC.Constr
  | x₁, .refined b (.known x₂ p), c => .all x₁ b (sub.subP p x₂ x₁) c
  | x₁, .«exists» y _ (.refined b (.known x₂ p)), c => .all x₁ b (sub.subP (sub.subP p y x₁) x₂ x₁) c
  | _, _, c => c

def toExists : String → Core.Ty → VC.Constr → VC.Constr
  | x₁, .refined b (.known x₂ p), c => .«exists» x₁ b (sub.subP p x₂ x₁) c
  | x₁, .«exists» y _ (.refined b (.known x₂ p)), c => .all x₁ b (sub.subP (sub.subP p y x₁) x₂ x₁) c
  | _, _, c => c

-- a context that maps variables to types.
abbrev Ctx := HashMap String Core.Ty

def Ctx.empty : Ctx := HashMap.emptyWithCapacity
def Ctx.push : Ctx → String → Core.Ty → Ctx := HashMap.insert

def Ctx.lookup? (c : Ctx) (v : String) : Option Core.Ty := c[v]?
def Ctx.lookup (c : Ctx) (v : String) : CT Core.Ty :=
  match c[v]? with
  | .none   => fail s!"Unknown variable '{v}'."
  | .some t => pure t

-- check if a type is wellformed.
def wellformed? : Ctx → Core.Ty → CT Core.Kind
  | ctx, .refined bt (.known x p) => do
    let _ ← bool? <$> checkPred (ctx.push x $ Core.rawBase bt) p
    pure .base
  | ctx, .arrow x s t => do
    let _ ← wellformed? ctx s
    let _ ← wellformed? (ctx.push x s) t
    pure .star
  | ctx, .«exists» x s t => do
    let _ ← wellformed? ctx s
    let _ ← wellformed? (ctx.push x s) t
    pure .star
where
  bool? : Core.Ty → CT Unit
    | .refined .bool _ => pure ()
    | t => Core.expectErr (.inl $ Core.rawBase .bool) t

  -- standard typechecking for predicates
  checkPred : Ctx → Predicate → CT Core.Ty
    | ctx, .var x  => ctx.lookup x
    | _, .bool _ => pure $ Core.rawBase .bool
    | _, .num _  => pure $ Core.rawBase .int
    | ctx, .cond c t? f? => do
      let () ←
        match ← checkPred ctx c with
        | .refined .bool _ => pure ()
        | t => Core.expectErr (.inl $ Core.rawBase .bool) t

      let ret₁ ← checkPred ctx t?
      let ret₂ ← checkPred ctx f?
      unless ret₁ == ret₂ do
        Core.expectErr (.inl ret₁) ret₂

      pure $ Core.rawBase .bool
    | ctx, .app f ps => do
      let rec decompose : List Predicate → Ctx → Core.Ty → CT Core.Ty
        | [ p ], _, .arrow _ l r => do
          let t ← checkPred ctx p;
          unless l == t do
            Core.expectErr (.inl l) t

          pure r
        | p :: ps, ctx, .arrow x l r => do
          let t ← checkPred (ctx.push x l) p
          unless l == t do
            Core.expectErr (.inl l) t

          decompose ps (ctx.push x l) r
        | _, _, _ => fail "Expected more arguments." -- TODO: better error reporting here

      decompose ps ctx (← ctx.lookup f)
    | ctx, .not p => do
      let () ←
        match ← checkPred ctx p with
        | .refined .bool _ => pure ()
        | t => Core.expectErr (.inl $ Core.rawBase .bool) t

      pure $ Core.rawBase .bool
    | ctx, .bin .plus l r | ctx, .bin .sub l r | ctx, .bin .mul l r | ctx, .bin .div l r => do
      let () ←
        match ← checkPred ctx l with
        | .refined .int _ => pure ()
        | t => Core.expectErr (.inl $ Core.rawBase .int) t

      let () ←
        match ← checkPred ctx r with
        | .refined .int _ => pure ()
        | t => Core.expectErr (.inl $ Core.rawBase .int) t

      pure $ Core.rawBase .int
    | ctx, .bin .and l r | ctx, .bin .or l r => do
      let () ←
        match ← checkPred ctx l with
        | .refined .bool _ => pure ()
        | t => Core.expectErr (.inl $ Core.rawBase .bool) t

      let () ←
        match ← checkPred ctx r with
        | .refined .bool _ => pure ()
        | t => Core.expectErr (.inl $ Core.rawBase .bool) t

      pure $ Core.rawBase .bool
    | ctx, .bin .gt l r | ctx, .bin .geq l r | ctx, .bin .lt l r | ctx, .bin .leq l r | ctx, .bin .eq l r | ctx, .bin .neq l r => do
      let t ←
        match ← checkPred ctx l with
        | .refined t _ => pure t
        | t => Core.expectErr (.inr "base type, e.g. Int.") t

      let t' ←
        match ← checkPred ctx r with
        | .refined t _ => pure t
        | t => Core.expectErr (.inr "base type, e.g. Int.") t

      unless t == t' do
        Core.expectErr (.inl $ Core.rawBase t) (Core.rawBase t')

      pure $ Core.rawBase .bool

-- checks if t₁ is a subtype of t₂
partial def subtype : Core.Ty → Core.Ty → CT VC.Constr
  | .refined b (.known v₁ p₁), .refined b' (.known v₂ p₂) => do
    unless b == b' do
      Core.expectErr (.inl $ Core.rawBase b) (Core.rawBase b')

    pure $ .all v₁ b p₁ (.pred $ sub.subP p₂ v₂ v₁)
  | .arrow x₁ s₁ t₁, .arrow x₂ s₂ t₂ => do
    let c₁ ← subtype s₂ s₁
    let c₂ ← toAll x₂ t₂ <$> subtype (sub t₁ x₁ x₂) t₂
    pure $ c₁ & c₂
  | .«exists» x s t₁, t => (toExists x s) <$> subtype t₁ t
  | t₁, t₂ => fail s!"Invalid subtyping: {repr t₁} ≺: {repr t₂}"

infixl:40 " ≺: " => subtype

-- the main typechecking algorithm
mutual

  partial def synth : Ctx → Core.Term → CT (VC.Constr × Core.Ty)
    | ctx, .var v => do
      let self : String → Core.Ty → Core.Ty
        | x, .refined b (.known v p) => .refined b (.known v $ .bin .and p (.bin .eq (.var v) (.var x)))
        | _, t => t

      pure (VC.trueConstr, self v (← ctx.lookup v))
    | _, .const c => do
      let c ← Core.rawConst c
      pure (VC.trueConstr, c)
    | ctx, .annot e t => do
      let _ ← wellformed? ctx t
      let c ← check ctx e t
      pure (c, t)
    | ctx, .app e₁ e₂ => do
      let (c₁, x, s, t₂) ←
        match ← synth ctx e₁ with
        | (c₁, .arrow x s t) => pure (c₁, x, s, t)
        | (c₁, .«exists» x _ (.arrow y s t)) => pure (c₁, x, sub s y x, sub t y x)
        | (_, t) => Core.expectErr (.inr "a function type") t

      match e₂ with
      | .var y =>
        let c₂ ← check ctx (.var y) s
        pure (c₁ & c₂, sub t₂ x y)
      | _ =>
        -- if e₁ is applied to an abitrary expression e₂, we synthesise the type & check that it is subsumed by the domain.
        let (c₂, t₁) ← synth ctx e₂
        let c₃ ← t₁ ≺: s
        pure (c₁ & c₂ & c₃, .«exists» x t₁ t₂)
    | _, e => fail ∘ toString $ "Unexpected term in synthesis;" ++ nest 2 ("\n" ++ repr e)

  partial def check : Ctx → Core.Term → Core.Ty → CT VC.Constr
    | ctx, .lam x e, .arrow y s t => do
      let c ← check (ctx.push x s) e (sub t y x)
      pure $ toAll x s c
    | ctx, .bind false x e₁ e₂, t => do
      let (c₁, s) ← synth ctx e₁
      let c₂ ← check (ctx.push x s) e₂ t
      pure $ c₁ & (toAll x s c₂)
    | ctx, .bind true x (.annot e₁ t₁) e₂, t₂ => do
      let ctx := ctx.push x t₁
      let c₁ ← check ctx e₁ t₁
      let c₂ ← check ctx e₂ t₂
      pure $ c₁ & c₂
    | ctx, .«if» (.var x) t? f?, t => do
      let y ← fresh
      let _ ← check ctx (.var x) (Core.rawBase .bool)
      let refine' := Core.refine .int y

      -- t? can only occur when x is true, hence why we add that info (with a dummy var y having the refinement x) to the context
      -- f? contains info that x is false with the dummy var y having refinement ¬x.
      let c₁ ← toAll y (refine' (.var x)) <$> check ctx t? t
      let c₂ ← toAll y (refine' (.not $ .var x)) <$> check ctx f? t
      pure $ c₁ & c₂
    | ctx, .«if» cond t? f?, t => do
      -- if the condition isn't a variable, we check that it has a type that is subsumed by bool
      -- if so, then we replace it with z and check it like a standard if branch, carrying the extra subtype condition
      let z ← fresh
      let (c₁, s) ← synth ctx cond
      let c₂ ← s ≺: (Core.rawBase .bool)
      let c₃ ← toExists z s <$> check (ctx.push z s) (.«if» (.var z) t? f?) t
      pure $ c₁ & c₂ & c₃
    | _, .bind true _ _ _, _ =>
      fail "Expected annotated expression in let rec."
    | ctx, e, t => do
      let (c₁, s) ← synth ctx e
      let c₂ ← s ≺: t
      pure $ c₁ & c₂

end

def checkDecl : Ctx → Core.Decl → CT (Ctx × VC.Constr)
  | ctx, .decl n b =>
    match ctx.lookup? n with
    | .none => do
      let (c, t) ← synth ctx b
      pure (ctx.push n t, c)
    | .some t => do pure (ctx, ← check ctx b t)

end Check
