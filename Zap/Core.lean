-- implemented following [Refinement Types: A Tutorial](https://arxiv.org/pdf/2010.07763)
import Zap.Common
import Zap.VC

import Std.Data.HashMap
open Std (HashMap)

-- for convenience later on.
instance : Functor (Prod α) where
  map
    | f, (x, y) => (x, f y)

namespace Core

open Std Format

inductive Reft where
  | known (v : String) (p : Predicate)
  | hole
  deriving BEq

inductive Ty where
  | refined  (b : Base) (r : Reft)
  | arrow    (x : String) (s t : Ty)
  deriving BEq

inductive Kind where
  | base
  | star

inductive Term where
  | const (c : Const)
  | bind  (rec? : Bool) (x : String) (v n : Term)
  | lam   (x : String)  (b : Term)
  | app   (f : Term)    (x : Const)
  | annot (e : Term)    (t : Ty)
  | «if»  (c : Const)   (t? f? : Term)

inductive Decl where
  | decl (x : String) (b : Term)

structure Program where
  modName : String
  sigs    : List (String × Ty)
  decls   : List Decl

instance : Repr Reft where
  reprPrec
    | .known v p, _ => bracket "{ " (v ⊕ "|" ⊕ repr p) " }"
    | .hole, _ => "{ ★ }"

partial def reprBTy : Ty → Nat → Format
  | .refined b (.known _ (.bool true)), _ => repr b
  | .refined b r, _ => repr b ++ repr r
  | .arrow x l r, _ => x ++ ":" ++ reprBTy l 0 ⊕ "→" ⊕ reprBTy r 0

instance : Repr Ty where
  reprPrec := reprBTy

instance : Repr Kind where
  reprPrec
    | .base, _ => "B"
    | .star, _ => "*"

def reprBTerm : Term → Nat → Format
  | .const c, _ => repr c
  | .bind rec? x v n, n' => (wrap? n') $ "let" ++ (if rec? then " rec" else "") ⊕ x ⊕ "=" ⊕ reprBTerm v 10 ⊕ "in\n" ++ reprBTerm n 0
  | .lam x b, n => (wrap? n) $ "λ" ⊕ x ++ "." ⊕ reprBTerm b 10
  | .app f x, n => (wrap? n) $ reprBTerm f 10 ⊕ repr x
  | .annot e t, n => ((wrap? n) $ reprBTerm e 10) ⊕ ":" ⊕ repr t
  | .«if» c t? f?, n => (wrap? n) $ "if" ⊕ repr c ⊕ "then" ⊕ reprBTerm t? 10 ⊕ "else" ⊕ reprBTerm f? 10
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

-- either a (typechecking) success or an error.
abbrev Checker α := Except String α

abbrev Ctx := HashMap String Core.Ty

-- we wrap Checker in a reader to more easily access the typing context
abbrev CT α := ReaderT Ctx Checker α

def fail (s : String) : CT α :=
  throw ∘ toString $
    "[ERROR]:" ++ Std.Format.nest 2 ("\n" ++ s)

-- fresh var generator
def freshVar (pre := "__t") : CT String := do
  pure s!"{pre}{(← read).size}"

def Ctx.empty : Ctx := HashMap.emptyWithCapacity
def Ctx.push : Ctx → String → Ty → Ctx := HashMap.insert

def Ctx.lookup? (c : Ctx) (v : String) : Option Ty := c[v]?
def Ctx.lookup (c : Ctx) (v : String) : CT Ty :=
  match c[v]? with
  | .none   => fail s!"Unknown variable '{v}'."
  | .some t => pure t

-- run an action having pushed x : t into the context.
def Ctx.withVar (x : String) (t : Ty) (action : CT α) : CT α :=
  withReader (·.push x t) action

-- an unrefined base type.
def rawBase (b : Base) : CT Ty := do
  let x ← freshVar
  pure $ .refined b (.known x $ .bool true)

-- get a constant's type.
def rawConst : Const → CT Ty
  | .int i => do
    let var ← freshVar
    pure $ .refined .int (.known var (.bin .eq (.num i) (.var var)))
  | .bool b => do
    let var ← freshVar
    let p :=
      if b
      then .var var
      else .not (.var var)

    pure $ .refined .bool (.known var p)
  | .var v => do
    -- we add to the variable's constraints rather than replace it
    let self : String → Core.Ty → Core.Ty
      | x, .refined b (.known v p) => .refined b (.known v $ .bin .and p (.bin .eq (.var v) (.var x)))
      | _, t => t

    pure $ self v (← (← read).lookup v)

def expectErr (ex : Core.Ty ⊕ String) (got : Core.Ty) : CT α :=
  let ex :=
    match ex with
    | .inl t => repr t
    | .inr s => s
  fail ∘ toString $
    "Typecheck error;" ++ nest 2 ("\nExpected:" ⊕ ex ++ "\nReceived:" ⊕ repr got)

end Core

namespace Check

open Std Format Core

-- substitute a variable within a type
partial def sub : Core.Ty → String → Const → Core.Ty
  | .arrow x s t, y, z =>
    if x == y
    then .arrow y (sub s x z) t
    else .arrow x (sub s y z) (sub t y z)
  | .refined b (.known v p), y, z =>
    if v == y
    then .refined b (.known v p)
    else .refined b (.known v $ subP p y z)
  | t, _, _ => t
where
  subP : Predicate → String → Const → Predicate
    | .bool b, _, _ => .bool b
    | .num n, _, _ => .num n
    | .var x, y, z =>
      if x == y
      then toPred z
      else .var x
    | .not p, y, z        => .not (subP p y z)
    | .bin b l r, y, z    => .bin b (subP l y z) (subP r y z)
    | .cond c t? f?, y, z => .cond (subP c y z) (subP t? y z) (subP f? y z)
    | .app f ps, y, z     => .app f (ps.map (subP · y z))
    | .horn κ xs, y, z    => .horn κ (xs.map (λ | .var x => if x == y then z else .var x | x => x))

  toPred : Const → Predicate
    | .var v => .var v
    | .int i => .num i
    | .bool b => .bool b

def inst : Core.Ty → Core.Ty → Core.Ty
  | s@(.refined b₀ .hole), t@(.refined b₁ (.known _ _)) =>
    if b₀ == b₁
    then t
    else s
  | .arrow x s₀ t₀, .arrow y s₁ t₁ =>
    .arrow x (inst s₀ (sub s₁ y (.var x))) (inst t₀ (sub t₁ y (.var x)))
  | s, _ => s

infixl:40 " ▹ " => inst

-- check if a type is wellformed.
partial def wellformed? : Core.Ty → CT Core.Kind
  | .refined bt (.known x p) => do
    let _ ← bool? <$> Ctx.withVar x (← Core.rawBase bt) (checkPred p)
    pure .base
  | .refined _ .hole => pure .base
  | .arrow x s t => do
    let _ ← wellformed? s
    let _ ← Ctx.withVar x s (wellformed? t)
    pure .star
where
  bool? : Core.Ty → CT Unit
    | .refined .bool _ => pure ()
    | t => do Core.expectErr (.inl (← Core.rawBase .bool)) t

  -- standard typechecking for predicates
  checkPred : Predicate → CT Core.Ty
    | .var x  => do (← read).lookup x
    | .bool _ => Core.rawBase .bool
    | .num _  => Core.rawBase .int
    | .cond c t? f? => do
      let _ ← isType c (.inl .bool)
      let ret₁ ← checkPred t?
      let ret₂ ← checkPred f?
      unless ret₁ == ret₂ do
        Core.expectErr (.inl ret₁) ret₂

      Core.rawBase .bool
    | .app f ps => do
      let rec decompose : List Predicate → Core.Ty → CT Core.Ty
        | [ p ], .arrow _ l r => do
          let t ← checkPred p;
          unless l == t do
            Core.expectErr (.inl l) t

          pure r
        | p :: ps, .arrow x s₀ t => do
          let s₁ ← Ctx.withVar x s₀ (checkPred p)
          unless s₀ == s₁ do
            Core.expectErr (.inl s₀) t

          Ctx.withVar x s₀ (decompose ps t)
        | _, _ => fail "Expected more arguments." -- TODO: better error reporting here

      decompose ps (← (← read).lookup f)
    | .not p => isType p (.inl .bool) *> Core.rawBase .bool
    | .bin .plus l r | .bin .sub l r | .bin .mul l r | .bin .div l r => do
      let _ ← isType l (.inl .int)
      let _ ← isType r (.inl .int)

      Core.rawBase .int
    | .bin .and l r | .bin .or l r => do
      let _ ← isType l (.inl .bool)
      let _ ← isType r (.inl .bool)

      Core.rawBase .bool
    | .bin .gt l r | .bin .geq l r | .bin .lt l r | .bin .leq l r | .bin .eq l r | .bin .neq l r => do
      let t ← isType l (.inr "a base type, e.g. Int.")
      let t' ← isType r (.inr "a base type, e.g. Int.")
      unless t == t' do
        Core.expectErr (.inl (← Core.rawBase t)) (← Core.rawBase t')

      Core.rawBase .bool
    | _ => panic! "bing" -- TODO: i don't like this

  -- check that a predicate is of a specific base type or that a predicate is a base type.
  isType : Predicate → (Base ⊕ String) → CT Base
    | p, .inl b => do
      match ← checkPred p with
      | .refined b' _ =>
        if b == b'
        then pure b
        else Core.expectErr (.inl (← Core.rawBase b)) (← Core.rawBase b')
      | t => Core.expectErr (.inl (← Core.rawBase b)) t
    | p, .inr s => do
      match ← checkPred p with
      | .refined b _ => pure b
      | t => Core.expectErr (.inr s) t

-- turn a given variable, type and constraint to a universal constraint
def toAll : String → Core.Ty → VC.Constr → VC.Constr
  | x₁, .refined b (.known x₂ p), c => .all x₁ b (sub.subP p x₂ (.var x₁)) c
  | _, _, c => c

-- checks if t₁ is a subtype of t₂
partial def subtype : Core.Ty → Core.Ty → CT VC.Constr
  | .refined b (.known v₁ p₁), .refined b' (.known v₂ p₂) => do
    unless b == b' do
      Core.expectErr (.inl (← Core.rawBase b)) (← Core.rawBase b')

    pure $ .all v₁ b p₁ (.pred $ sub.subP p₂ v₂ (.var v₁))
  | .arrow x₁ s₁ t₁, .arrow x₂ s₂ t₂ => do
    let c₁ ← subtype s₂ s₁
    let c₂ ← toAll x₂ t₂ <$> subtype (sub t₁ x₁ (.var x₂)) t₂
    pure $ c₁ & c₂
  | t₁, t₂ => fail s!"Invalid subtyping: {repr t₁} ≺: {repr t₂}"

infixl:40 " ≺: " => subtype

def fresh : Core.Ty → CT Core.Ty
  | .refined b .hole => do
    let v ← freshVar
    let κ ← freshVar (pre := "__k")

    -- TODO: swap over to state (again) and record the kvar with the signature in some hashmap or something.
    --       atp go back to fresh using a nat, might as well
    let horn : Predicate := .horn κ ((← read).toList.map (.var ·.fst))
    pure $ .refined b (.known v horn)
  | t@(.refined _ _) => pure t
  | .arrow x s t => do
    let s ← fresh s
    let t ← Ctx.withVar x s (fresh t)
    pure $ .arrow x s t

-- the main typechecking algorithm
mutual

  partial def synth : Core.Term → CT (VC.Constr × Core.Ty)
    | .const c => do pure (VC.trueConstr, ← rawConst c)
    | .annot e s => do
      let t := s ▹ (← fresh s)
      let _ ← wellformed? t
      let c ← check e t
      pure (c, t)
    | .app e₁ e₂ => do
      let (c₁, x, s, t₂) ←
        match ← synth e₁ with
        | (c₁, .arrow x s t) => pure (c₁, x, s, t)
        | (_, t) => Core.expectErr (.inr "a function type") t

      let c₂ ← check (.const e₂) s
      pure (c₁ & c₂, sub t₂ x e₂)
    | e => fail ∘ toString $ "Unexpected term in synthesis;" ++ nest 2 ("\n" ++ repr e)

  partial def check : Core.Term → Core.Ty → CT VC.Constr
    | .lam x e, .arrow y s t => do
      let c ← Ctx.withVar x s (check e (sub t y $ .var x))
      pure $ toAll x s c
    | .bind false x e₁ e₂, t => do
      let (c₁, s) ← synth e₁
      let c₂ ← Ctx.withVar x s (check e₂ t)
      pure $ c₁ & (toAll x s c₂)
    | .bind true x (.annot e₁ s) e₂, t₂ => do
      let t₁ := s ▹ (← fresh s)
      let _ ← wellformed? t₁

      let c₁ ← Ctx.withVar x t₁ (check e₁ t₁)
      let c₂ ← Ctx.withVar x t₁ (check e₂ t₂)
      pure $ c₁ & c₂
    | .bind true _ _ _, _ => fail "Expected annotated expression in let rec."
    | .«if» c t? f?, t => do
      -- t? can only occur when c is true, hence why we add that info to the context with y (a dummy variable, it could be any type)
      -- we do the same thing for f?, but with c as false
      let y ← freshVar
      let _ ← check (.const c) (← Core.rawBase .bool)
      let refine := (.refined .int $ .known y ·)

      let c₁ ← toAll y (refine $ sub.toPred c) <$> check t? t
      let c₂ ← toAll y (refine (.not $ sub.toPred c)) <$> check f? t
      pure $ c₁ & c₂
    | e, t => do
      let (c₁, s) ← synth e
      let c₂ ← s ≺: t
      pure $ c₁ & c₂

end

end Check
