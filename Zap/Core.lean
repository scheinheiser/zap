-- implemented following [Refinement Types: A Tutorial](https://arxiv.org/pdf/2010.07763)
-- i also referenced [Compositional and Decidable Checking for Dependent Contract Types](https://cormacflanagan.com/papers/plpv09.pdf) to avoid requiring ANF for certain terms.
import Zap.Utils.Basic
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

-- TODO: couple Nat with Ctx so that i don't have to pass it into everything
-- we wrap Checker with state to be able to produce fresh variables
abbrev CT α := StateT Nat Checker α

def fail (s : String) : CT α :=
  StateT.lift ∘ .inr ∘ toString $
    "[ERROR]:" ++ Std.Format.nest 2 ("\n" ++ s)

-- fresh var generator
def fresh : CT String := do
  let n ← get
  set (n + 1)
  pure s!"__t{n}"

namespace Core

open Std Format

inductive Reft where
  | known (v : String) (p : Predicate)
  deriving BEq

inductive Ty where
  | refined  (b : Base) (r : Reft)
  | arrow    (x : String) (s t : Ty)
  | «exists» (vars : List1 (String × Ty)) (t : Ty) -- so that terms don't have to be in ANF.
  deriving BEq

inductive Kind where
  | base
  | star

inductive Const where
  | int (i : Int)
  | bool (b : Bool)
  | var (v : String)

inductive Term where
  | const (c : Const)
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

partial def reprBTy : Ty → Nat → Format
  | .refined b (.known "_" (.bool true)), _ => repr b
  | .refined b r, _ => repr b ++ repr r
  | .arrow x l r, _ => x ++ ":" ++ reprBTy l 0 ⊕ "→" ⊕ reprBTy r 0
  | .«exists» vars r, _ => "∃" ++ List1.joinSep (vars.map (λ (x, t) => x ++ ":" ++ (paren $ reprBTy t 0))) "," ++ "." ++ (paren $ reprBTy r 0)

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
    | .var v, _ => v

def reprBTerm : Term → Nat → Format
  | .const c, _ => repr c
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

-- a context that maps variables to types.
abbrev Ctx := HashMap String Core.Ty

def Ctx.empty : Ctx := HashMap.emptyWithCapacity
def Ctx.push : Ctx → String → Core.Ty → Ctx := HashMap.insert
def Ctx.pushAll (c : Ctx) : List (String × Core.Ty) → Ctx :=
  (·.foldr (λ (x, s) c => c.push x s) c)

def Ctx.lookup? (c : Ctx) (v : String) : Option Core.Ty := c[v]?
def Ctx.lookup (c : Ctx) (v : String) : CT Core.Ty :=
  match c[v]? with
  | .none   => fail s!"Unknown variable '{v}'."
  | .some t => pure t

def rawBase (b : Base) : CT Ty := do
  let x ← fresh
  pure $ .refined b (.known x $ .bool true)

def rawConst : Ctx → Const → CT Ty
  | _, .int i => do
    let var ← fresh
    pure $ .refined .int (.known var (.bin .eq (.num i) (.var var)))
  | _, .bool b => do
    let var ← fresh
    let p :=
      if b
      then .var var
      else .not (.var var)

    pure $ .refined .bool (.known var p)
  | ctx, .var v => do
    let self : String → Core.Ty → Core.Ty
      | x, .refined b (.known v p) => .refined b (.known v $ .bin .and p (.bin .eq (.var v) (.var x)))
      | _, t => t

    pure $ self v (← ctx.lookup v)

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

open Std Format Core

-- TODO: substitute for constants, not just variables. i.e. sub : Core.Ty → String → Const → Core.Ty
-- substitute a variable within a type
partial def sub : Core.Ty → String → Core.Const → Core.Ty
  | .arrow x s t, y, z =>
    if x == y
    then .arrow y (sub s x z) t
    else .arrow x (sub s y z) (sub t y z)
  | .«exists» vars t, y, z =>
    let (x, s) := vars.head
    if x == y
    then .«exists» ⟨ (y, sub s x z), vars.tail.map (λ (w, s₁) => (w, sub s₁ x z)) ⟩ t
    else .«exists» ⟨ (x, sub s y z), vars.tail.map (λ (w, s₁) => (w, sub s₁ y z)) ⟩ (sub t y z)
  | .refined b (.known v p), y, z =>
    if v == y
    then .refined b (.known v p)
    else .refined b (.known v $ subP p y z)
where
  subP : Predicate → String → Core.Const → Predicate
    | .bool b, _, _ => .bool b
    | .num n, _, _ => .num n
    | .var x, y, z =>
      if x == y
      then toPred z
      else .var x
    | .not p, y, z => .not (subP p y z)
    | .bin b l r, y, z =>    .bin b (subP l y z) (subP r y z)
    | .cond c t? f?, y, z => .cond (subP c y z) (subP t? y z) (subP f? y z)
    | .app f ps, y, z =>     .app f (ps.map (subP · y z))

  toPred : Core.Const → Predicate
    | .var v => .var v
    | .int i => .num i
    | .bool b => .bool b

mutual

  partial def toAll : String → Core.Ty → VC.Constr → VC.Constr
    | x₁, .refined b (.known x₂ p), c => .all x₁ b (sub.subP p x₂ (.var x₁)) c
    | x₁, .«exists» rv (.refined b (.known x₂ p)), c =>
      .all x₁ b (sub.subP p x₂ (.var x₁)) $ rv.toList.foldr (Function.uncurry toExists) c
    | _, _, c => c

  partial def toExists : String → Core.Ty → VC.Constr → VC.Constr
    | x₁, .refined b (.known x₂ p), c => .«exists» x₁ b (sub.subP p x₂ (.var x₁)) c
    | x₁, .«exists» rv (.refined b (.known x₂ p)), c =>
      .«exists» x₁ b (sub.subP p x₂ (.var x₁)) $ rv.toList.foldr (Function.uncurry toExists) c
    | _, _, c => c

end

def toExistsFromVars : List1 (String × Core.Ty) → VC.Constr → VC.Constr
  | ⟨ (x, t), rest ⟩, c =>
    toExists x t $ rest.foldr (Function.uncurry toExists) c

-- check if a type is wellformed.
partial def wellformed? : Ctx → Core.Ty → CT Core.Kind
  | ctx, .refined bt (.known x p) => do
    let _ ← bool? <$> checkPred (ctx.push x $ ← Core.rawBase bt) p
    pure .base
  | ctx, .arrow x s t => do
    let _ ← wellformed? ctx s
    let _ ← wellformed? (ctx.push x s) t
    pure .star
  | ctx, .«exists» vars t => do
    let _ ← (vars.map (wellformed? ctx ·.snd)).sequence
    let _ ← wellformed? (ctx.pushAll vars.toList) t
    pure .star
where
  bool? : Core.Ty → CT Unit
    | .refined .bool _ => pure ()
    | t => do Core.expectErr (.inl $ ← Core.rawBase .bool) t

  -- standard typechecking for predicates
  checkPred : Ctx → Predicate → CT Core.Ty
    | ctx, .var x  => ctx.lookup x
    | _, .bool _ => do pure $ ← Core.rawBase .bool
    | _, .num _  => do pure $ ← Core.rawBase .int
    | ctx, .cond c t? f? => do
      let _ ← isType ctx c (.inl .bool)
      let ret₁ ← checkPred ctx t?
      let ret₂ ← checkPred ctx f?
      unless ret₁ == ret₂ do
        Core.expectErr (.inl ret₁) ret₂

      Core.rawBase .bool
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
      let _ ← isType ctx p (.inl .bool)

      Core.rawBase .bool
    | ctx, .bin .plus l r | ctx, .bin .sub l r | ctx, .bin .mul l r | ctx, .bin .div l r => do
      let _ ← isType ctx l (.inl .int)
      let _ ← isType ctx r (.inl .int)

      Core.rawBase .int
    | ctx, .bin .and l r | ctx, .bin .or l r => do
      let _ ← isType ctx l (.inl .bool)
      let _ ← isType ctx r (.inl .bool)

      Core.rawBase .bool
    | ctx, .bin .gt l r | ctx, .bin .geq l r | ctx, .bin .lt l r | ctx, .bin .leq l r | ctx, .bin .eq l r | ctx, .bin .neq l r => do
      let t ← isType ctx l (.inr "a base type, e.g. Int.")
      let t' ← isType ctx r (.inr "a base type, e.g. Int.")
      unless t == t' do
        Core.expectErr (.inl $ ← Core.rawBase t) (← Core.rawBase t')

      Core.rawBase .bool

  -- check that a predicate is of a specific base type or that a predicate is a base type.
  isType : Ctx → Predicate → (Base ⊕ String) → CT Base
    | ctx, p, .inl b => do
      match ← checkPred ctx p with
      | .refined b' _ =>
        if b == b'
        then pure b
        else Core.expectErr (.inl $ ← Core.rawBase b) (← Core.rawBase b')
      | t => Core.expectErr (.inl $ ← Core.rawBase b) t
    | ctx, p, .inr s => do
      match ← checkPred ctx p with
      | .refined b _ => pure b
      | t => Core.expectErr (.inr s) t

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
  | .«exists» vars t₁, t => (toExistsFromVars vars) <$> subtype t₁ t
  | t₁, t₂ => fail s!"Invalid subtyping: {repr t₁} ≺: {repr t₂}"

infixl:40 " ≺: " => subtype

-- the main typechecking algorithm
mutual

  partial def synth : Ctx → Core.Term → CT (VC.Constr × Core.Ty)
    | ctx, .const c => do pure (VC.trueConstr, ← rawConst ctx c)
    | ctx, .annot e t => do
      let _ ← wellformed? ctx t
      let c ← check ctx e t
      pure (c, t)
    | ctx, .app e₁ e₂ => do
      let (prev?, ctx, c₁, x, s, t₂) ←
        match ← synth ctx e₁ with
        | (c₁, .arrow x s t) => pure (.none, ctx, c₁, x, s, t)
        | (c₁, .«exists» vars (.arrow y s₂ t)) => pure (.some vars, ctx.pushAll vars.toList, c₁, y, s₂, t) -- we record the existential variables in the context.
        | (_, t) => Core.expectErr (.inr "a function type") t

      -- if e₁ is applied to an abitrary expression e₂, we synthesise the type & check that it is subsumed by the domain.
      let (c₂, t₁) ← synth ctx e₂
      let c₃ ← t₁ ≺: s

      -- TODO: leaving t₂ unchanged in the expression case is probably an issue
      -- sub the codomain if possible.
      let t₂ :=
        match e₂ with
        | .const c => sub t₂ x c
        | _ => t₂

      let prev := Option.getD ((·.cons (x, t₁)) <$> prev?) ⟨ (x, t₁), [] ⟩
      pure (toExistsFromVars prev $ c₁ & c₂ & c₃, .«exists» prev t₂)
    | _, e => fail ∘ toString $ "Unexpected term in synthesis;" ++ nest 2 ("\n" ++ repr e)

  partial def check : Ctx → Core.Term → Core.Ty → CT VC.Constr
    | ctx, .lam x e, .arrow y s t => do
      let c ← check (ctx.push x s) e (sub t y (.var x))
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
    | _, .bind true _ _ _, _ => fail "Expected annotated expression in let rec."
    | ctx, .«if» (.const c) t? f?, t => do
      let y ← fresh
      let _ ← check ctx (.const c) (← Core.rawBase .bool)
      let refine' := Core.refine .bool y

      -- t? can only occur when x is true, hence why we add that info to the context with y (a dummy variable)
      -- we do the same thing for f?, but with x as false
      let c₁ ← toAll y (refine' (.var y)) <$> check ctx t? t
      let c₂ ← toAll y (refine' (.not $ .var y)) <$> check ctx f? t
      pure $ c₁ & c₂
    | ctx, .«if» cond t? f?, t => do
      -- if the condition isn't a variable, we check that it has a type that is subsumed by bool
      -- if so, then we replace it with z and check it like a standard if branch, carrying the extra subtype condition
      let z ← fresh
      let (c₁, s) ← synth ctx cond
      let c₂ ← s ≺: (← Core.rawBase .bool)
      let c₃ ← toExists z s <$> check (ctx.push z s) (.«if» (.const $ .var z) t? f?) t
      pure $ c₁ & c₂ & c₃
    | ctx, e, t => do
      let (c₁, s) ← synth ctx e
      let c₂ ← s ≺: t
      pure $ c₁ & c₂

end

def checkDecl : Ctx → Core.Decl → CT (Ctx × Core.Ty × VC.Constr)
  | ctx, .decl n b =>
    match ctx.lookup? n with
    | .none => do
      let (c, t) ← synth ctx b
      pure (ctx.push n t, t, c)
    | .some t => do pure (ctx, t, ← check ctx b t)

end Check
