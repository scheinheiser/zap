-- implemented following [Refinement Types: A Tutorial](https://arxiv.org/pdf/2010.07763)
import Zap.Core.VC
import Zap.Common
import Zap.Utils
import Zap.Core.Types

import Std.Data.HashMap
open Std (HashMap)

namespace Check

open Std Format

-- substitute a variable within a type
partial def sub : Ty → String → Const → Ty
  | .arrow x s t, y, z =>
    if x == y
    then .arrow y (sub s x z) t
    else .arrow x (sub s y z) (sub t y z)
  | .refined b (.known v p), y, z =>
    if v == y
    then .refined b (.known v p)
    else .refined b (.known v $ subP p y z)
  | .poly α k t, y, z => .poly α k (sub t y z)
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

-- instantiate a possible hole to a concrete type
def inst : Ty → Ty → Ty
  | s@(.refined b₀ .hole), t@(.refined b₁ (.known _ _)) =>
    if b₀ == b₁
    then t
    else s
  | .arrow x s₀ t₀, .arrow y s₁ t₁ =>
    .arrow x (inst s₀ (sub s₁ y (.var x))) (inst t₀ (sub t₁ y (.var x)))
  | s, _ => s

infixl:40 " ▹ " => inst

-- check if a type is wellformed.
partial def wellformed? : Ty → CT Kind
  | .refined (.var α) (.known x p) => do
    let _ ← (← CT.ctx).lookupK α
    let _ ← bool? <$> Ctx.withVar x (.type $ ← rawBase (.var α)) (checkPred p)
    pure .base
  | .refined bt (.known x p) => do
    let _ ← bool? <$> Ctx.withVar x (.type $ ← rawBase bt) (checkPred p)
    pure .base
  | .refined (.var α) .hole => do pure .base <* (← CT.ctx).lookupK α
  | .refined _ .hole => pure .base
  | .poly α k t => Ctx.withVar α (.kind k) (wellformed? t)
  | .arrow x s t => do
    let _ ← wellformed? s
    let _ ← Ctx.withVar x (.type s) (wellformed? t)
    pure .star
where
  bool? : Ty → CT Unit
    | .refined .bool _ => pure ()
    | t => do expectErr (.inl (← rawBase .bool)) t

  -- standard typechecking for predicates
  checkPred : Predicate → CT Ty
    | .var x  => do (← CT.ctx).lookupT x
    | .bool _ => rawBase .bool
    | .num _  => rawBase .int
    | .cond c t? f? => do
      let _ ← isType c (.inl .bool)
      let ret₁ ← checkPred t?
      let ret₂ ← checkPred f?
      unless ret₁ == ret₂ do
        expectErr (.inl ret₁) ret₂

      rawBase .bool
    | .app f ps => do
      let rec decompose : List Predicate → Ty → CT Ty
        | [ p ], .arrow _ l r => do
          let t ← checkPred p;
          unless l == t do
            expectErr (.inl l) t

          pure r
        | p :: ps, .arrow x s₀ t => do
          let s₁ ← Ctx.withVar x (.type s₀) (checkPred p)
          unless s₀ == s₁ do
            expectErr (.inl s₀) t

          Ctx.withVar x (.type s₀) (decompose ps t)
        | _, _ => fail "Expected more arguments." -- TODO: better error reporting here

      decompose ps (← (← CT.ctx).lookupT f)
    | .not p => isType p (.inl .bool) *> rawBase .bool
    | .bin .plus l r | .bin .sub l r | .bin .mul l r | .bin .div l r => do
      let _ ← isType l (.inl .int)
      let _ ← isType r (.inl .int)

      rawBase .int
    | .bin .and l r | .bin .or l r => do
      let _ ← isType l (.inl .bool)
      let _ ← isType r (.inl .bool)

      rawBase .bool
    | .bin .gt l r | .bin .geq l r | .bin .lt l r | .bin .leq l r | .bin .eq l r | .bin .neq l r => do
      let t ← isType l (.inr "a base type, e.g. Int.")
      let t' ← isType r (.inr "a base type, e.g. Int.")
      unless t == t' do
        expectErr (.inl (← rawBase t)) (← rawBase t')

      rawBase .bool
    | .horn _ _ => rawBase .bool

  -- check that a predicate is of a specific base type or that a predicate is a base type.
  isType : Predicate → (Base ⊕ String) → CT Base
    | p, .inl b => do
      match ← checkPred p with
      | .refined b' _ =>
        if b == b'
        then pure b
        else expectErr (.inl (← rawBase b)) (← rawBase b')
      | t => expectErr (.inl (← rawBase b)) t
    | p, .inr s => do
      match ← checkPred p with
      | .refined b _ => pure b
      | t => expectErr (.inr s) t

-- turn a given variable, type and constraint to a universal constraint
def toAll : String → Ty → VC.Constr → VC.Constr
  | x₁, .refined b (.known x₂ p), c => .all x₁ b (sub.subP p x₂ (.var x₁)) c
  | _, _, c => c

-- checks if t₁ is a subtype of t₂
partial def subtype : Ty → Ty → CT VC.Constr
  | .refined b (.known v₁ p₁), .refined b' (.known v₂ p₂) => do
    unless b == b' do
      expectErr (.inl (← rawBase b)) (← rawBase b')

    pure $ .all v₁ b p₁ (.pred $ sub.subP p₂ v₂ (.var v₁))
  | .arrow x₁ s₁ t₁, .arrow x₂ s₂ t₂ => do
    let c₁ ← subtype s₂ s₁
    let c₂ ← toAll x₂ t₂ <$> subtype (sub t₁ x₁ (.var x₂)) t₂
    pure $ c₁ & c₂
  | .poly α₁ _ t₁, .poly α₂ _ t₂ => subtype t₁ (sub t₂ α₂ (.var α₁))
  | t₁, t₂ => fail s!"Invalid subtyping: {repr t₁} ≺: {repr t₂}"

infixl:40 " ≺: " => subtype

-- produce a template (a type without holes) from a type
def fresh : Ty → CT Ty
  | .refined b .hole => do
    let v ← freshVar
    let κ ← freshVar (pre := "__k")

    let (vars, bs) ← toBaseList (← CT.ctx).toList
    modify (λ (ctx, kmap, n) => (ctx, kmap.push κ (b :: bs), n))

    pure $ .refined b (.known v (.horn κ (.var v :: vars)))
  | t@(.refined _ _) => pure t
  | .poly α k t => do pure $ .poly α k (← fresh t)
  | .arrow x s t => do
    let s ← fresh s
    let t ← Ctx.withVar x (.type s) (fresh t)
    pure $ .arrow x s t
where
  -- take a context and split it into a list of its vars and the base types paired with each one.
  toBaseList : List (String × CtxBind) → CT (List Const × List Base)
    | [] => pure ([], [])
    | (x, .type (.refined b _)) :: rest => (λ (l, r) => (.var x :: l, b :: r)) <$> toBaseList rest
    | (x, t) :: _ =>
      fail ∘ toString $ "Expected a refined base type variable when creating a horn variable, but got:" ++ nest 2 ("\n" ++ s!"'{x}' ~ {repr t}.")

-- the main typechecking algorithm
mutual

  partial def synth : Term → CT (VC.Constr × Ty)
    | .const c => do pure (VC.trueConstr, ← rawConst c)
    | .annot e s => do
      let t := s ▹ (← Ctx.withEmpty (fresh s))
      let _ ← wellformed? t
      let c ← check e t
      pure (c, t)
    | .app e₁ e₂ => do
      let (c₁, x, s, t₂) ←
        match ← synth e₁ with
        | (c₁, .arrow x s t) => pure (c₁, x, s, t)
        | (_, t) => expectErr (.inr "a function type") t

      let c₂ ← check (.const e₂) s
      pure (c₁ & c₂, sub t₂ x e₂)
    | .tapp e τ => do
      unless bare? τ do
        expectErr (.inr "a bare type, i.e. one where all refinements are holes.") τ

      let (c, _,  _, _) ←
        match (← synth e) with
        | (c, .poly α k s) => pure (c, α, k, s)
        | (_, t) => expectErr (.inr "a polymorphic type") t

      let t := τ ▹ (← Ctx.withEmpty (fresh τ))
      pure (c, sorry) -- TODO: implement ty var instantiation
    | e => fail ∘ toString $ "Unexpected term in synthesis;" ++ nest 2 ("\n" ++ repr e)

  partial def check : Term → Ty → CT VC.Constr
    | .lam x e, .arrow y s t => do
      let c ← Ctx.withVar x (.type s) (check e (sub t y $ .var x))
      pure $ toAll x s c
    | .abst _ k₀ e, poly@(.poly α₁ k₁ t) => do
      unless k₀ == k₁ do
        fail "Expected equal kinds." -- TODO: better error message

      let _ ← wellformed? poly
      Ctx.withVar α₁ (.kind k₀) (check e t)
    | .bind false x e₁ e₂, t => do
      let (c₁, s) ← synth e₁
      let c₂ ← Ctx.withVar x (.type s) (check e₂ t)
      pure $ c₁ & (toAll x s c₂)
    | .bind true x (.annot e₁ s) e₂, t₂ => do
      let t₁ := s ▹ (← Ctx.withEmpty (fresh s))
      let _ ← wellformed? t₁

      let c₁ ← Ctx.withVar x (.type t₁) (check e₁ t₁)
      let c₂ ← Ctx.withVar x (.type t₁) (check e₂ t₂)
      pure $ c₁ & c₂
    | .bind true _ _ _, _ => fail "Expected annotated expression in let rec."
    | .«if» c t? f?, t => do
      -- t? can only occur when c is true, hence why we add that info to the context with y (a dummy variable, it could be any type)
      -- we do the same thing for f?, but with c as false
      let y ← freshVar
      let _ ← check (.const c) (← rawBase .bool)
      let refine := (.refined .int $ .known y ·)

      let c₁ ← toAll y (refine $ sub.toPred c) <$> check t? t
      let c₂ ← toAll y (refine (.not $ sub.toPred c)) <$> check f? t
      pure $ c₁ & c₂
    | e, t => do
      let (c₁, s) ← synth e
      let c₂ ← s ≺: t
      pure $ c₁ & c₂

end

-- turn a list of declarations into a single, chained let-expression
def declsToExpr : List Decl → List Sig → Term
  | [], _ => unreachable!
  | [ (x, v) ], sigs =>
    match sigs.find? (·.fst == x) with
    | .none        => .bind false x v (.const $ .int 0)
    | .some (_, t) => .bind false x (.annot v t) (.const $ .int 0)
  | (x, v) :: rest, sigs =>
    match sigs.find? (·.fst == x) with
    | .none        => .bind false x v $ declsToExpr rest sigs
    | .some (_, t) => .bind false x (.annot v t) $ declsToExpr rest sigs

def Program.toZ3 : Program → Checker Z3.Program
  | ⟨ n, sigs, decls ⟩ => do
    let prog := declsToExpr decls sigs
    let (c, _, kmap, _) ←
      StateT.run
        (check prog (.refined .int (.known "_" (.bool true))))
        (HashMap.ofList (sigs.map ((.type ·) <$> ·)), KMap.empty, 0) -- we make all of the sigs a CtxBind
    pure ⟨ n, kmap.toList, c ⟩

end Check
