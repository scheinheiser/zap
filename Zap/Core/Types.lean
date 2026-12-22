import Zap.Common
import Std.Data.HashMap

open Std (HashMap)
open Std Format

inductive Reft where
  | known (v : String) (p : Predicate)
  | hole
  deriving BEq

inductive Ty where
  | refined  (b : Base) (r : Reft)
  | arrow    (x : String) (s t : Ty)
  | poly     (α : String) (k : Kind) (τ : Ty)
  deriving BEq

inductive Term where
  | const (c : Const)
  | bind  (rec? : Bool) (x : String) (v n : Term)
  | lam   (x : String)  (b : Term)
  | app   (f : Term)    (x : Const)
  | annot (e : Term)    (t : Ty)
  | «if»  (c : Const)   (t? f? : Term)
  | abst  (α : String) (k : Kind) (e : Term)
  | tapp  (e : Term) (τ : Ty)

instance : Inhabited Term where
  default := .const $ .int 0

abbrev Decl := String × Term
abbrev Sig  := String × Ty

structure Program where
  modName : String
  sigs    : List Sig
  decls   : List Decl

instance : Repr Reft where
  reprPrec
    | .known v p, _ => bracket "{ " (v ⊕ "|" ⊕ repr p) " }"
    | .hole, _ => "{ ★ }"

partial def reprBTy : Ty → Nat → Format
  | .refined b (.known _ (.bool true)), _ => repr b
  | .refined b r, _ => repr b ++ repr r
  | .arrow x l r, _ => x ++ ":" ++ reprBTy l 0 ⊕ "→" ⊕ reprBTy r 0
  | .poly α k t, _ => "∀" ++ α ++ ":" ++ repr k ++ "." ⊕ reprBTy t 0

instance : Repr Ty where
  reprPrec := reprBTy

def reprBTerm : Term → Nat → Format
  | .const c, _ => repr c
  | .bind rec? x v n, n' => (wrap? n') $ "let" ++ (if rec? then " rec" else "") ⊕ x ⊕ "=" ⊕ reprBTerm v 10 ⊕ "in\n" ++ reprBTerm n 0
  | .lam x b, n => (wrap? n) $ "λ" ⊕ x ++ "." ⊕ reprBTerm b 10
  | .app f x, n => (wrap? n) $ reprBTerm f 10 ⊕ repr x
  | .annot e t, n => ((wrap? n) $ reprBTerm e 10) ⊕ ":" ⊕ repr t
  | .«if» c t? f?, n => (wrap? n) $ "if" ⊕ repr c ⊕ "then" ⊕ reprBTerm t? 10 ⊕ "else" ⊕ reprBTerm f? 10
  | .abst α k e, n => (wrap? n) $ "Λ" ++ α ++ ":" ++ repr k ++ "." ⊕ reprBTerm e n
  | .tapp e τ, n => (wrap? n) $ reprBTerm e 10 ++ sbracket (repr τ)
where
  wrap? (n : Nat) : Format → Format := if n ≠ 0 then paren else id

instance : Repr Term where
  reprPrec := reprBTerm

instance : Repr Decl where
  reprPrec
    | (n, b), _ => "fun" ⊕ n ⊕ "=" ⊕ repr b

instance : Repr Program where
  reprPrec
    | { modName, sigs, decls }, _ =>
      "module" ⊕ modName ++ "\n\n" ++ joinSep (sigs.map reprSig) "\n" ++ "\n" ++ joinSep (decls.map repr) "\n"
  where
    reprSig : Sig → Format
      | (n, t) => "sig" ⊕ n ⊕ ":" ⊕ repr t

inductive CtxBind where
  | type (t : Ty)
  | kind (k : Kind)
  deriving Repr

-- either a (typechecking) success or an error.
abbrev Checker α := Except String α

abbrev Ctx  := HashMap String CtxBind
abbrev KMap := HashMap String (List Base)

-- we wrap Checker in a State to generate fresh variables and keep track of horn variables
abbrev CT α := StateT (Ctx × KMap × Nat) Checker α

def CT.ctx   : CT Ctx  := (·.fst) <$> get
def CT.kmap  : CT KMap := (·.snd.fst) <$> get
def CT.count : CT Nat  := (·.snd.snd) <$> get

def fail (s : String) : CT α :=
  throw ∘ toString $
    "[ERROR]:" ++ Std.Format.nest 2 ("\n" ++ s)

def expectErr (ex : Ty ⊕ String) (got : Ty) : CT α :=
  let ex :=
    match ex with
    | .inl t => repr t
    | .inr s => s
  fail ∘ toString $
    "Typecheck error;" ++ nest 2 ("\nExpected:" ⊕ ex ++ "\nReceived:" ⊕ repr got)

-- fresh var generator
def freshVar (pre := "__t") : CT String := do
  let n ← inc
  pure s!"{pre}{n}"
where
  inc : CT Nat := do
    StateT.modifyGet (λ (c, κ, n) => (n, (c, κ, n + 1)))

def Ctx.empty : Ctx := HashMap.emptyWithCapacity
def Ctx.push : Ctx → String → CtxBind → Ctx := HashMap.insert

def Ctx.lookup? (c : Ctx) (v : String) : Option CtxBind := c[v]?
def Ctx.lookup (c : Ctx) (v : String) : CT CtxBind :=
  match c[v]? with
  | .none   => fail s!"Unknown variable '{v}'."
  | .some t => pure t

def Ctx.lookupT (c : Ctx) (v : String) : CT Ty := do
  match (← c.lookup v) with
  | .type t => pure t
  | .kind k =>
    -- TODO: make cleaner
    fail ∘ toString $
      "Typecheck error;" ++ nest 2 ("\nExpected: a type." ++ "\nReceived: the kind" ⊕ repr k)

def Ctx.lookupK (c : Ctx) (α : String) : CT Kind := do
  match (← c.lookup α) with
  | .kind k => pure k
  | .type t => expectErr (.inr "a kind.") t

-- run an action having pushed x : t into the context.
def Ctx.withVar (x : String) (t : CtxBind) (action : CT α) : CT α := do
  let (ctx, _, _) ← get
  modify (λ (ctx, kmap, n) => (ctx.push x t, kmap, n))
  let res ← action
  modify (λ (_, kmap, n) => (ctx, kmap, n))
  pure res

-- run an action with an empty context
def Ctx.withEmpty (action : CT α) : CT α := do
  let copy ← get
  set (Ctx.empty, copy.snd)
  let res ← action
  modify (λ (_, kmap, n) => (copy.fst, kmap, n))
  pure res

def KMap.empty : KMap := HashMap.emptyWithCapacity
def KMap.push : KMap → String → List Base → KMap := HashMap.insert

def KMap.lookup (kmap : KMap) (κ : String) : CT (List Base) :=
  match kmap[κ]? with
  | .none    => fail s!"Unknown horn variable '{κ}'." -- shouldn't occur?
  | .some bs => pure bs

-- an unrefined base type.
def rawBase (b : Base) : CT Ty := do
  let x ← freshVar
  pure $ .refined b (.known x $ .bool true)

-- make the type for a constant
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
    let self : String → Ty → Ty
      | x, .refined b (.known v p) => .refined b (.known v $ .bin .and p (.bin .eq (.var v) (.var x)))
      | _, t => t

    pure $ self v (← (← CT.ctx).lookupT v)

-- checks if a type is bare, i.e. a type where all refinements are holes.
def bare? : Ty → Bool
  | .refined _ (.known _ _) => false
  | .refined _ .hole        => true
  | .arrow _ s t => bare? s && bare? t
  | .poly _ _ t => bare? t
