import Zap.Common
import Zap.Utils

namespace VC

open Std Format

inductive Constr where
  | pred (p : Predicate)
  | conj (c₁ : Constr) (c₂ : Constr)
  | all  (x : String) (b : Base) (p : Predicate) (c : Constr)
  deriving BEq

def reprBConstr : Constr → Nat → Format
  | .pred p, _ => repr p
  | .conj c₁ c₂, _ => (paren $ reprBConstr c₁ 0) ⊕ "∧" ⊕ (paren $ reprBConstr c₂ 0)
  | .all x b p c, _ => "∀" ++ x ⊕ ":" ⊕ repr b ++ "," ⊕ repr p ⊕ "→" ⊕ reprBConstr c 0

instance : Repr Constr where
  reprPrec := reprBConstr

def trueConstr : Constr :=
  .pred (.bool true)

infixl:60 " & " => Constr.conj

end VC

namespace Z3

open Std Format

abbrev Expr := Format

structure Program where
  name   : String
  kmap   : List (String × List Base)
  constr : VC.Constr

def assert (e : Expr) : Expr := paren $ "assert" ⊕ e
def comment : Format → Format := (";" ⊕ ·)

def ofPred : Predicate → Expr
  | .var v  => v
  | .bool b => repr b
  | .num n => repr n
  | .not p => paren $ "not" ⊕ ofPred p
  | .bin op l₀@(.bin op₀ l r) r₀ =>
    if op == op₀
    then paren $ repr op ⊕ ofPred l ⊕ ofPred r ⊕ ofPred r₀
    else paren $ repr op ⊕ ofPred l₀ ⊕ ofPred r₀
  | .bin op l r₀@(.bin op₀ l₀ r) =>
    if op == op₀
    then paren $ repr op ⊕ ofPred l ⊕ ofPred l₀ ⊕ ofPred r
    else paren $ repr op ⊕ ofPred l ⊕ ofPred r₀
  | .bin op l r => paren $ repr op ⊕ ofPred l ⊕ ofPred r
  | .cond c t? f? => paren $ "ite" ⊕ ofPred c ⊕ ofPred t? ⊕ ofPred f?
  | .app f ps => paren $ f ⊕ joinSep (ps.map ofPred) " "
  | .horn κ xs => paren $ κ ⊕ joinSep (xs.map repr) " "

def ofKMap : List (String × (List Base)) → Expr
  | [] => ""
  | (κ, bs) :: rest =>
    paren ("declare-fun" ⊕ κ ⊕ ofBaseList bs) ++ "\n" ++ ofKMap rest
where
  ofBaseList : List Base → Expr
    | [] => "Bool"
    | bs => paren (joinSep (bs.map repr) " ") ⊕ "Bool"

partial def ofConstr (c : VC.Constr) : Expr :=
  let c := simplify c
  let info := comment $ repr c
  let expr := List.map (assert ∘ aux) ∘ flatten $ c
  info ++ "\n" ++ joinSep expr "\n"
where
  -- reduce the size of a constraint by simplifying the logic
  simplify (c : VC.Constr) : VC.Constr :=
    let rec ap : Nat → VC.Constr → VC.Constr → VC.Constr
      | 0, c, _ => c
      | fuel + 1, c, c_prev =>
        if c == c_prev
        then c
        else ap fuel (simp c) c_prev
    let first := simp c
    ap 10 (simp first) c

  simp : VC.Constr → VC.Constr
    | .conj (.pred (.bool true)) c => simp c
    | .conj c (.pred (.bool true)) => simp c
    | .conj c@(.pred (.bool false)) _ => c
    | .conj _ c@(.pred (.bool false)) => c
    | .conj l r => .conj (simp l) (simp r)
    | .all _ _ _ c@(.pred (.bool true)) => c
    | .all x b p c => .all x b (simplifyPred p) (simp c)
    | .pred p => .pred $ simplifyPred p

  -- reduce the size of a predicate by simplifying the logic
  simplifyPred : Predicate → Predicate
    | .bin .or  (.bool false) p
    | .bin .and (.bool true) p => simplifyPred p
    | .bin .or  p (.bool false)
    | .bin .and p (.bool true) => simplifyPred p
    | .bin .or  p@(.bool true) _
    | .bin .and p@(.bool false) _ => p
    | .bin .or  _ p@(.bool true)
    | .bin .and _ p@(.bool false) => p
    | .not (.not p) => simplifyPred p
    | .not p => .not $ simplifyPred p
    | .cond (.bool true) t _ => simplifyPred t
    | .cond (.bool false) _ f => simplifyPred f
    | .bin .plus (.num l) (.num r) => .num (l + r)
    | .bin .sub (.num l) (.num r) => .num (l - r)
    | .bin .mul (.num l) (.num r) => .num (l * r)
    | .bin .div (.num l) (.num r) => .num (l / r)
    | p => p

  -- z3 doesn't like conjunctions of quantifiers
  -- flatten out conjunctions of quantifiers or quantified conjunctions to a list of quantifiers
  flatten : VC.Constr → List VC.Constr
    | .conj l@(.all _ _ _ _) r@(.all _ _ _ _) => flatten l ++ flatten r
    | .all x b p (.conj l r) =>
      flatten (.all x b p l) ++ flatten (.all x b p r)
    | .all x b p c => (flatten c).map (λ c => .all x b p c)
    | c => [ c ]

  -- turn a constraint to .smt2 code
  aux : VC.Constr → Expr
    | .pred p => ofPred p
    | .conj c₁ (.conj c₂ c₃) => paren $ "and" ⊕ aux c₁ ⊕ aux c₂ ⊕ aux c₃
    | .conj c₁ c₂ => paren $ "and" ⊕ aux c₁ ⊕ aux c₂
    | .all x b p c =>
      -- remove any nested quantifiers. i'd do this earlier but the datatypes don't permit it
      let rec wham
        | .all x b p c, acc => wham c (((x, b), p) :: acc)
        | c, acc => (c, acc)
      let (c, (vars, ps)) := (·.unzip) <$> wham c []
      quant ((x, b) :: vars) (ps.foldr pAnd p) c

  quant : List (String × Base) → Predicate → VC.Constr → Expr
    | x, p, c => paren $ "forall" ⊕ nest 1 (paren (joinSep (x.map (λ (x, b) => paren $ x ⊕ repr b)) " ") ++ "\n" ++ paren ("=>" ⊕ ofPred p ⊕ aux c))

def Program.ofProgram (p : Program) : Expr :=
  comment s!"generated from {p.name}.zap"
  ++ "\n"   ++ "(set-logic HORN)"
  ++ "\n\n" ++ header "horn variables"      ++ ofKMap p.kmap
  ++ "\n"   ++ header "program constraints" ++ ofConstr p.constr
  ++ "\n\n" ++ "(check-sat)"
where
  header (msg : String) := comment s!"=============== {msg} ===============\n"

end Z3
