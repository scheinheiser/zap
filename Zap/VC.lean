import Zap.Common

namespace VC

open Std Format

inductive Constr where
  | pred (p : Predicate)
  | conj (c₁ : Constr) (c₂ : Constr)
  | all  (x : String) (b : Base) (p : Predicate) (c : Constr)
  | «exists» (x : String) (b : Base) (p : Predicate) (c : Constr)

def reprBConstr : Constr → Nat → Format
  | .pred p, _ => repr p
  | .conj c₁ c₂, _ => (paren $ reprBConstr c₁ 0) ⊕ "∧" ⊕ (paren $ reprBConstr c₂ 0)
  | .all x b p c, _ => "∀" ++ x ⊕ ":" ⊕ repr b ++ "," ⊕ repr p ⊕ "→" ⊕ reprBConstr c 0
  | .«exists» x b p c, _ => "∃" ++ x ⊕ ":" ⊕ repr b ++ "," ⊕ repr p ⊕ "→" ⊕ reprBConstr c 0

instance : Repr Constr where
  reprPrec := reprBConstr

def trueConstr : Constr :=
  .pred (.bool true)

infix:60 " & " => Constr.conj

end VC

namespace Z3

open Std Format

abbrev Expr := Format

def ofPred : Predicate → Expr
  | .var v  => v
  | .bool b => repr b
  | .num n => repr n
  | .bin op l r => paren $ repr op ⊕ ofPred l ⊕ ofPred r
  | .cond c t? f? => paren $ "ite" ⊕ ofPred c ⊕ ofPred t? ⊕ ofPred f?
  | .app f ps => paren $ f ⊕ joinSep (ps.map ofPred) " "

def ofConstr (c : VC.Constr) : Expr :=
  let c := simplify c
  let info := comment $ repr c
  let expr := wrap ∘ aux $ c
  info ++ "\n" ++ expr
where
  -- reduce the size of a constraint
  simplify : VC.Constr → VC.Constr
    | .conj (.pred (.bool true)) c => simplify c
    | .conj c (.pred (.bool true)) => simplify c
    | .conj c@(.pred (.bool false)) _ => simplify c
    | .conj _ c@(.pred (.bool false)) => c
    | .conj l r => .conj (simplify l) (simplify r)
    | .all x b p c => .all x b (simplifyPred p) (simplify c)
    | .«exists» x b p c => .«exists» x b (simplifyPred p) (simplify c)
    | .pred p => .pred $ simplifyPred p

  simplifyPred : Predicate → Predicate
    | .bin .or  (.bool false) p
    | .bin .and (.bool true) p => simplifyPred p
    | .bin .or  p (.bool false)
    | .bin .and p (.bool true) => simplifyPred p
    | .bin .or  (.bool true) _
    | .bin .and (.bool false) _ => .bool false
    | .bin .or  _ (.bool true)
    | .bin .and _ (.bool false) => .bool false
    | .cond (.bool true) t _ => simplifyPred t
    | .cond (.bool false) _ f => simplifyPred f
    | p => p

  aux : VC.Constr → Expr
    | .pred p => ofPred p
    | .conj c₁ c₂ => paren $ "and" ⊕ aux c₁ ⊕ aux c₂
    | .all x b p c => quant "forall" x b p c
    | .«exists» x b p c => quant "exists" x b p c

  quant : String → String → Base → Predicate → VC.Constr → Expr
    | quant, x, b, p, c => paren $ quant ⊕ nest 1 ((paren ∘ paren) (x ⊕ repr b) ++ "\n" ++ paren ("=>" ⊕ ofPred p ⊕ aux c))

  wrap (e : Expr) : Expr := paren $ "assert" ⊕ e
  comment : Format → Format := (";" ⊕ ·)

end Z3
