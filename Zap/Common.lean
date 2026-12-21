open Std Format

-- similar to haskell's <+>.
infixr:60 " ⊕ " => λ (l : Std.Format) (r : Std.Format) => l ++ " " ++ r

inductive Const where
  | int  (i : Int)
  | bool (b : Bool)
  | var  (v : String)
  deriving BEq

inductive Bin where
  | plus | sub | mul | div
  | and  | or
  | gt   | geq | lt  | leq | eq | neq
  deriving BEq

inductive Predicate where
  | var  (x : String)
  | bool (b : Bool)
  | num  (n : Int)
  | not  (p : Predicate)
  | bin  (b : Bin) (l r : Predicate)
  | cond (c t? f? : Predicate)
  | app  (f : String) (ps : List Predicate)
  | horn (κ : String) (xs : List Const)
  deriving BEq, Inhabited

inductive Base where
  | int
  | bool
  deriving BEq

instance : Repr Const where
  reprPrec
    | .int i,  _ => repr i
    | .bool b, _ => repr b
    | .var v,  _ => v

instance : Repr Bin where
  reprPrec
    | .plus, _ => "+"
    | .sub, _ => "-"
    | .mul, _ => "*"
    | .div, _ => "/"
    | .and, _ => "and"
    | .or, _ => "or"
    | .neq, _ => "!="
    | .gt, _ => ">"
    | .geq, _ => ">="
    | .lt, _ => "<"
    | .leq, _ => "<="
    | .eq, _ => "="

def reprBPred : Predicate → Nat → Format
  | .var x, _ => x
  | .bool b, _ => repr b
  | .num n, _ => repr n
  | .not p, _ => "¬" ++ reprBPred p 0
  | .bin op l r, _ => reprBPred l 0 ⊕ repr op ⊕ reprBPred r 0
  | .cond c t? f?, _ => "if" ⊕ reprBPred c 0 ⊕ "then" ⊕ reprBPred t? 0 ⊕ "else" ⊕ reprBPred f? 0
  | .app f ps, _ => f ⊕ (joinSep (ps.map (λ p => paren $ reprBPred p 0)) " ")
  | .horn κ xs, _ => κ ++ paren (joinSep (xs.map repr)  ", ")

instance : Repr Predicate where
  reprPrec := reprBPred

instance : Repr Base where
  reprPrec
    | .int, _ => "Int"
    | .bool, _ => "Bool"


def Predicate.hasHorn? : Predicate → Bool
  | .horn _ _ => true
  | .var _ | .bool _ | .num _ => false
  | .not p => p.hasHorn?
  | .bin _ l r => l.hasHorn? || r.hasHorn?
  | .cond c t? f? => c.hasHorn? || t?.hasHorn? || f?.hasHorn?
  | .app _ ps => ps.any (·.hasHorn?)
