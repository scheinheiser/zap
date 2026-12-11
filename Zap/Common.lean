open Std Format

-- similar to haskell's <+>.
infixr:60 " ⊕ " => λ (l : Std.Format) (r : Std.Format) => l ++ " " ++ r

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
  deriving BEq

inductive Base where
  | int
  | bool
  deriving BEq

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

instance : Repr Predicate where
  reprPrec := reprBPred

instance : Repr Base where
  reprPrec
    | .int, _ => "Int"
    | .bool, _ => "Bool"
