structure List1 (α : Type) : Type where
  head : α
  tail : List α
  deriving Inhabited, BEq

instance : Functor List1 where
  map
    | f, ⟨ h, t ⟩ => ⟨ f h, f <$> t ⟩

def List1.ofList : (l : List α) → l ≠ [] → List1 α
  | l, h =>
    ⟨ l.head h, l.tail ⟩

def List1.toList : List1 α → List α
  | ⟨ h, t ⟩ => h :: t

def List1.cons : List1 α → α → List1 α
  | l, v =>
    ⟨ v, l.head :: l.tail ⟩

def List1.last : List1 α → α
  | ⟨ h, [] ⟩ => h
  | ⟨ _, ts@(_ :: _) ⟩ => ts.getLast (by grind)

def List1.sequence [Monad m] : List1 (m α) → m (List1 α)
  | ⟨ hₘ, tₘ⟩ => do
    let h ← hₘ
    let t ← sequence tₘ
    pure ⟨ h, t ⟩
where
  sequence [Monad m] : List (m α) → m (List α)
    | [] => pure []
    | x :: xs => do pure $ (← x) :: (← sequence xs)

def List1.map : List1 α → (α → β) → List1 β
  | l, f => f <$> l

def List1.flatten : List1 (List1 α) → List1 α
  | ⟨ h, t ⟩ =>
    let ⟨ hh, ht ⟩ := h
    ⟨ hh, ht ++ (t.map (·.toList)).flatten ⟩

def List1.joinSep [ Std.ToFormat α ] : List1 α → Std.Format → Std.Format
  | l, sep => Std.Format.joinSep l.toList sep
