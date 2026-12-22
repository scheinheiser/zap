import Zap.Utils.List1

-- for convenience
instance : Functor (Prod α) where
  map
    | f, (x, y) => (x, f y)
