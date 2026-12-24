module SelectMismatchedField where

-- Building and matching by the field's name is fine, but no type makes its
-- types the same, so it cannot be selected.
data Bad
  = A {x :: Int}
  | B {x :: String}

made = [A {x = 1}, B {x = "b"}]

matched A {x} = x
matched B {} = 0

selected = map x made
